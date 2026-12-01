%%%-------------------------------------------------------------------
%%% @doc 策略 ⇒ bwrap 参数（不含 argv[0]）。参数构造分几段：命令参数、文件系统参数、
%%% 只读子路径追加、不可读根追加、符号链接目标规范化、可写符号链接首段定位、
%%% 不可读 glob 展开。
%%%
%%% 不借：WSL 遮罩、守护进程套接字遮罩、--argv0、--ro-bind-data 的 fd（端口起进程传
%%% 不了额外 fd ⇒ 文件遮罩改为 ro-bind 一个 000 权限的空文件）、网络代理桥。
%%%
%%% Opts `#{mount_proc => true, inherit_pid => false, network => restricted,
%%%        mask_file => undefined, protect_missing_metadata_names => true,
%%%        synthetic => fun((Path) -> boolean())}'；
%%% 结果 `#{args => [binary()], synthetic_targets => [binary()]}'。
%%% 出错（会让沙盒有洞的情形）一律 `error({sandbox, Code, Detail})'。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_sandbox_bwrap_args).

-export([build/5, filesystem_args/3, platform_default_read_roots/0,
         canonical_target_if_symlinked/1, first_writable_symlink_component/2,
         search_root/1, expand_unreadable_globs/1]).

-define(P, beamai_sandbox_paths).
-define(FS, beamai_sandbox_fs).
-define(MAX_GLOB_MATCHES, 8192).
-define(DEFAULTS, #{mount_proc => true, inherit_pid => false, network => restricted,
                    mask_file => undefined, protect_missing_metadata_names => true,
                    synthetic => undefined}).

%% @doc Linux 的平台缺省可读目录（minimal）
-spec platform_default_read_roots() -> [binary()].
platform_default_read_roots() ->
    [<<"/bin">>, <<"/sbin">>, <<"/usr">>, <<"/etc">>, <<"/lib">>, <<"/lib64">>,
     <<"/nix/store">>, <<"/run/current-system/sw">>].

unshare_network(Opts) -> maps:get(network, Opts) =/= enabled.

by_depth(Paths) -> lists:sort(fun(A, B) -> ?P:depth(A) =< ?P:depth(B) end, Paths).

contains_path(Xs, X) -> lists:any(fun(Y) -> ?P:same(Y, X) end, Xs).

prefixes(Path) ->
    Segs = [S || S <- binary:split(?P:normalize(Path), <<"/">>, [global]), S =/= <<>>],
    {_, Out} = lists:foldl(fun(S, {Cur, Acc}) -> C = <<Cur/binary, "/", S/binary>>, {C, [C | Acc]} end,
                           {<<>>, []}, Segs),
    lists:reverse(Out).

%% @doc 某一级是符号链接 ⇒ 全解后的真实路径（与原路径不同才回）；否则 undefined
-spec canonical_target_if_symlinked(binary()) -> binary() | undefined.
canonical_target_if_symlinked(Path) ->
    canonical_loop(prefixes(Path), Path).

canonical_loop([], _Path) -> undefined;
canonical_loop([Prefix | More], Path) ->
    case ?FS:stat(Prefix, false) of
        undefined -> undefined;
        St ->
            case ?FS:is_symlink(St) of
                true ->
                    case ?FS:real_path(Path) of
                        undefined -> undefined;
                        Path -> undefined;
                        T -> T
                    end;
                false -> canonical_loop(More, Path)
            end
    end.

%% @doc 路径上第一个落在可写根之内的符号链接（沙盒里能改它 ⇒ 按它当前目标挂 /
%% 遮都是竞态）
-spec first_writable_symlink_component(binary(), [binary()]) -> binary() | undefined.
first_writable_symlink_component(Path, Allowed) ->
    first_link(prefixes(Path), Allowed).

first_link([], _Allowed) -> undefined;
first_link([Prefix | More], Allowed) ->
    case ?FS:stat(Prefix, false) of
        undefined -> undefined;
        St ->
            case ?FS:is_symlink(St) andalso lists:any(fun(A) -> ?P:under(Prefix, A) end, Allowed) of
                true -> Prefix;
                false -> first_link(More, Allowed)
            end
    end.

%% @doc 第一个通配符之前的目录；前缀为空或就是 / ⇒ undefined
-spec search_root(binary()) -> binary() | undefined.
search_root(Pattern) ->
    case binary:match(Pattern, [<<"*">>, <<"?">>, <<"[">>, <<"]">>]) of
        nomatch -> ?P:dirname(Pattern);
        {FirstWild, _} ->
            Prefix = binary:part(Pattern, 0, FirstWild),
            case Prefix of
                <<>> -> undefined;
                <<"/">> -> undefined;
                _ ->
                    End = case binary:last(Prefix) of
                              $/ -> byte_size(Prefix) - 1;
                              _ -> case binary:matches(Prefix, <<"/">>) of
                                       [] -> -1;
                                       Ms -> element(1, lists:last(Ms))
                                   end
                          end,
                    case End > 0 of
                        true -> binary:part(Pattern, 0, End);
                        false -> undefined
                    end
            end
    end.

list_dir(Dir) ->
    case file:list_dir_all(Dir) of
        {ok, Names} -> [?P:join(Dir, unicode:characters_to_binary(N)) || N <- Names];
        {error, _} -> []
    end.

%% @doc deny glob 展开成现有的匹配（bwrap 只能遮具体路径）：按第一个通配符之前的
%% 目录起扫（⛔ 从根扫 ⇒ 失败即拒），匹配文件与符号链接，不跟进链接目录；符号链接
%% 再补真实目标；超过 8192 个 ⇒ 拒
-spec expand_unreadable_globs([binary()]) -> [binary()].
expand_unreadable_globs(Patterns) ->
    Found = lists:foldl(fun(Pattern, Acc) -> expand_one(Pattern, Acc) end, #{}, Patterns),
    lists:sort(maps:keys(Found)).

expand_one(Pattern, Acc) ->
    Root = case search_root(Pattern) of
               undefined -> error({sandbox, bwrap_glob_too_broad, Pattern});
               R -> R
           end,
    case ?FS:is_dir(?FS:stat(Root, false)) of
        false -> Acc;
        true ->
            G = case beamai_sandbox_glob:compile(Pattern) of
                    undefined -> error({sandbox, bwrap_glob_too_broad, Pattern});
                    MP -> MP
                end,
            walk(Root, G, Pattern, Acc)
    end.

walk(Dir, G, Pattern, Acc0) ->
    lists:foldl(fun(Path, Acc) ->
                    case ?FS:stat(Path, false) of
                        undefined -> Acc;
                        St ->
                            Acc1 = case (?FS:is_regular(St) orelse ?FS:is_symlink(St))
                                        andalso beamai_sandbox_glob:matches(G, Path) of
                                       true ->
                                           A1 = Acc#{Path => true},
                                           A2 = case canonical_target_if_symlinked(Path) of
                                                    undefined -> A1;
                                                    Real -> A1#{Real => true}
                                                end,
                                           map_size(A2) > ?MAX_GLOB_MATCHES andalso
                                               error({sandbox, bwrap_glob_too_many, Pattern}),
                                           A2;
                                       false -> Acc
                                   end,
                            case ?FS:is_dir(St) of
                                true -> walk(Path, G, Pattern, Acc1);
                                false -> Acc1
                            end
                    end
                end, Acc0, list_dir(Dir)).

%% 在 Anchor（已遮）与挂载目标之间补 --dir（目标是文件 ⇒ 补到它的父目录）
mount_target_parent_dirs(Target, Anchor) ->
    Dir = case ?FS:is_dir(?FS:stat(Target, true)) of
              true -> Target;
              false -> ?P:dirname(Target)
          end,
    case Dir of
        undefined -> [];
        _ ->
            Chain = parents_until(Dir, Anchor, []),
            lists:append([[<<"--dir">>, D] || D <- Chain])
    end.

parents_until(undefined, _Anchor, Acc) -> Acc;
parents_until(D, Anchor, Acc) ->
    case ?P:same(D, Anchor) of
        true -> Acc;
        false -> parents_until(?P:dirname(D), Anchor, [D | Acc])
    end.

remap(Paths, Root, Target) ->
    [case ?P:under(P, Root) of
         false -> P;
         true ->
             case ?P:same(P, Root) of
                 true -> Target;
                 false -> ?P:join(Target, ?P:relative(Root, P))
             end
     end || P <- Paths].

direct_child_of_allowed(Path, Allowed) ->
    case ?P:dirname(Path) of
        undefined -> false;
        Parent -> contains_path(Allowed, Parent)
    end.

%% 遮一个不可读路径（目录：tmpfs 000 / 111；文件：ro-bind 遮罩文件）
unreadable_args(Path, Allowed, Opts) ->
    case first_writable_symlink_component(Path, Allowed) of
        undefined -> ok;
        Link -> error({sandbox, bwrap_deny_symlink, {Path, Link}})
    end,
    case ?FS:stat(Path, true) of
        undefined -> [];
        St ->
            case ?FS:is_dir(St) of
                true ->
                    Descendants = by_depth([A || A <- Allowed, A =/= Path, ?P:under(A, Path)]),
                    Perms = case Descendants of [] -> <<"000">>; _ -> <<"111">> end,
                    [<<"--perms">>, Perms, <<"--tmpfs">>, Path]
                        ++ lists:append([mount_target_parent_dirs(D, Path) || D <- Descendants])
                        ++ [<<"--remount-ro">>, Path];
                false ->
                    case maps:get(mask_file, Opts) of
                        undefined -> error({sandbox, bwrap_cannot_mask, Path});
                        Mask -> [<<"--ro-bind">>, Mask, Path]
                    end
            end
    end.

%% ⇒ {参数, 合成挂载点 | undefined}
read_only_subpath_args(Sub, Allowed, Opts, ProtectedNames) ->
    Name = ?P:basename(Sub),
    Metadata = maps:get(protect_missing_metadata_names, Opts)
        andalso contains_path(ProtectedNames, Name) andalso direct_child_of_allowed(Sub, Allowed),
    Synthetic = case maps:get(synthetic, Opts) of
                    F when is_function(F, 1) -> F(Sub);
                    _ -> false
                end,
    case (not ?FS:lexists(Sub)) orelse Synthetic of
        true ->
            %% 不存在的受保护名：挂成只读空目录（bwrap 会在宿主上建出挂载点，跑完清掉）；
            %% 父目录写不进 ⇒ 沙盒里也建不出来，不用遮
            Parent = ?P:dirname(Sub),
            Writable = Parent =/= undefined andalso ?FS:is_dir(?FS:stat(Parent, true))
                andalso ?FS:access(Parent, write) =:= ok,
            case Metadata andalso Name =/= <<>> andalso Writable of
                true -> {[<<"--perms">>, <<"555">>, <<"--tmpfs">>, Sub, <<"--remount-ro">>, Sub], Sub};
                false -> {[], undefined}
            end;
        false ->
            case lists:any(fun(A) -> ?P:under(Sub, A) end, Allowed) of
                true -> {[<<"--ro-bind">>, Sub, Sub], undefined};
                false -> {[], undefined}
            end
    end.

%% @doc 文件系统挂载（次序要紧）：① 全盘可读 ⇒ --ro-bind / /，否则 --tmpfs / +
%% 逐个只读挂可读根；② --dev /dev；③ 先遮住可写根的不可读祖先；④ 可写根按深度
%% --bind；⑤ 根下的只读子路径 / 受保护名 --ro-bind；⑥ 根下的不可读路径；
%% ⑦ 其余不可读路径
-spec filesystem_args(beamai_sandbox_policy:policy(), beamai_sandbox_policy:context(), map()) -> map().
filesystem_args(Pol, Ctx, Opts0) ->
    Opts = maps:merge(?DEFAULTS, Opts0),
    M = beamai_sandbox_policy:matcher(Pol, Ctx),
    Globs = beamai_sandbox_policy:unreadable_globs(Pol, Ctx),
    ProtectedNames = beamai_sandbox_policy:all_protected_names(Pol),
    Writable0 = [W || #{root := R} = W <- beamai_sandbox_policy:m_writable_roots(M), ?FS:lexists(R)],
    Writable = case Writable0 =:= [] andalso beamai_sandbox_policy:full_disk_write_access(Pol) andalso Globs =/= [] of
                   true -> [#{root => <<"/">>, read_only_subpaths => [], protected_metadata_names => []}];
                   false -> Writable0
               end,
    Unreadable = lists:usort(beamai_sandbox_policy:m_unreadable_roots(M) ++ expand_unreadable_globs(Globs)),
    Head = case beamai_sandbox_policy:full_disk_read_access(Pol) of
               true -> [<<"--ro-bind">>, <<"/">>, <<"/">>, <<"--dev">>, <<"/dev">>];
               false ->
                   Defaults = case beamai_sandbox_policy:include_platform_defaults(Pol) of
                                  true -> [R || R <- platform_default_read_roots(), ?FS:lexists(R)]
                                          ++ [<<"/proc">> || maps:get(inherit_pid, Opts)];
                                  false -> []
                              end,
                   Readable = lists:usort(beamai_sandbox_policy:m_readable_roots(M) ++ Defaults),
                   case lists:member(<<"/">>, Readable) of
                       true -> [<<"--ro-bind">>, <<"/">>, <<"/">>, <<"--dev">>, <<"/dev">>];
                       false ->
                           [<<"--tmpfs">>, <<"/">>, <<"--dev">>, <<"/dev">>]
                               ++ lists:append(
                                    [begin
                                         %% 可写根之下的只读根照可写根那样挂真实目标；纯只读根保持逻辑路径
                                         UnderW = lists:any(fun(#{root := WR}) -> ?P:under(R, WR) end, Writable),
                                         Mount = case UnderW andalso canonical_target_if_symlinked(R) of
                                                     T when is_binary(T) -> T;
                                                     _ -> R
                                                 end,
                                         [<<"--ro-bind">>, Mount, Mount]
                                     end || R <- Readable, ?FS:lexists(R)])
                   end
           end,
    Allowed = lists:append([[R | [T || T <- [canonical_target_if_symlinked(R)], T =/= undefined]]
                            || #{root := R} <- Writable]),
    Sorted = lists:sort(fun(#{root := A}, #{root := B}) -> ?P:depth(A) =< ?P:depth(B) end, Writable),
    BindsFsRoot = lists:any(fun(#{root := R}) -> R =:= <<"/">> end, Sorted),
    %% 只先遮「在所有可写根之外、又是某个可写根祖先」的不可读路径
    Pre = lists:append([unreadable_args(U, Allowed, Opts)
                        || U <- by_depth([U || U <- Unreadable,
                                               not lists:any(fun(A) -> ?P:under(U, A) end, Allowed),
                                               lists:any(fun(A) -> ?P:under(A, U) end, Allowed)])]),
    {RootArgs, Synthetic} =
        lists:foldl(fun(W, {ArgsAcc, SynAcc}) ->
                        {A, S} = writable_root_args(W, Sorted, Unreadable, Allowed, BindsFsRoot,
                                                    Opts, ProtectedNames),
                        {ArgsAcc ++ A, SynAcc ++ S}
                    end, {[], []}, Sorted),
    Post = lists:append([unreadable_args(U, Allowed, Opts)
                         || U <- by_depth([U || U <- Unreadable,
                                                not lists:any(fun(A) -> ?P:under(U, A) orelse ?P:under(A, U) end,
                                                              Allowed)])]),
    #{args => Head ++ Pre ++ RootArgs ++ Post, synthetic_targets => Synthetic}.

writable_root_args(#{root := Root} = W, Sorted, Unreadable, Allowed, BindsFsRoot, Opts, ProtectedNames) ->
    Target = canonical_target_if_symlinked(Root),
    %% 祖先已被遮 ⇒ 先在遮罩里补出挂载目标的各级目录（同深度取最先出现的）
    Masking = lists:foldl(fun(U, Best) ->
                              case ?P:under(Root, U) andalso (Best =:= undefined orelse ?P:depth(U) > ?P:depth(Best)) of
                                  true -> U;
                                  false -> Best
                              end
                          end, undefined, Unreadable),
    Pre = case Masking of
              undefined -> [];
              _ -> mount_target_parent_dirs(Root, Masking)
          end,
    Mount = case Target of undefined -> Root; _ -> Target end,
    Bind = case BindsFsRoot andalso Root =/= <<"/">> andalso Mount =:= <<"/">> of
               true -> [];
               false ->
                   [<<"--bind">>, Mount, Mount]
                       %% 根 bind 盖住了先前的 /dev 且带 nodev：再挂一次标准设备
                       ++ case Mount of
                              <<"/">> -> [<<"--dev">>, <<"/dev">>, <<"--bind-try">>, <<"/dev/shm">>, <<"/dev/shm">>];
                              _ -> []
                          end
           end,
    RO0 = [Sp || Sp <- maps:get(read_only_subpaths, W), not lists:member(Sp, Unreadable)],
    %% 属于更深一层可写根的只读子路径：照样校验，挂载留给那个根
    Deferred0 = [Sp || Sp <- RO0,
                       lists:any(fun(#{root := NR} = N) ->
                                     NR =/= Root andalso ?P:under(NR, Root) andalso ?P:under(Sp, NR)
                                         andalso contains_path(maps:get(read_only_subpaths, N), Sp)
                                 end, Sorted)],
    RO1 = lists:foldl(fun(Name, Acc) ->
                          PP = ?P:join(Root, Name),
                          case contains_path(Acc, PP) of true -> Acc; false -> Acc ++ [PP] end
                      end, RO0, maps:get(protected_metadata_names, W)),
    {RO, Deferred} = case Target of
                         undefined -> {RO1, Deferred0};
                         _ -> {remap(RO1, Root, Target), remap(Deferred0, Root, Target)}
                     end,
    {SubArgs, Syn} =
        lists:foldl(fun(Sub, {AAcc, SAcc}) ->
                        case first_writable_symlink_component(Sub, Allowed) of
                            undefined -> ok;
                            Link -> error({sandbox, bwrap_read_only_symlink, {Sub, Link}})
                        end,
                        case contains_path(Deferred, Sub) of
                            true -> {AAcc, SAcc};
                            false ->
                                {Xs, S} = read_only_subpath_args(Sub, Allowed, Opts, ProtectedNames),
                                {AAcc ++ Xs, SAcc ++ [S || S =/= undefined]}
                        end
                    end, {[], []}, by_depth(RO)),
    Nested0 = [U || U <- Unreadable, ?P:under(U, Root)],
    Nested = case Target of undefined -> Nested0; _ -> remap(Nested0, Root, Target) end,
    NestedArgs = lists:append([unreadable_args(U, Allowed, Opts) || U <- by_depth(Nested)]),
    {Pre ++ Bind ++ SubArgs ++ NestedArgs, Syn}.

full_filesystem(Command, Opts) ->
    #{args => [<<"--new-session">>, <<"--die-with-parent">>, <<"--bind">>, <<"/">>, <<"/">>,
               <<"--dev">>, <<"/dev">>, <<"--bind-try">>, <<"/dev/shm">>, <<"/dev/shm">>,
               <<"--unshare-user">>, <<"--unshare-ipc">>]
              ++ [<<"--unshare-pid">> || not maps:get(inherit_pid, Opts)]
              ++ [<<"--unshare-net">> || unshare_network(Opts)]
              ++ [X || maps:get(mount_proc, Opts), X <- [<<"--proc">>, <<"/proc">>]]
              ++ [<<"--cap-drop">>, <<"ALL">>, <<"--">>]
              ++ Command,
      synthetic_targets => []}.

%% @doc 完整参数：全盘可写且没有 deny glob ⇒ 网络放行时原样返回命令（不包），否则
%% 只隔网络；其余 ⇒ 受限文件系统
-spec build([binary()], beamai_sandbox_policy:policy(), beamai_sandbox_policy:context(), binary(), map()) -> map().
build(Command, Pol, Ctx, CommandCwd, Opts0) ->
    Opts = maps:merge(?DEFAULTS, Opts0),
    Globs = beamai_sandbox_policy:unreadable_globs(Pol, Ctx),
    case beamai_sandbox_policy:full_disk_write_access(Pol) andalso Globs =:= [] of
        true ->
            case unshare_network(Opts) of
                true -> full_filesystem(Command, Opts);
                false -> #{args => Command, synthetic_targets => []}
            end;
        false ->
            #{args := FsArgs} = Fs = filesystem_args(Pol, Ctx, Opts),
            Real = case ?FS:real_path(CommandCwd) of undefined -> CommandCwd; R -> R end,
            Fs#{args => [<<"--new-session">>, <<"--die-with-parent">>]
                    ++ FsArgs
                    %% 显式要 user namespace（调用方是 uid 0 时 bwrap 不会自动开）
                    ++ [<<"--unshare-user">>]
                    ++ [<<"--unshare-pid">> || not maps:get(inherit_pid, Opts)]
                    ++ [<<"--unshare-ipc">>]
                    ++ [<<"--unshare-net">> || unshare_network(Opts)]
                    ++ [X || maps:get(mount_proc, Opts), X <- [<<"--proc">>, <<"/proc">>]]
                    %% 进入规范化后的命令目录：沙盒里只挂真实路径
                    ++ [<<"--chdir">>, Real, <<"--cap-drop">>, <<"ALL">>, <<"--">>]
                    ++ Command}
    end.
