%%%-------------------------------------------------------------------
%%% @doc Linux 后端：系统 bubblewrap。
%%%
%%% `probe/1' 找 bwrap 并试跑一次，确认非特权 user namespace 真能用（AppArmor、容器、
%%% WSL1 常见起不来，报原因）；`wrap/3' 把执行请求改写成 `bwrap … -- 原 argv'：
%%% / 只读、可写根回绑、根下受保护名 / 只读子路径再只读、deny 路径遮掉、
%%% --unshare-user/pid/ipc、断网时 --unshare-net、--new-session --die-with-parent
%%% --cap-drop ALL。⛔ 随带 bwrap：只找系统里的。
%%%
%%% 选项 `#{bwrap_path => undefined, search_paths => undefined（= $PATH）,
%%% mount_proc => true, protect_missing_metadata_names => true, probe_timeout_ms => 2000}'。
%%%
%%% 不移植：Landlock（要原生件）、网络代理（:proxied，要 LD_PRELOAD 桥）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_sandbox_bwrap).

-behaviour(beamai_sandbox).

-include_lib("kernel/include/file.hrl").

-export([probe/1, wrap/3]).
-export([find_executable/5, default_search_paths/0, user_namespace_access/2,
         proc_mount_failure/1, proc_version_indicates_wsl1/1, wsl1/0, preflight_arguments/1]).

-define(P, beamai_sandbox_paths).
-define(FS, beamai_sandbox_fs).
-define(NAME, <<"bwrap">>).
-define(DEFAULTS, #{bwrap_path => undefined, search_paths => undefined, mount_proc => true,
                    protect_missing_metadata_names => true, probe_timeout_ms => 2000}).
-define(USERNS_FAILURES, [<<"loopback: Failed RTM_NEWADDR">>, <<"loopback: Failed RTM_NEWLINK">>,
                          <<"setting up uid map: Permission denied">>,
                          <<"No permissions to create a new namespace">>]).

%%====================================================================
%% beamai_sandbox 回调
%%====================================================================

%% @doc 能力（按选项缓存）
probe(Opts0) ->
    Opts = maps:merge(?DEFAULTS, Opts0),
    beamai_sandbox_registry:cached_probe({?MODULE, Opts}, fun() -> run_probe(Opts) end).

%% @doc 改写函数：执行请求 ⇒ {bwrap 包好的请求, 收尾函数}
wrap(Opts0, Pol, Ctx) ->
    Opts = maps:merge(?DEFAULTS, Opts0),
    Caps = probe(Opts),
    case Caps of
        #{available := true, path := _} -> ok;
        _ -> error({sandbox, unavailable, maps:get(unavailable_reason, Caps, bwrap_missing)})
    end,
    %% 带策略再找一遍：沙盒里改得了的 bwrap 不用
    Bwrap = case maps:get(bwrap_path, Opts) of
                undefined ->
                    case find_executable(<<"bwrap">>, search_paths(Opts), current_directory(), Pol, Ctx) of
                        undefined -> error({sandbox, bwrap_untrusted, maps:get(path, Caps)});
                        B -> B
                    end;
                B -> B
            end,
    BwrapOpts = #{mount_proc => maps:get(mount_proc, Caps, true), network => maps:get(network, Pol),
                  protect_missing_metadata_names => maps:get(protect_missing_metadata_names, Opts)},
    fun(Req) -> rewrite(Bwrap, Pol, Ctx, BwrapOpts, Req) end.

%%====================================================================
%% 改写
%%====================================================================

rewrite(_Bwrap, _Pol, _Ctx, _BwrapOpts, #{argv := []} = Req) ->
    {Req, fun() -> ok end};
rewrite(Bwrap, Pol, Ctx, BwrapOpts, #{argv := Argv} = Req) ->
    Cwd = maps:get(cwd, Ctx),
    CommandCwd = case maps:get(cwd, Req, undefined) of
                     undefined -> Cwd;
                     Wd -> ?P:resolve(Wd, Cwd)
                 end,
    Mask = case needs_mask(Pol) of
               true -> beamai_sandbox_registry:mask_file();
               false -> undefined
           end,
    #{args := Args, synthetic_targets := Targets} =
        beamai_sandbox_registry:locked(fun() ->
            B = beamai_sandbox_bwrap_args:build(Argv, Pol, Ctx, CommandCwd,
                                                BwrapOpts#{mask_file => Mask,
                                                           synthetic => fun beamai_sandbox_registry:is_synthetic/1}),
            {B, maps:get(synthetic_targets, B)}
        end),
    Release = fun() -> beamai_sandbox_registry:release_synthetic(Targets) end,
    case Args =:= Argv andalso Targets =:= [] of
        true -> {Req, Release};
        %% bwrap 用 --chdir 进命令目录；端口的 cd 留在宿主侧的同一目录（存在才设）
        false -> {Req#{argv => [Bwrap | Args]}, Release}
    end.

needs_mask(Pol) ->
    beamai_sandbox_policy:is_restricted(Pol)
        andalso lists:any(fun(#{access := A}) -> A =:= deny end, maps:get(entries, Pol)).

%%====================================================================
%% 探测
%%====================================================================

run_probe(Opts) ->
    case {?FS:is_linux(), wsl1()} of
        {false, _} -> unavailable(bwrap_not_linux);
        {_, true} -> unavailable(bwrap_wsl1);
        _ ->
            Explicit = maps:get(bwrap_path, Opts),
            Path = case Explicit of
                       undefined -> find_executable(<<"bwrap">>, search_paths(Opts), current_directory(),
                                                    undefined, undefined);
                       E ->
                           case ?FS:is_regular(?FS:stat(E, true)) andalso ?FS:access(E, execute) =:= ok of
                               true -> E;
                               false -> undefined
                           end
                   end,
            Timeout = maps:get(probe_timeout_ms, Opts),
            case Path of
                undefined -> unavailable({bwrap_missing, Explicit});
                _ ->
                    case user_namespace_access(Path, Timeout) of
                        #{available := false, failure := F} ->
                            (unavailable({bwrap_userns_blocked, F}))#{path => Path};
                        _ ->
                            Proc = maps:get(mount_proc, Opts) andalso begin
                                R = run_capturing_stderr(Path, preflight_arguments(true), Timeout),
                                (not maps:get(exited, R)) orelse not proc_mount_failure(maps:get(stderr, R))
                            end,
                            (capabilities(true, undefined))#{path => Path, mount_proc => Proc}
                    end
            end
    end.

capabilities(Available, Reason) ->
    #{name => ?NAME, available => Available, unavailable_reason => Reason,
      uses_seccomp => false, network_isolated => true}.

unavailable(Reason) -> capabilities(false, Reason).

%% @doc 挂 /proc 的预检参数（只读挂平台缺省目录，⛔ 绑整个文件系统）
-spec preflight_arguments(boolean()) -> [binary()].
preflight_arguments(MountProc) ->
    Pol = beamai_sandbox_policy:restricted([beamai_sandbox_policy:entry(beamai_sandbox_policy:special(minimal), read)]),
    True = case {?FS:lexists(<<"/usr/bin/true">>), ?FS:lexists(<<"/bin/true">>)} of
               {true, _} -> <<"/usr/bin/true">>;
               {_, true} -> <<"/bin/true">>;
               _ -> <<"true">>
           end,
    maps:get(args, beamai_sandbox_bwrap_args:build([True], Pol, beamai_sandbox_policy:path_context(<<"/">>), <<"/">>,
                                                   #{mount_proc => MountProc,
                                                     protect_missing_metadata_names => false})).

search_paths(#{search_paths := undefined}) -> default_search_paths();
search_paths(#{search_paths := Ps}) -> Ps.

current_directory() ->
    {ok, D} = file:get_cwd(),
    unicode:characters_to_binary(D).

%% @doc 缺省搜索路径：$PATH
-spec default_search_paths() -> [binary()].
default_search_paths() ->
    case os:getenv("PATH") of
        false -> [];
        P -> [unicode:characters_to_binary(S) || S <- string:split(P, ":", all), S =/= ""]
    end.

%% 属主（能先 chmod 再写）或按有效身份判可写；判不出 ⇒ 当作改得了（⛔ 把未验证的当可信）
current_user_can_modify(Path) ->
    case ?FS:stat(Path, true) of
        undefined -> true;
        #file_info{uid = Uid} ->
            Uid =:= ?FS:effective_uid()
                orelse ?FS:access(Path, write) =:= ok
    end.

canonical_roots(Roots) ->
    [case ?FS:real_path(R) of
         undefined -> W;
         R -> W;
         C -> W#{root => C,
                 read_only_subpaths => [case ?P:same(Sp, R) of
                                            true -> C;
                                            false ->
                                                case ?P:under(Sp, R) of
                                                    true -> ?P:join(C, ?P:relative(R, Sp));
                                                    false -> Sp
                                                end
                                        end || Sp <- maps:get(read_only_subpaths, W)]}
     end || #{root := R} = W <- Roots].

%% @doc 在 SearchPaths 里按序找第一个可执行的 Program（规范化成真实路径）；跳过：
%% 在非根 cwd 之下的；策略允许写且当前用户改得了的；任一祖先目录策略允许写、不是
%% 只读子路径且用户改得了的。Pol 为 undefined ⇒ 只做 cwd 这一条
-spec find_executable(binary(), [binary()], binary(), beamai_sandbox_policy:policy() | undefined,
                      beamai_sandbox_policy:context() | undefined) -> binary() | undefined.
find_executable(Program, SearchPaths, Cwd, Pol, Ctx) ->
    CanonicalCwd = case ?FS:real_path(Cwd) of undefined -> Cwd; C -> C end,
    CwdRoot = CanonicalCwd =:= <<"/">>,
    FullWrite = Pol =/= undefined andalso beamai_sandbox_policy:full_disk_write_access(Pol),
    Roots = case Pol =/= undefined andalso Ctx =/= undefined of
                true -> canonical_roots(beamai_sandbox_policy:writable_roots(Pol, Ctx));
                false -> []
            end,
    CanWrite = fun(Path) -> FullWrite orelse lists:any(fun(R) -> beamai_sandbox_policy:path_writable(R, Path) end, Roots) end,
    Pick = fun(Dir) ->
               Candidate = ?P:join(case ?P:absolute(Dir) of true -> Dir; false -> ?P:join(CanonicalCwd, Dir) end,
                                   Program),
               case ?FS:is_regular(?FS:stat(Candidate, true)) andalso ?FS:access(Candidate, execute) =:= ok of
                   false -> undefined;
                   true ->
                       case ?FS:real_path(Candidate) of
                           undefined -> undefined;
                           Path ->
                               UnderCwd = (not CwdRoot) andalso ?P:under(Path, CanonicalCwd),
                               Modifiable = Pol =/= undefined andalso
                                   ((CanWrite(Path) andalso current_user_can_modify(Path))
                                    orelse lists:any(fun(Component) ->
                                                         case ?P:dirname(Component) of
                                                             undefined -> false;
                                                             Parent ->
                                                                 CanWrite(Parent)
                                                                     andalso not lists:any(fun(#{read_only_subpaths := RO}) ->
                                                                                               lists:any(fun(Sp) -> ?P:same(Sp, Component) end, RO)
                                                                                           end, Roots)
                                                                     andalso current_user_can_modify(Parent)
                                                         end
                                                     end, ancestors(Path))),
                               case UnderCwd orelse Modifiable of
                                   true -> undefined;
                                   false -> Path
                               end
                       end
               end
           end,
    first_some([D || D <- SearchPaths, D =/= <<>>], Pick).

ancestors(undefined) -> [];
ancestors(Path) -> [Path | ancestors(?P:dirname(Path))].

first_some([], _F) -> undefined;
first_some([X | Rest], F) ->
    case F(X) of
        undefined -> first_some(Rest, F);
        V -> V
    end.

%% 起进程、只看 stderr（端口合流，/bin/true 本来没有 stdout）；超时 ⇒ exited = false
run_capturing_stderr(Program, Args, Timeout) ->
    R = beamai_sandbox_exec:run(#{argv => [Program | Args], timeout_ms => Timeout, max_output => 65536}),
    #{exited => not maps:get(timed_out, R), exit_code => maps:get(exit_code, R), stderr => maps:get(output, R)}.

%% @doc 试跑 `bwrap --unshare-user --unshare-net --ro-bind / / /bin/true'：stderr 是已知的
%% user namespace 失败 ⇒ 不可用（failure 是那一行）；成功 / 超时 / 别的失败 ⇒ 可用
-spec user_namespace_access(binary(), pos_integer()) -> #{available := boolean(), failure := binary() | undefined}.
user_namespace_access(Bwrap, Timeout) ->
    R = run_capturing_stderr(Bwrap, [<<"--unshare-user">>, <<"--unshare-net">>, <<"--ro-bind">>, <<"/">>, <<"/">>,
                                     <<"/bin/true">>], Timeout),
    case (not maps:get(exited, R)) orelse maps:get(exit_code, R) =:= 0 of
        true -> #{available => true, failure => undefined};
        false ->
            Stderr = maps:get(stderr, R),
            case [K || K <- ?USERNS_FAILURES, binary:match(Stderr, K) =/= nomatch] of
                [] -> #{available => true, failure => undefined};
                [K | _] ->
                    Line = hd([string:trim(L) || L <- binary:split(Stderr, <<"\n">>, [global]),
                                                 binary:match(L, K) =/= nomatch] ++ [K]),
                    #{available => false, failure => Line}
            end
    end.

%% @doc 挂 /proc 失败的 stderr
-spec proc_mount_failure(binary()) -> boolean().
proc_mount_failure(Stderr) ->
    Has = fun(S) -> binary:match(Stderr, S) =/= nomatch end,
    Has(<<"Can't mount proc">>) andalso Has(<<"/newroot/proc">>)
        andalso (Has(<<"Invalid argument">>) orelse Has(<<"Operation not permitted">>)
                 orelse Has(<<"Permission denied">>)).

%% @doc /proc/version 说明是 WSL1
-spec proc_version_indicates_wsl1(binary()) -> boolean().
proc_version_indicates_wsl1(Version) ->
    V = string:lowercase(Version),
    wsl_marker(V, V).

wsl_marker(Rest, V) ->
    case binary:match(Rest, <<"wsl">>) of
        nomatch ->
            binary:match(V, <<"microsoft">>) =/= nomatch andalso binary:match(V, <<"microsoft-standard">>) =:= nomatch;
        {Pos, 3} ->
            After = binary:part(Rest, Pos + 3, byte_size(Rest) - Pos - 3),
            case re:run(After, <<"^[0-9]+">>, [{capture, first, binary}]) of
                {match, [Digits]} when byte_size(Digits) =< 10 ->
                    case binary_to_integer(Digits) of
                        N when N =< 16#FFFFFFFF -> N =:= 1;
                        _ -> wsl_marker(After, V)
                    end;
                _ -> wsl_marker(After, V)
            end
    end.

%% @doc 本机是 WSL1
-spec wsl1() -> boolean().
wsl1() ->
    case file:read_file("/proc/version") of
        {ok, V} -> proc_version_indicates_wsl1(V);
        {error, _} -> false
    end.
