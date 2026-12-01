%%%-------------------------------------------------------------------
%%% @doc 沙盒策略：条目式文件系统策略 + 网络策略，全是数据：
%%%
%%% - 策略 `#{file_system => restricted | unrestricted | external,
%%%          entries => [条目], network => restricted | enabled,
%%%          protected_names => [<<".git">>, ...], host_metadata_names => []}'
%%% - 条目 `#{path => 路径, access => read | write | deny}'；路径
%%%   `#{type => path, path => <<"/abs">>}' / `#{type => glob, pattern => <<"**/*.env">>}'
%%%   （只配 deny）/ `#{type => special, kind => root | minimal | project_roots |
%%%   tmpdir | slash_tmp, subpath => <<"docs">>}'。
%%% - 上下文（`path_context/2'）`#{cwd, project_roots, temporary_directories,
%%%   home_directory}'，都是绝对路径。
%%%
%%% 文件系统按**最具体的条目**定访问级别（同样具体按 read < write < deny 取大）；
%%% 可写根里的受保护名仍只读。路径判定一律词法（不跟符号链接；后端自己解真实
%%% 目标）。
%%%
%%% 只做 Linux（没有 Windows 分支）；网络只有 restricted / enabled 两档
%%% （没有 proxied 档，它依赖原生 LD_PRELOAD 桥，不移植）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_sandbox_policy).

-export([default_protected_names/0, literal/1, glob/1, special/1, special/2, entry/2,
         default_policy/0, policy/1, restricted/1, restricted/2, danger_full_access/0,
         read_only/0, read_only/1, external_sandbox/0, external_sandbox/1,
         workspace_write/0, workspace_write/1, workspace_write/2,
         path_context/1, path_context/2, context_for_cwd/1, context_for_cwd/2,
         is_restricted/1, all_protected_names/1, full_network_access/1,
         denied_read_restrictions/1, unsandboxed_execution_allowed/1,
         full_disk_read_access/1, full_disk_write_access/1, include_platform_defaults/1,
         requires_platform_sandbox/1, for_approved_command/1,
         matcher/2, m_resolve_access/2, m_metadata_write_denial/2, m_can_write/2,
         m_read_denied/2, m_writable_roots/1, m_readable_roots/1, m_unreadable_roots/1,
         unreadable_globs/2, resolve_gitdir/1, path_writable/2,
         resolve_access/3, can_write/3, read_denied/3, writable_roots/2,
         readable_roots/2, unreadable_roots/2, validate/1]).

-export_type([policy/0, entry/0, context/0, matcher/0, access/0, writable_root/0]).

-type access() :: read | write | deny.
-type path_spec() :: #{type := path, path := binary()}
                   | #{type := glob, pattern := binary()}
                   | #{type := special, kind := root | minimal | project_roots | tmpdir | slash_tmp,
                       subpath => binary()}.
-type entry() :: #{path := path_spec(), access := access()}.
-type policy() :: #{file_system := restricted | unrestricted | external, entries := [entry()],
                    network := restricted | enabled, protected_names := [binary()],
                    host_metadata_names := [binary()]}.
-type context() :: #{cwd := binary(), project_roots := [binary()] | undefined,
                     temporary_directories := [binary()], home_directory := binary() | undefined}.
-type matcher() :: map().
-type writable_root() :: #{root := binary(), read_only_subpaths := [binary()],
                           protected_metadata_names := [binary()]}.

-define(P, beamai_sandbox_paths).

%%====================================================================
%% 构造
%%====================================================================

%% @doc 缺省受保护名：版本库元数据、跨工具的智能体目录、AWS 凭据配置
-spec default_protected_names() -> [binary()].
default_protected_names() -> [<<".git">>, <<".agents">>, <<".aws">>].

access_rank(read) -> 0;
access_rank(write) -> 1;
access_rank(deny) -> 2.

-spec literal(binary()) -> path_spec().
literal(Path) -> #{type => path, path => Path}.

-spec glob(binary()) -> path_spec().
glob(Pattern) -> #{type => glob, pattern => Pattern}.

-spec special(atom()) -> path_spec().
special(Kind) -> #{type => special, kind => Kind}.

-spec special(atom(), binary() | undefined) -> path_spec().
special(Kind, undefined) -> special(Kind);
special(Kind, Subpath) -> #{type => special, kind => Kind, subpath => Subpath}.

%% @doc 条目；Path 是二进制 ⇒ 字面路径
-spec entry(binary() | path_spec(), access()) -> entry().
entry(Path, Access) when is_binary(Path) -> #{path => literal(Path), access => Access};
entry(Path, Access) -> #{path => Path, access => Access}.

%% @doc 缺省：受限、无条目、断网、缺省受保护名
-spec default_policy() -> policy().
default_policy() ->
    #{file_system => restricted, entries => [], network => restricted,
      protected_names => default_protected_names(), host_metadata_names => []}.

%% @doc 缺省之上并入 M
-spec policy(map()) -> policy().
policy(M) -> maps:merge(default_policy(), M).

net(true) -> enabled;
net(false) -> restricted.

%% @doc 条目式（缺省断网）
-spec restricted([entry()]) -> policy().
restricted(Entries) -> restricted(Entries, restricted).

-spec restricted([entry()], restricted | enabled) -> policy().
restricted(Entries, Network) -> policy(#{file_system => restricted, entries => Entries, network => Network}).

%% @doc 不限文件系统、放行网络
-spec danger_full_access() -> policy().
danger_full_access() -> policy(#{file_system => unrestricted, network => enabled}).

%% @doc 全盘只读（缺省断网）
-spec read_only() -> policy().
read_only() -> read_only(false).

-spec read_only(boolean()) -> policy().
read_only(NetworkAccess) -> restricted([entry(special(root), read)], net(NetworkAccess)).

%% @doc 已在外部沙盒里：不限文件系统，网络按参数
-spec external_sandbox() -> policy().
external_sandbox() -> external_sandbox(false).

-spec external_sandbox(boolean()) -> policy().
external_sandbox(NetworkAccess) -> policy(#{file_system => external, network => net(NetworkAccess)}).

%% @doc 全盘只读 + 项目根可写 + /tmp、$TMPDIR 可写（各自可排除）+ WritableRoots
-spec workspace_write() -> policy().
workspace_write() -> workspace_write([]).

-spec workspace_write([binary()]) -> policy().
workspace_write(Roots) -> workspace_write(Roots, #{}).

%% @doc Opts：`network_access' / `exclude_tmpdir' / `exclude_slash_tmp'（缺省都是 false）
-spec workspace_write([binary()], map()) -> policy().
workspace_write(Roots, Opts) ->
    [error({path_not_absolute, R}) || R <- Roots, not ?P:absolute(R)],
    Entries = [entry(special(root), read), entry(special(project_roots), write)]
        ++ [entry(special(slash_tmp), write) || not maps:get(exclude_slash_tmp, Opts, false)]
        ++ [entry(special(tmpdir), write) || not maps:get(exclude_tmpdir, Opts, false)]
        ++ [entry(literal(R), write) || R <- Roots],
    restricted(Entries, net(maps:get(network_access, Opts, false))).

%%====================================================================
%% 上下文
%%====================================================================

%% @doc 解析策略条目用的路径上下文（Cwd 必须是绝对路径）
-spec path_context(binary()) -> context().
path_context(Cwd) -> path_context(Cwd, #{}).

%% @doc Opts：`project_roots'（缺省 = Cwd）`temporary_directories' `home_directory'
-spec path_context(binary(), map()) -> context().
path_context(Cwd, Opts) ->
    ?P:absolute(Cwd) orelse error({path_not_absolute, Cwd}),
    #{cwd => ?P:normalize(Cwd),
      project_roots => maps:get(project_roots, Opts, undefined),
      temporary_directories => maps:get(temporary_directories, Opts, []),
      home_directory => maps:get(home_directory, Opts, undefined)}.

%% @doc 本机的缺省上下文：临时目录取 $TMPDIR（非空且是绝对路径时），家目录取 $HOME
-spec context_for_cwd(binary()) -> context().
context_for_cwd(Cwd) -> context_for_cwd(Cwd, undefined).

-spec context_for_cwd(binary(), [binary()] | undefined) -> context().
context_for_cwd(Cwd, ProjectRoots) ->
    Tmp = case os:getenv("TMPDIR") of
              false -> [];
              T -> B = unicode:characters_to_binary(T),
                   case ?P:absolute(B) of true -> [B]; false -> [] end
          end,
    Home = case os:getenv("HOME") of
               false -> undefined;
               "" -> undefined;
               H -> unicode:characters_to_binary(H)
           end,
    path_context(Cwd, #{project_roots => ProjectRoots, temporary_directories => Tmp, home_directory => Home}).

effective_project_roots(#{cwd := Cwd, project_roots := Roots}) ->
    case Roots of
        [_ | _] -> [?P:normalize(R) || R <- Roots, ?P:absolute(R)];
        _ -> [Cwd]
    end.

%%====================================================================
%% 与上下文无关的判定
%%====================================================================

-spec is_restricted(policy()) -> boolean().
is_restricted(#{file_system := FS}) -> FS =:= restricted.

%% @doc 受保护名全集：protected_names 后接 host_metadata_names，去重保序
-spec all_protected_names(policy()) -> [binary()].
all_protected_names(Pol) ->
    ?P:distinct(maps:get(protected_names, Pol, []) ++ maps:get(host_metadata_names, Pol, [])).

-spec full_network_access(policy()) -> boolean().
full_network_access(#{network := N}) -> N =:= enabled.

special_kind(#{path := #{type := special, kind := K}}, K) -> true;
special_kind(_, _) -> false.

root_access(Pol, Pred) ->
    is_restricted(Pol) andalso
        lists:any(fun(E) -> special_kind(E, root) andalso Pred(maps:get(access, E)) end, maps:get(entries, Pol)).

%% @doc 有 deny 条目 ⇒ 只有沙盒能兑现 ⇒ 永不裸跑
-spec denied_read_restrictions(policy()) -> boolean().
denied_read_restrictions(Pol) ->
    is_restricted(Pol) andalso lists:any(fun(#{access := A}) -> A =:= deny end, maps:get(entries, Pol)).

%% @doc 不带沙盒跑仍能兑现这份策略（没有 deny）
-spec unsandboxed_execution_allowed(policy()) -> boolean().
unsandboxed_execution_allowed(Pol) -> not denied_read_restrictions(Pol).

%% @doc 全盘可读：不限 / 外部沙盒；或根可读且没有 deny 条目
-spec full_disk_read_access(policy()) -> boolean().
full_disk_read_access(Pol) ->
    (not is_restricted(Pol))
        orelse (root_access(Pol, fun(A) -> A =/= deny end) andalso not denied_read_restrictions(Pol)).

trim_path(P) ->
    case ?P:absolute(P) of true -> ?P:normalize(P); false -> P end.

special_matches_literal(#{kind := root}, Path) -> ?P:absolute(Path) andalso ?P:normalize(Path) =:= <<"/">>;
special_matches_literal(#{kind := slash_tmp}, Path) -> ?P:absolute(Path) andalso ?P:normalize(Path) =:= <<"/tmp">>;
special_matches_literal(_, _) -> false.

%% 不靠 cwd 就能判定两条指向同一目标（glob 条目在 write_narrowing_entries 里先一步判为
%% 收窄，到不了这里）
shares_target(#{type := path, path := A}, #{type := path, path := B}) -> trim_path(A) =:= trim_path(B);
shares_target(#{type := special, kind := K} = A, #{type := special, kind := K} = B) ->
    K =/= project_roots orelse maps:get(subpath, A, undefined) =:= maps:get(subpath, B, undefined);
shares_target(#{type := path, path := P}, #{type := special} = S) -> special_matches_literal(S, P);
shares_target(#{type := special} = S, #{type := path, path := P}) -> special_matches_literal(S, P);
shares_target(_, _) -> false.

same_target_write_override(Pol, #{path := Path, access := Access}) ->
    lists:any(fun(#{path := P2, access := A2}) ->
                  A2 =:= write andalso access_rank(A2) > access_rank(Access) andalso shares_target(P2, Path)
              end, maps:get(entries, Pol)).

write_narrowing_entries(Pol) ->
    lists:any(fun(#{access := write}) -> false;
                 (#{path := #{type := path}} = E) -> not same_target_write_override(Pol, E);
                 (#{path := #{type := glob}}) -> true;
                 (#{path := #{type := special, kind := root}, access := A}) -> A =:= deny;
                 (#{path := #{type := special, kind := minimal}}) -> false;
                 (#{path := #{type := special}} = E) -> not same_target_write_override(Pol, E)
              end, maps:get(entries, Pol)).

%% @doc 全盘可写：不限 / 外部沙盒；或根可写且没有真正收窄它的条目
-spec full_disk_write_access(policy()) -> boolean().
full_disk_write_access(Pol) ->
    (not is_restricted(Pol))
        orelse (root_access(Pol, fun(A) -> A =:= write end) andalso not write_narrowing_entries(Pol)).

%% @doc 后端要不要加平台缺省可读目录（有可读的 minimal 且不是全盘可读）
-spec include_platform_defaults(policy()) -> boolean().
include_platform_defaults(Pol) ->
    not full_disk_read_access(Pol) andalso is_restricted(Pol)
        andalso lists:any(fun(E) -> special_kind(E, minimal) andalso maps:get(access, E) =/= deny end,
                          maps:get(entries, Pol)).

%% @doc 要不要平台沙盒：断网 ⇒ 除外部沙盒外都要；放行网络 ⇒ 受限且不是全盘可写才要
-spec requires_platform_sandbox(policy()) -> boolean().
requires_platform_sandbox(#{network := enabled} = Pol) ->
    is_restricted(Pol) andalso not full_disk_write_access(Pol);
requires_platform_sandbox(#{file_system := FS}) ->
    FS =/= external.

%% @doc 批准过的升级命令用的策略：根可写，但保留全部 deny 条目与网络
-spec for_approved_command(policy()) -> policy().
for_approved_command(Pol) ->
    case is_restricted(Pol) of
        false -> Pol;
        true ->
            Denies = lists:usort([E || #{access := deny} = E <- maps:get(entries, Pol)]),
            Pol#{entries => [entry(special(root), write) | Denies]}
    end.

%%====================================================================
%% 解析（matcher）
%%====================================================================

resolve_entry_paths(#{type := path, path := P}, #{cwd := Cwd}) -> [?P:resolve(P, Cwd)];
resolve_entry_paths(#{type := glob}, _Ctx) -> [];
resolve_entry_paths(#{type := special, kind := root}, _Ctx) -> [<<"/">>];
resolve_entry_paths(#{type := special, kind := project_roots} = S, Ctx) ->
    case maps:get(subpath, S, undefined) of
        undefined -> effective_project_roots(Ctx);
        Sub -> [J || R <- effective_project_roots(Ctx), J <- [?P:join_scoped(R, Sub)], J =/= undefined]
    end;
resolve_entry_paths(#{type := special, kind := tmpdir}, #{temporary_directories := Ts}) ->
    [?P:normalize(T) || T <- Ts, ?P:absolute(T)];
resolve_entry_paths(#{type := special, kind := slash_tmp}, _Ctx) -> [<<"/tmp">>];
resolve_entry_paths(#{type := special}, _Ctx) -> [].

trim_start_separators(<<"/", Rest/binary>>) -> trim_start_separators(Rest);
trim_start_separators(B) -> B.

%% deny glob 按 cwd / 家目录解析成绝对模式 ⇒ {模式表, 有解析不了的?}
deny_glob_patterns(Pol, Ctx) ->
    case is_restricted(Pol) of
        false -> {[], false};
        true ->
            lists:foldl(
              fun(#{access := deny, path := #{type := glob, pattern := Pat}}, {Acc, Unresolved}) ->
                      case Pat of
                          <<"~/", Rest/binary>> ->
                              case maps:get(home_directory, Ctx, undefined) of
                                  undefined -> {Acc, true};
                                  Home -> {Acc ++ [<<(?P:normalize(Home))/binary, "/", (trim_start_separators(Rest))/binary>>], Unresolved}
                              end;
                          _ ->
                              case ?P:absolute(Pat) of
                                  true -> {Acc ++ [Pat], Unresolved};
                                  false -> {Acc ++ [<<(maps:get(cwd, Ctx))/binary, "/", Pat/binary>>], Unresolved}
                              end
                      end;
                 (_, Acc) -> Acc
              end, {[], false}, maps:get(entries, Pol))
    end.

%% @doc 一份策略在一个上下文里解析好的条目与 deny 匹配器（不可变）
-spec matcher(policy(), context()) -> matcher().
matcher(Pol, Ctx) ->
    Entries = case is_restricted(Pol) of
                  true -> [#{path => P, access => A, depth => ?P:depth(P)}
                           || #{path := Spec, access := A} <- maps:get(entries, Pol),
                              P <- resolve_entry_paths(Spec, Ctx)];
                  false -> []
              end,
    {Patterns, Unresolved} = deny_glob_patterns(Pol, Ctx),
    Globs = [beamai_sandbox_glob:compile(G) || G <- Patterns],
    #{policy => Pol,
      context => Ctx,
      entries => Entries,
      full_write => full_disk_write_access(Pol),
      protected_names => all_protected_names(Pol),
      denied_roots => [P || #{access := deny, path := P} <- Entries, P =/= <<"/">>],
      deny_globs => [G || G <- Globs, G =/= undefined],
      invalid_glob => Unresolved orelse lists:member(undefined, Globs)}.

as_matcher(#{deny_globs := _} = M, _Ctx) -> M;
as_matcher(Pol, Ctx) -> matcher(Pol, Ctx).

%% @doc 某路径的访问级别（最具体条目；没有条目覆盖 ⇒ deny）
-spec m_resolve_access(matcher(), binary()) -> access().
m_resolve_access(#{policy := Pol, context := #{cwd := Cwd}, entries := Entries}, Path) ->
    case is_restricted(Pol) of
        false -> write;
        true ->
            PP = ?P:resolve(Path, Cwd),
            Best = lists:foldl(fun(#{path := EP, depth := D, access := A} = E, B) ->
                                   case ?P:under(PP, EP) of
                                       false -> B;
                                       true ->
                                           case B of
                                               undefined -> E;
                                               #{depth := BD} when D > BD -> E;
                                               #{depth := BD, access := BA} when D =:= BD ->
                                                   case access_rank(A) > access_rank(BA) of
                                                       true -> E;
                                                       false -> B
                                                   end;
                                               _ -> B
                                           end
                                   end
                               end, undefined, Entries),
            case Best of
                undefined -> deny;
                #{access := A} -> A
            end
    end.

%% @doc 写 Path 会碰到哪个受保护名（没有显式 write 条目放开它时）；不碰 ⇒ undefined
-spec m_metadata_write_denial(matcher(), binary()) -> binary() | undefined.
m_metadata_write_denial(#{policy := Pol, context := #{cwd := Cwd}, entries := Entries,
                          protected_names := Names}, Path) ->
    case is_restricted(Pol) of
        false -> undefined;
        true ->
            PP = ?P:resolve(Path, Cwd),
            Hits = [{C, N} || #{access := write, path := EP} <- Entries, N <- Names,
                              C <- [?P:join(EP, N)], ?P:under(PP, C)],
            case Hits of
                [] -> undefined;
                [{Protected, N} | _] ->
                    Opened = lists:any(fun(#{access := write, path := EP}) ->
                                               ?P:under(PP, EP) andalso ?P:under(EP, Protected);
                                          (_) -> false
                                       end, Entries),
                    case Opened of true -> undefined; false -> N end
            end
    end.

%% @doc 可写：级别为 write 且不碰受保护名（全盘可写时不查）
-spec m_can_write(matcher(), binary()) -> boolean().
m_can_write(#{context := #{cwd := Cwd}, full_write := FullWrite} = M, Path) ->
    PP = ?P:resolve(Path, Cwd),
    m_resolve_access(M, PP) =:= write andalso (FullWrite orelse m_metadata_write_denial(M, PP) =:= undefined).

%% @doc 被 deny 条目（路径及其下 / glob）挡住读
-spec m_read_denied(matcher(), binary()) -> boolean().
m_read_denied(#{policy := Pol, context := #{cwd := Cwd}} = M, Path) ->
    case is_restricted(Pol) of
        false -> false;
        true ->
            maps:get(invalid_glob, M) orelse begin
                PP = ?P:resolve(Path, Cwd),
                lists:any(fun(R) -> ?P:under(PP, R) end, maps:get(denied_roots, M))
                    orelse lists:any(fun(G) -> beamai_sandbox_glob:matches(G, PP) end, maps:get(deny_globs, M))
            end
    end.

%% @doc .git 是 `gitdir: <path>' 指针文件 ⇒ 指向的（存在的）目录；否则 undefined
-spec resolve_gitdir(binary()) -> binary() | undefined.
resolve_gitdir(DotGit) ->
    case beamai_sandbox_fs:is_regular(beamai_sandbox_fs:stat(DotGit, false)) of
        false -> undefined;
        true ->
            case file:read_file(DotGit) of
                {ok, Bin} ->
                    case binary:split(string:trim(Bin), <<":">>) of
                        [Key, Raw0] ->
                            Raw = string:trim(Raw0),
                            case {string:trim(Key), Raw, ?P:dirname(DotGit)} of
                                {<<"gitdir">>, R, Base} when R =/= <<>>, Base =/= undefined ->
                                    Resolved = ?P:resolve(R, Base),
                                    case beamai_sandbox_fs:lexists(Resolved) of
                                        true -> Resolved;
                                        false -> undefined
                                    end;
                                _ -> undefined
                            end;
                        _ -> undefined
                    end;
                {error, _} -> undefined
            end
    end.

%% 可写根下缺省只读的子路径：存在的受保护名；宿主元数据名在项目根下即使不存在也算
default_read_only_subpaths(Pol, Root, IsCwd) ->
    ?P:distinct(
      lists:append(
        [begin
             Path = ?P:join(Root, Name),
             Host = lists:member(Name, maps:get(host_metadata_names, Pol, [])),
             GitDir = case Name =:= <<".git">> andalso beamai_sandbox_fs:is_regular(beamai_sandbox_fs:stat(Path, false)) of
                          true -> resolve_gitdir(Path);
                          false -> undefined
                      end,
             [GitDir || GitDir =/= undefined]
                 ++ [Path || beamai_sandbox_fs:lexists(Path) orelse (Host andalso IsCwd)]
         end || Name <- all_protected_names(Pol)])).

%% @doc 可写根 `[#{root, read_only_subpaths, protected_metadata_names}]'；全盘可写 ⇒ []
-spec m_writable_roots(matcher()) -> [writable_root()].
m_writable_roots(#{entries := Entries, protected_names := Names, policy := Pol, context := Ctx} = M) ->
    HasWrite = fun(Es) -> lists:any(fun(#{access := A}) -> A =:= write end, Es) end,
    case maps:get(full_write, M) orelse not HasWrite(Entries) of
        true -> [];
        false ->
            %% 只留「声明的级别与实际可写性一致」的条目
            Effective = [E || #{access := A, path := P} = E <- Entries, (A =:= write) =:= m_can_write(M, P)],
            case HasWrite(Effective) of
                false -> [];
                true ->
                    Git = lists:member(<<".git">>, Names),
                    Extra = [#{path => G, access => read, depth => ?P:depth(G)}
                             || Git, #{access := write, path := P} <- Effective,
                                G <- [resolve_gitdir(?P:join(P, <<".git">>))], G =/= undefined,
                                not lists:any(fun(#{path := EP}) -> ?P:same(EP, G) end, Entries)],
                    Prepared = Effective ++ Extra,
                    Cwd = maps:get(cwd, Ctx),
                    [begin
                         Protected = [N || N <- Names, not m_can_write(M, ?P:join(Root, N))],
                         IsCwd = ?P:same(Root, Cwd),
                         Defaults = [Sp || Sp <- default_read_only_subpaths(Pol, Root, IsCwd),
                                           not lists:any(fun(#{path := EP}) -> ?P:same(EP, Sp) end, Entries)],
                         Nested = [EP || #{access := A, path := EP} <- Prepared, A =/= write,
                                         not ?P:same(EP, Root), ?P:under(EP, Root)],
                         #{root => Root, read_only_subpaths => ?P:distinct(Defaults ++ Nested),
                           protected_metadata_names => Protected}
                     end || Root <- ?P:distinct([P || #{access := write, path := P} <- Prepared])]
            end
    end.

%% @doc 显式可读根（全盘可读 ⇒ []）
-spec m_readable_roots(matcher()) -> [binary()].
m_readable_roots(#{policy := Pol, entries := Entries} = M) ->
    case full_disk_read_access(Pol) of
        true -> [];
        false -> ?P:distinct([P || #{access := A, path := P} <- Entries, A =/= deny, m_resolve_access(M, P) =/= deny])
    end.

%% @doc 显式不可读根（文件系统根除外）
-spec m_unreadable_roots(matcher()) -> [binary()].
m_unreadable_roots(#{policy := Pol, entries := Entries} = M) ->
    case is_restricted(Pol) of
        false -> [];
        true -> ?P:distinct([P || #{access := deny, path := P} <- Entries,
                                  m_resolve_access(M, P) =:= deny, P =/= <<"/">>])
    end.

%% @doc deny 的 glob，解析成绝对模式、排序去重
-spec unreadable_globs(policy(), context()) -> [binary()].
unreadable_globs(Pol, Ctx) ->
    {Patterns, _} = deny_glob_patterns(Pol, Ctx),
    lists:usort(Patterns).

%% @doc 可写根的判定：在根下、不在只读子路径下、第一层分量不是受保护名
-spec path_writable(writable_root(), binary()) -> boolean().
path_writable(#{root := Root, read_only_subpaths := RO, protected_metadata_names := Names}, Path) ->
    PP = ?P:normalize(Path),
    ?P:under(PP, Root)
        andalso not lists:any(fun(Sp) -> ?P:under(PP, Sp) end, RO)
        andalso not lists:any(fun(N) -> ?P:under(PP, ?P:join(Root, N)) end, Names).

%% 便捷：直接拿策略 + 上下文
-spec resolve_access(policy(), context(), binary()) -> access().
resolve_access(Pol, Ctx, Path) -> m_resolve_access(as_matcher(Pol, Ctx), Path).
-spec can_write(policy(), context(), binary()) -> boolean().
can_write(Pol, Ctx, Path) -> m_can_write(as_matcher(Pol, Ctx), Path).
-spec read_denied(policy(), context(), binary()) -> boolean().
read_denied(Pol, Ctx, Path) -> m_read_denied(as_matcher(Pol, Ctx), Path).
-spec writable_roots(policy(), context()) -> [writable_root()].
writable_roots(Pol, Ctx) -> m_writable_roots(as_matcher(Pol, Ctx)).
-spec readable_roots(policy(), context()) -> [binary()].
readable_roots(Pol, Ctx) -> m_readable_roots(as_matcher(Pol, Ctx)).
-spec unreadable_roots(policy(), context()) -> [binary()].
unreadable_roots(Pol, Ctx) -> m_unreadable_roots(as_matcher(Pol, Ctx)).

%% @doc 形状校验
-spec validate(term()) -> ok | {error, term()}.
validate(#{file_system := FS, entries := Es, network := N, protected_names := PN,
           host_metadata_names := HN})
  when is_list(Es), is_list(PN), is_list(HN) ->
    Checks = [{file_system, lists:member(FS, [restricted, unrestricted, external])},
              {network, lists:member(N, [restricted, enabled])},
              {names, lists:all(fun is_binary/1, PN ++ HN)}]
        ++ [{{entry, E}, valid_entry(E)} || E <- Es],
    case [What || {What, false} <- Checks] of
        [] -> ok;
        Bad -> {error, {invalid_policy, Bad}}
    end;
validate(Other) ->
    {error, {invalid_policy, Other}}.

valid_entry(#{path := Spec, access := A}) ->
    lists:member(A, [read, write, deny]) andalso valid_spec(Spec);
valid_entry(_) -> false.

valid_spec(#{type := path, path := P}) -> is_binary(P);
valid_spec(#{type := glob, pattern := P}) -> is_binary(P);
valid_spec(#{type := special, kind := K} = S) ->
    lists:member(K, [root, minimal, project_roots, tmpdir, slash_tmp])
        andalso is_binary(maps:get(subpath, S, <<>>));
valid_spec(_) -> false.
