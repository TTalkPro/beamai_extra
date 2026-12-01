%%%-------------------------------------------------------------------
%%% @doc 把沙盒策略当进程内的路径守卫用：在本进程里读写文件的工具
%%% 碰路径前问它，受的是与子进程沙盒**同一份**策略。
%%%
%%% - deny 条目（路径及其下、glob）⇒ 读写都拒（read_denied）；
%%% - 读：覆盖它的最具体条目可读才放（read_outside_roots）；
%%% - 写：最具体条目是 write 且不碰受保护名才放（protected_path），否则 write_denied。
%%%
%%% 条目在 `new/2' 时解析一次；不可变 ⇒ 可以在多个进程里共用。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_sandbox_path_policy).

-export([new/2, check/3]).

-export_type([guard/0, verdict/0]).

-type guard() :: beamai_sandbox_policy:matcher().
-type verdict() :: ok | {deny, read_denied | read_outside_roots | write_denied
                              | {protected_path, binary()}, binary()}.

%% @doc 策略 + 上下文 ⇒ 守卫
-spec new(beamai_sandbox_policy:policy(), beamai_sandbox_policy:context()) -> guard().
new(Pol, Ctx) -> beamai_sandbox_policy:matcher(Pol, Ctx).

%% @doc 路径判定（相对路径按上下文的 cwd 解析）
-spec check(guard(), binary(), read | write) -> verdict().
check(M, Path, Access) ->
    Full = beamai_sandbox_paths:resolve(Path, maps:get(cwd, maps:get(context, M))),
    case beamai_sandbox_policy:m_read_denied(M, Full) of
        true -> {deny, read_denied, Full};
        false when Access =:= read ->
            case beamai_sandbox_policy:m_resolve_access(M, Full) of
                deny -> {deny, read_outside_roots, Full};
                _ -> ok
            end;
        false ->
            case beamai_sandbox_policy:m_can_write(M, Full) of
                true -> ok;
                false ->
                    case beamai_sandbox_policy:m_resolve_access(M, Full) =:= write
                         andalso beamai_sandbox_policy:m_metadata_write_denial(M, Full) of
                        Name when is_binary(Name) -> {deny, {protected_path, Name}, Full};
                        _ -> {deny, write_denied, Full}
                    end
            end
    end.
