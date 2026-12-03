%%%-------------------------------------------------------------------
%%% @doc A2A 1.0 基础类型
%%%
%%% A2A 1.0 以 `specification/a2a.proto' 为准，JSON 形式按 ProtoJSON：
%%% 字段 camelCase，枚举写 proto 名（`TASK_STATE_COMPLETED'、`ROLE_USER'），
%%% 时间戳是 ISO 8601 UTC 毫秒串。
%%%
%%% 内部约定：
%%% - 任务状态用 atom（便于模式匹配），线上一律走本模块转换；
%%% - Message / Part / Artifact 在内部就是线上 JSON map（binary key），
%%%   入口处由 {@link beamai_a2a_convert} 校验；
%%% - 时间戳内部是毫秒整数，出线时转 ISO 8601。
%%%
%%% 所有 binary → atom 的转换都走白名单，未知值返回 `undefined'，
%%% 不会创建新 atom。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_types).

-export_type([
    task_state/0,
    role/0,
    task_id/0,
    context_id/0,
    json/0
]).

-export([
    %% 任务状态
    task_state_to_binary/1,
    binary_to_task_state/1,
    task_states/0,
    is_terminal_state/1,
    is_interrupted_state/1,

    %% 角色
    role_to_binary/1,
    binary_to_role/1,

    %% 时间戳
    timestamp_to_iso8601/1,
    iso8601_to_timestamp/1,
    now_ms/0,

    %% 协议常量
    protocol_version/0,
    a2a_domain/0
]).

-type task_state() :: submitted
                    | working
                    | input_required
                    | auth_required
                    | completed
                    | failed
                    | canceled
                    | rejected.

-type role() :: user | agent.
-type task_id() :: binary().
-type context_id() :: binary().
-type json() :: #{binary() => term()}.

-define(PROTOCOL_VERSION, <<"1.0">>).
-define(A2A_DOMAIN, <<"a2a-protocol.org">>).

%%====================================================================
%% 任务状态
%%====================================================================

%% @doc 任务状态 atom → proto 枚举名
-spec task_state_to_binary(task_state()) -> binary().
task_state_to_binary(submitted) -> <<"TASK_STATE_SUBMITTED">>;
task_state_to_binary(working) -> <<"TASK_STATE_WORKING">>;
task_state_to_binary(input_required) -> <<"TASK_STATE_INPUT_REQUIRED">>;
task_state_to_binary(auth_required) -> <<"TASK_STATE_AUTH_REQUIRED">>;
task_state_to_binary(completed) -> <<"TASK_STATE_COMPLETED">>;
task_state_to_binary(failed) -> <<"TASK_STATE_FAILED">>;
task_state_to_binary(canceled) -> <<"TASK_STATE_CANCELED">>;
task_state_to_binary(rejected) -> <<"TASK_STATE_REJECTED">>.

%% @doc proto 枚举名 → 任务状态 atom
%%
%% `TASK_STATE_UNSPECIFIED' 与未知值都返回 `undefined'。
-spec binary_to_task_state(term()) -> task_state() | undefined.
binary_to_task_state(<<"TASK_STATE_SUBMITTED">>) -> submitted;
binary_to_task_state(<<"TASK_STATE_WORKING">>) -> working;
binary_to_task_state(<<"TASK_STATE_INPUT_REQUIRED">>) -> input_required;
binary_to_task_state(<<"TASK_STATE_AUTH_REQUIRED">>) -> auth_required;
binary_to_task_state(<<"TASK_STATE_COMPLETED">>) -> completed;
binary_to_task_state(<<"TASK_STATE_FAILED">>) -> failed;
binary_to_task_state(<<"TASK_STATE_CANCELED">>) -> canceled;
binary_to_task_state(<<"TASK_STATE_REJECTED">>) -> rejected;
binary_to_task_state(_) -> undefined.

%% @doc 全部任务状态
-spec task_states() -> [task_state()].
task_states() ->
    [submitted, working, input_required, auth_required,
     completed, failed, canceled, rejected].

%% @doc 是否终态（不再接受消息）
-spec is_terminal_state(task_state()) -> boolean().
is_terminal_state(completed) -> true;
is_terminal_state(failed) -> true;
is_terminal_state(canceled) -> true;
is_terminal_state(rejected) -> true;
is_terminal_state(_) -> false.

%% @doc 是否中断态（等待客户端补充输入或授权）
-spec is_interrupted_state(task_state()) -> boolean().
is_interrupted_state(input_required) -> true;
is_interrupted_state(auth_required) -> true;
is_interrupted_state(_) -> false.

%%====================================================================
%% 角色
%%====================================================================

%% @doc 角色 atom → proto 枚举名
-spec role_to_binary(role()) -> binary().
role_to_binary(user) -> <<"ROLE_USER">>;
role_to_binary(agent) -> <<"ROLE_AGENT">>.

%% @doc proto 枚举名 → 角色 atom（未知返回 undefined）
-spec binary_to_role(term()) -> role() | undefined.
binary_to_role(<<"ROLE_USER">>) -> user;
binary_to_role(<<"ROLE_AGENT">>) -> agent;
binary_to_role(_) -> undefined.

%%====================================================================
%% 时间戳
%%====================================================================

%% @doc 毫秒时间戳 → `YYYY-MM-DDTHH:mm:ss.sssZ'
-spec timestamp_to_iso8601(integer()) -> binary().
timestamp_to_iso8601(Ms) when is_integer(Ms) ->
    Secs = Ms div 1000,
    Frac = Ms rem 1000,
    {{Y, Mo, D}, {H, Mi, S}} =
        calendar:system_time_to_universal_time(Secs, second),
    iolist_to_binary(io_lib:format(
        "~4..0B-~2..0B-~2..0BT~2..0B:~2..0B:~2..0B.~3..0BZ",
        [Y, Mo, D, H, Mi, S, Frac])).

%% @doc ISO 8601 / RFC 3339 串 → 毫秒时间戳
%%
%% 规范要求发送方只用 `Z'，这里接收时也容忍带偏移的写法。
-spec iso8601_to_timestamp(term()) -> {ok, integer()} | {error, invalid_timestamp}.
iso8601_to_timestamp(Bin) when is_binary(Bin) ->
    try calendar:rfc3339_to_system_time(binary_to_list(Bin), [{unit, millisecond}]) of
        Ms -> {ok, Ms}
    catch
        _:_ -> {error, invalid_timestamp}
    end;
iso8601_to_timestamp(_) ->
    {error, invalid_timestamp}.

%% @doc 当前毫秒时间
-spec now_ms() -> integer().
now_ms() ->
    erlang:system_time(millisecond).

%%====================================================================
%% 协议常量
%%====================================================================

%% @doc 本实现支持的协议版本（Major.Minor）
-spec protocol_version() -> binary().
protocol_version() -> ?PROTOCOL_VERSION.

%% @doc ErrorInfo 的 domain
-spec a2a_domain() -> binary().
a2a_domain() -> ?A2A_DOMAIN.
