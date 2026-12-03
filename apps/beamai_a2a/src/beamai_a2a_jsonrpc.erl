%%%-------------------------------------------------------------------
%%% @doc A2A JSON-RPC 2.0 编解码
%%%
%%% 通用编解码委托给 beamai_core 的 `beamai_jsonrpc'；A2A 专有部分：
%%% - 1.0 方法名（PascalCase）与操作 atom 的互转；
%%% - 成功 / 错误响应 map 的构造（错误走 {@link beamai_a2a_errors}）；
%%% - SSE 帧：每帧一个 JSON-RPC 响应，`result' 是 StreamResponse。
%%%
%%% 所有构造函数返回 map，在 HTTP 边界统一编码。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_jsonrpc).

-export([
    %% 编解码
    encode_request/3,
    decode/1,

    %% 方法名
    method_to_operation/1,
    operation_to_method/1,
    operations/0,

    %% 响应
    success_response/2,
    error_response/2,

    %% SSE
    sse_frame/1
]).

-type operation() :: beamai_a2a_handler:operation().

%%====================================================================
%% 编解码
%%====================================================================

%% @doc 编码 JSON-RPC 请求（binary）
-spec encode_request(term(), binary(), map()) -> binary().
encode_request(Id, Method, Params) ->
    beamai_jsonrpc:encode_request(Id, Method, Params).

%% @doc 解码 JSON-RPC 消息
-spec decode(binary()) -> {ok, map() | {batch, [map()]}} | {error, term()}.
decode(JsonBin) ->
    beamai_jsonrpc:decode(JsonBin).

%%====================================================================
%% 方法名
%%====================================================================

%% @doc JSON-RPC 方法名 → 操作
-spec method_to_operation(binary()) -> {ok, operation()} | error.
method_to_operation(<<"SendMessage">>) -> {ok, send_message};
method_to_operation(<<"SendStreamingMessage">>) -> {ok, send_streaming_message};
method_to_operation(<<"GetTask">>) -> {ok, get_task};
method_to_operation(<<"ListTasks">>) -> {ok, list_tasks};
method_to_operation(<<"CancelTask">>) -> {ok, cancel_task};
method_to_operation(<<"SubscribeToTask">>) -> {ok, subscribe_to_task};
method_to_operation(<<"CreateTaskPushNotificationConfig">>) -> {ok, create_push_config};
method_to_operation(<<"GetTaskPushNotificationConfig">>) -> {ok, get_push_config};
method_to_operation(<<"ListTaskPushNotificationConfigs">>) -> {ok, list_push_configs};
method_to_operation(<<"DeleteTaskPushNotificationConfig">>) -> {ok, delete_push_config};
method_to_operation(<<"GetExtendedAgentCard">>) -> {ok, get_extended_agent_card};
method_to_operation(_) -> error.

%% @doc 操作 → JSON-RPC 方法名
-spec operation_to_method(operation()) -> binary().
operation_to_method(send_message) -> <<"SendMessage">>;
operation_to_method(send_streaming_message) -> <<"SendStreamingMessage">>;
operation_to_method(get_task) -> <<"GetTask">>;
operation_to_method(list_tasks) -> <<"ListTasks">>;
operation_to_method(cancel_task) -> <<"CancelTask">>;
operation_to_method(subscribe_to_task) -> <<"SubscribeToTask">>;
operation_to_method(create_push_config) -> <<"CreateTaskPushNotificationConfig">>;
operation_to_method(get_push_config) -> <<"GetTaskPushNotificationConfig">>;
operation_to_method(list_push_configs) -> <<"ListTaskPushNotificationConfigs">>;
operation_to_method(delete_push_config) -> <<"DeleteTaskPushNotificationConfig">>;
operation_to_method(get_extended_agent_card) -> <<"GetExtendedAgentCard">>.

%% @doc 全部操作
-spec operations() -> [operation()].
operations() ->
    [send_message, send_streaming_message, get_task, list_tasks, cancel_task,
     subscribe_to_task, create_push_config, get_push_config, list_push_configs,
     delete_push_config, get_extended_agent_card].

%%====================================================================
%% 响应
%%====================================================================

%% @doc 成功响应
-spec success_response(term(), term()) -> map().
success_response(Id, Result) ->
    #{<<"jsonrpc">> => <<"2.0">>, <<"id">> => Id, <<"result">> => Result}.

%% @doc 错误响应
-spec error_response(term(), beamai_a2a_errors:error()) -> map().
error_response(Id, Err) ->
    beamai_a2a_errors:jsonrpc_response(Id, Err).

%%====================================================================
%% SSE
%%====================================================================

%% @doc 把一个响应 map 编成 SSE 帧（只用 data 行）
-spec sse_frame(map()) -> binary().
sse_frame(Response) ->
    Json = beamai_utils:encode_json(Response),
    <<"data: ", Json/binary, "\n\n">>.
