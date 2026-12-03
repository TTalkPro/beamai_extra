%%%-------------------------------------------------------------------
%%% @doc A2A 1.0 错误表与渲染
%%%
%%% 统一的错误值：
%%% ```
%%% {a2a_error, Type :: atom(), Message :: binary(), Metadata :: map()}
%%% '''
%%%
%%% 同一个错误按绑定渲染：
%%% - JSON-RPC：`error = #{code, message, data => [ErrorInfo]}'
%%%   （规范 §9.5：data 是带 `@type' 的对象数组）；
%%% - HTTP+JSON：HTTP 状态码 + `google.rpc.Status' 体
%%%   `#{<<"error">> => #{code, status, message, details}}'（规范 §11.6）。
%%%
%%% 客户端用 `from_jsonrpc/1'、`from_http/2' 把对端错误还原成同一个错误值。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_errors).

-export([
    new/2,
    new/3,
    is_error/1,
    type/1,

    %% 渲染
    jsonrpc_response/2,
    jsonrpc_error_object/1,
    http_status/1,
    grpc_status/1,
    http_body/1,

    %% 还原
    from_jsonrpc/1,
    from_http/2,

    %% 查表
    jsonrpc_code/1,
    reason/1
]).

-type type() :: task_not_found
              | task_not_cancelable
              | push_notification_not_supported
              | unsupported_operation
              | content_type_not_supported
              | invalid_agent_response
              | extended_agent_card_not_configured
              | extension_support_required
              | version_not_supported
              | parse_error
              | invalid_request
              | method_not_found
              | invalid_params
              | internal_error
              | unauthenticated
              | permission_denied
              | rate_limited
              | {remote, integer()}.

-type error() :: {a2a_error, type(), binary(), map()}.

-export_type([type/0, error/0]).

-define(ERROR_INFO_TYPE, <<"type.googleapis.com/google.rpc.ErrorInfo">>).
-define(BAD_REQUEST_TYPE, <<"type.googleapis.com/google.rpc.BadRequest">>).

%%====================================================================
%% 构造
%%====================================================================

%% @doc 构造错误（无附加元数据）
-spec new(type(), iodata()) -> error().
new(Type, Message) ->
    new(Type, Message, #{}).

%% @doc 构造错误
%%
%% Metadata 进 ErrorInfo.metadata（map<string, string>），值会被转成字符串。
-spec new(type(), iodata(), map()) -> error().
new(Type, Message, Metadata) ->
    {a2a_error, Type, iolist_to_binary(Message), Metadata}.

%% @doc 是否本模块的错误值
-spec is_error(term()) -> boolean().
is_error({a2a_error, _, _, _}) -> true;
is_error(_) -> false.

%% @doc 错误类型
-spec type(error()) -> type().
type({a2a_error, Type, _, _}) -> Type.

%%====================================================================
%% 查表
%%====================================================================

%% @doc JSON-RPC 错误码
-spec jsonrpc_code(type()) -> integer().
jsonrpc_code(task_not_found) -> -32001;
jsonrpc_code(task_not_cancelable) -> -32002;
jsonrpc_code(push_notification_not_supported) -> -32003;
jsonrpc_code(unsupported_operation) -> -32004;
jsonrpc_code(content_type_not_supported) -> -32005;
jsonrpc_code(invalid_agent_response) -> -32006;
jsonrpc_code(extended_agent_card_not_configured) -> -32007;
jsonrpc_code(extension_support_required) -> -32008;
jsonrpc_code(version_not_supported) -> -32009;
jsonrpc_code(parse_error) -> -32700;
jsonrpc_code(invalid_request) -> -32600;
jsonrpc_code(method_not_found) -> -32601;
jsonrpc_code(invalid_params) -> -32602;
jsonrpc_code(internal_error) -> -32603;
%% 认证 / 限流不是 A2A 定义的错误，沿用本库既有码位
jsonrpc_code(unauthenticated) -> -32010;
jsonrpc_code(permission_denied) -> -32013;
jsonrpc_code(rate_limited) -> -32020;
jsonrpc_code({remote, Code}) -> Code.

%% @doc HTTP 状态码（HTTP+JSON 绑定；JSON-RPC 下认证与限流也用它）
-spec http_status(error() | type()) -> pos_integer().
http_status({a2a_error, Type, _, _}) -> http_status(Type);
http_status(task_not_found) -> 404;
http_status(invalid_agent_response) -> 500;
http_status(internal_error) -> 500;
http_status(unauthenticated) -> 401;
http_status(permission_denied) -> 403;
http_status(rate_limited) -> 429;
http_status(method_not_found) -> 404;
http_status({remote, _}) -> 500;
http_status(_) -> 400.

%% @doc gRPC 状态名（google.rpc.Status.status 字段）
-spec grpc_status(type()) -> binary().
grpc_status(task_not_found) -> <<"NOT_FOUND">>;
grpc_status(content_type_not_supported) -> <<"INVALID_ARGUMENT">>;
grpc_status(invalid_agent_response) -> <<"INTERNAL">>;
grpc_status(parse_error) -> <<"INVALID_ARGUMENT">>;
grpc_status(invalid_request) -> <<"INVALID_ARGUMENT">>;
grpc_status(invalid_params) -> <<"INVALID_ARGUMENT">>;
grpc_status(method_not_found) -> <<"UNIMPLEMENTED">>;
grpc_status(internal_error) -> <<"INTERNAL">>;
grpc_status(unauthenticated) -> <<"UNAUTHENTICATED">>;
grpc_status(permission_denied) -> <<"PERMISSION_DENIED">>;
grpc_status(rate_limited) -> <<"RESOURCE_EXHAUSTED">>;
grpc_status({remote, _}) -> <<"UNKNOWN">>;
grpc_status(_) -> <<"FAILED_PRECONDITION">>.

%% @doc ErrorInfo.reason（A2A 错误去掉 Error 后缀的 UPPER_SNAKE_CASE）
-spec reason(type()) -> binary() | undefined.
reason(task_not_found) -> <<"TASK_NOT_FOUND">>;
reason(task_not_cancelable) -> <<"TASK_NOT_CANCELABLE">>;
reason(push_notification_not_supported) -> <<"PUSH_NOTIFICATION_NOT_SUPPORTED">>;
reason(unsupported_operation) -> <<"UNSUPPORTED_OPERATION">>;
reason(content_type_not_supported) -> <<"CONTENT_TYPE_NOT_SUPPORTED">>;
reason(invalid_agent_response) -> <<"INVALID_AGENT_RESPONSE">>;
reason(extended_agent_card_not_configured) -> <<"EXTENDED_AGENT_CARD_NOT_CONFIGURED">>;
reason(extension_support_required) -> <<"EXTENSION_SUPPORT_REQUIRED">>;
reason(version_not_supported) -> <<"VERSION_NOT_SUPPORTED">>;
reason(unauthenticated) -> <<"UNAUTHENTICATED">>;
reason(permission_denied) -> <<"PERMISSION_DENIED">>;
reason(rate_limited) -> <<"RATE_LIMITED">>;
reason(_) -> undefined.

%%====================================================================
%% 渲染
%%====================================================================

%% @doc 完整的 JSON-RPC 错误响应
-spec jsonrpc_response(term(), error()) -> map().
jsonrpc_response(Id, Err) ->
    #{
        <<"jsonrpc">> => <<"2.0">>,
        <<"id">> => Id,
        <<"error">> => jsonrpc_error_object(Err)
    }.

%% @doc JSON-RPC error 对象
-spec jsonrpc_error_object(error()) -> map().
jsonrpc_error_object({a2a_error, Type, Message, _} = Err) ->
    Base = #{<<"code">> => jsonrpc_code(Type), <<"message">> => Message},
    case details(Err) of
        [] -> Base;
        Details -> Base#{<<"data">> => Details}
    end.

%% @doc HTTP+JSON 错误体（google.rpc.Status）
-spec http_body(error()) -> map().
http_body({a2a_error, Type, Message, _} = Err) ->
    #{<<"error">> => #{
        <<"code">> => http_status(Type),
        <<"status">> => grpc_status(Type),
        <<"message">> => Message,
        <<"details">> => details(Err)
    }}.

%% @private 错误详情
details({a2a_error, Type, Message, Metadata}) ->
    case reason(Type) of
        undefined when Type =:= invalid_params ->
            [#{
                <<"@type">> => ?BAD_REQUEST_TYPE,
                <<"fieldViolations">> => [#{<<"description">> => Message}]
            }];
        undefined ->
            [];
        Reason ->
            Info = #{
                <<"@type">> => ?ERROR_INFO_TYPE,
                <<"reason">> => Reason,
                <<"domain">> => beamai_a2a_types:a2a_domain()
            },
            case stringify_metadata(Metadata) of
                M when map_size(M) =:= 0 -> [Info];
                M -> [Info#{<<"metadata">> => M}]
            end
    end.

stringify_metadata(Metadata) ->
    maps:fold(fun(K, V, Acc) -> Acc#{to_bin(K) => to_bin(V)} end, #{}, Metadata).

to_bin(V) when is_binary(V) -> V;
to_bin(V) when is_atom(V) -> atom_to_binary(V, utf8);
to_bin(V) when is_integer(V) -> integer_to_binary(V);
to_bin(V) when is_list(V) ->
    case lists:all(fun is_binary/1, V) of
        true -> iolist_to_binary(lists:join(<<",">>, V));
        false -> beamai_a2a_utils:format_error(V)
    end;
to_bin(V) -> beamai_a2a_utils:format_error(V).

%%====================================================================
%% 还原（客户端）
%%====================================================================

%% @doc JSON-RPC error 对象 → 错误值
-spec from_jsonrpc(term()) -> error().
from_jsonrpc(#{<<"code">> := Code} = E) when is_integer(Code) ->
    Message = case maps:get(<<"message">>, E, <<>>) of
        M when is_binary(M) -> M;
        _ -> <<>>
    end,
    {a2a_error, code_to_type(Code), Message, info_metadata(maps:get(<<"data">>, E, []))};
from_jsonrpc(Other) ->
    new(invalid_agent_response, <<"malformed JSON-RPC error">>, #{raw => Other}).

%% @doc HTTP 状态码 + 响应体 → 错误值
-spec from_http(integer(), term()) -> error().
from_http(Status, #{<<"error">> := #{} = E}) ->
    Details = maps:get(<<"details">>, E, []),
    Message = case maps:get(<<"message">>, E, <<>>) of
        M when is_binary(M) -> M;
        _ -> <<>>
    end,
    Type = case reason_of(Details) of
        undefined -> status_to_type(Status);
        R -> reason_to_type(R, Status)
    end,
    {a2a_error, Type, Message, info_metadata(Details)};
from_http(Status, Body) when is_binary(Body) ->
    try json:decode(Body) of
        Decoded when is_map(Decoded) -> from_http(Status, Decoded);
        _ -> {a2a_error, status_to_type(Status), Body, #{}}
    catch
        _:_ -> {a2a_error, status_to_type(Status), Body, #{}}
    end;
from_http(Status, _) ->
    {a2a_error, status_to_type(Status), <<"HTTP ", (integer_to_binary(Status))/binary>>, #{}}.

code_to_type(-32001) -> task_not_found;
code_to_type(-32002) -> task_not_cancelable;
code_to_type(-32003) -> push_notification_not_supported;
code_to_type(-32004) -> unsupported_operation;
code_to_type(-32005) -> content_type_not_supported;
code_to_type(-32006) -> invalid_agent_response;
code_to_type(-32007) -> extended_agent_card_not_configured;
code_to_type(-32008) -> extension_support_required;
code_to_type(-32009) -> version_not_supported;
code_to_type(-32700) -> parse_error;
code_to_type(-32600) -> invalid_request;
code_to_type(-32601) -> method_not_found;
code_to_type(-32602) -> invalid_params;
code_to_type(-32603) -> internal_error;
code_to_type(-32010) -> unauthenticated;
code_to_type(-32011) -> unauthenticated;
code_to_type(-32012) -> unauthenticated;
code_to_type(-32013) -> permission_denied;
code_to_type(-32020) -> rate_limited;
code_to_type(Code) -> {remote, Code}.

reason_to_type(<<"TASK_NOT_FOUND">>, _) -> task_not_found;
reason_to_type(<<"TASK_NOT_CANCELABLE">>, _) -> task_not_cancelable;
reason_to_type(<<"PUSH_NOTIFICATION_NOT_SUPPORTED">>, _) -> push_notification_not_supported;
reason_to_type(<<"UNSUPPORTED_OPERATION">>, _) -> unsupported_operation;
reason_to_type(<<"CONTENT_TYPE_NOT_SUPPORTED">>, _) -> content_type_not_supported;
reason_to_type(<<"INVALID_AGENT_RESPONSE">>, _) -> invalid_agent_response;
reason_to_type(<<"EXTENDED_AGENT_CARD_NOT_CONFIGURED">>, _) -> extended_agent_card_not_configured;
reason_to_type(<<"EXTENSION_SUPPORT_REQUIRED">>, _) -> extension_support_required;
reason_to_type(<<"VERSION_NOT_SUPPORTED">>, _) -> version_not_supported;
reason_to_type(<<"UNAUTHENTICATED">>, _) -> unauthenticated;
reason_to_type(<<"PERMISSION_DENIED">>, _) -> permission_denied;
reason_to_type(<<"RATE_LIMITED">>, _) -> rate_limited;
reason_to_type(_, Status) -> status_to_type(Status).

status_to_type(400) -> invalid_params;
status_to_type(401) -> unauthenticated;
status_to_type(403) -> permission_denied;
status_to_type(404) -> task_not_found;
status_to_type(429) -> rate_limited;
status_to_type(500) -> internal_error;
status_to_type(Status) -> {remote, Status}.

reason_of(Details) when is_list(Details) ->
    case [R || #{<<"@type">> := ?ERROR_INFO_TYPE, <<"reason">> := R} <- Details] of
        [R | _] -> R;
        [] -> undefined
    end;
reason_of(_) ->
    undefined.

info_metadata(Details) when is_list(Details) ->
    case [M || #{<<"@type">> := ?ERROR_INFO_TYPE, <<"metadata">> := M} <- Details, is_map(M)] of
        [M | _] -> M;
        [] -> #{}
    end;
info_metadata(_) ->
    #{}.
