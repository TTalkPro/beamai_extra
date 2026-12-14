%%%-------------------------------------------------------------------
%%% @doc MCP Cowboy Handler 适配器
%%%
%%% 将 beamai_mcp_handler 适配到 Cowboy HTTP 服务器。
%%% 这是一个可选模块，用户可以选择使用或自行实现适配器。
%%%
%%% == 支持的端点 ==
%%%
%%% - POST /mcp : Streamable HTTP 端点
%%% - GET /mcp/sse : SSE 流端点（可选）
%%% - POST /mcp/sse/message : SSE 模式消息端点（可选）
%%%
%%% == 使用示例 ==
%%%
%%% ```erlang
%%% %% 在 Cowboy 路由配置中
%%% McpConfig = #{
%%%     tools => [
%%%         beamai_mcp_types:make_tool(
%%%             <<"echo">>,
%%%             <<"Echo the input">>,
%%%             #{type => object, properties => #{text => #{type => string}}},
%%%             fun(#{<<"text">> := Text}) -> {ok, Text} end
%%%         )
%%%     ],
%%%     server_info => #{<<"name">> => <<"my-mcp-server">>, <<"version">> => <<"1.0">>}
%%% },
%%%
%%% Dispatch = cowboy_router:compile([
%%%     {'_', [
%%%         %% Streamable HTTP 端点
%%%         {"/mcp", beamai_mcp_cowboy_handler, McpConfig},
%%%         %% SSE 端点（可选）
%%%         {"/mcp/sse", beamai_mcp_cowboy_handler, McpConfig#{mode => sse_init}},
%%%         {"/mcp/sse/message", beamai_mcp_cowboy_handler, McpConfig#{mode => sse_message}}
%%%     ]}
%%% ]),
%%%
%%% {ok, _} = cowboy:start_clear(mcp_listener, [{port, 8080}],
%%%                               #{env => #{dispatch => Dispatch}}).
%%% ```
%%%
%%% == 推送与访问控制（可选配置）==
%%%
%%% - `subscription_registry => Pid'（beamai_mcp_subscriptions 起的广播 hub）：
%%%   modern 的 `subscriptions/listen' SSE 长流；legacy 模式下 GET（`Accept:
%%%   text/event-stream'）开推送流、SSE 传输的会话流也登记为 legacy 监听者，
%%%   `publish_*' 的通知两个时代都收得到。没配 hub 时 GET 仍是 405。
%%% - `heartbeat_ms'（缺省 15000，`infinity' 关闭）：推送流上的 SSE 注释心跳，
%%%   防代理掐空闲连接、让断开的对端尽早被发现。
%%% - `origin_allowed'（缺省不检查，见 beamai_mcp_origin）：`loopback' /
%%%   `[Origin]' / `fun/1' / `any'。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_mcp_cowboy_handler).

-include("beamai_mcp.hrl").

%%====================================================================
%% Cowboy Handler 回调
%%====================================================================

-export([init/2]).

%% 用于 SSE 流模式
-export([info/3]).

%% cowboy_loop 清理回调
-export([terminate/3]).

%%====================================================================
%% 类型定义
%%====================================================================

-record(sse_state, {
    server_pid :: pid() | undefined,
    session_id :: binary() | undefined,
    config :: map(),
    %% 配了广播 hub 时，会话流同时是 legacy 推送监听者
    registry = undefined :: pid() | undefined,
    heartbeat_ms = infinity :: pos_integer() | infinity
}).

-define(DEFAULT_HEARTBEAT_MS, 15000).
-define(HEARTBEAT_FRAME, <<": heartbeat\n\n">>).

%%====================================================================
%% Cowboy Handler 实现
%%====================================================================

%% @doc 初始化请求处理
%%
%% 根据请求方法和配置的 mode 分发到不同的处理逻辑。
init(Req0, Config) ->
    Origin = cowboy_req:header(<<"origin">>, Req0),
    Policy = maps:get(origin_allowed, Config, undefined),
    case beamai_mcp_origin:check(Policy, Origin) of
        true ->
            Req = apply_cors(Policy, Origin, Req0),
            Method = cowboy_req:method(Req),
            Mode = maps:get(mode, Config, streamable_http),
            handle_by_mode(Method, Mode, Req, Config);
        false ->
            Req2 = cowboy_req:reply(403, #{
                <<"content-type">> => <<"application/json">>
            }, beamai_utils:encode_json(#{
                <<"error">> => <<"Origin not allowed">>
            }), Req0),
            {ok, Req2, undefined}
    end.

%% @private CORS 头经 resp_header 挂到 Req 上，reply / stream_reply 都会带上。
apply_cors(Policy, Origin, Req) ->
    case beamai_mcp_origin:allow_origin_header(Policy, Origin) of
        undefined ->
            Req;
        <<"*">> ->
            cowboy_req:set_resp_header(
                <<"access-control-allow-origin">>, <<"*">>, Req);
        Value ->
            Req1 = cowboy_req:set_resp_header(
                <<"access-control-allow-origin">>, Value, Req),
            cowboy_req:set_resp_header(<<"vary">>, <<"origin">>, Req1)
    end.

%% @private 根据模式处理请求
handle_by_mode(<<"POST">>, streamable_http, Req, Config) ->
    case beamai_mcp_protocol:is_modern_mode(Config) of
        true -> handle_modern_http(Req, Config);
        false -> handle_streamable_http(Req, Config)
    end;
handle_by_mode(<<"DELETE">>, streamable_http, Req, Config) ->
    case beamai_mcp_protocol:is_modern_mode(Config) of
        true -> method_not_allowed(<<"DELETE">>, <<"POST, OPTIONS">>, Req);
        false -> handle_session_delete(Req, Config)
    end;
handle_by_mode(<<"POST">>, sse_message, Req, Config) ->
    handle_sse_message(Req, Config);
handle_by_mode(<<"GET">>, sse_init, Req, Config) ->
    handle_sse_init(Req, Config);
handle_by_mode(<<"GET">>, streamable_http, Req, Config) ->
    case beamai_mcp_protocol:is_modern_mode(Config) of
        true -> method_not_allowed(<<"GET">>, <<"POST, OPTIONS">>, Req);
        false ->
            case maps:get(subscription_registry, Config, undefined) of
                Registry when is_pid(Registry) ->
                    handle_legacy_push(Registry, Req, Config);
                _ ->
                    handle_by_mode(<<"GET">>, unsupported_mode, Req, Config)
            end
    end;
handle_by_mode(<<"OPTIONS">>, _, Req, Config) ->
    handle_options(Req, Config);
handle_by_mode(Method, Mode, Req, _Config) ->
    Req2 = cowboy_req:reply(405, #{
        <<"content-type">> => <<"application/json">>,
        <<"allow">> => allowed_methods(Mode)
    }, beamai_utils:encode_json(#{
        <<"error">> => <<"Method not allowed">>,
        <<"method">> => Method
    }), Req),
    {ok, Req2, undefined}.

%%====================================================================
%% Streamable HTTP 处理
%%====================================================================

%% @private 处理 Streamable HTTP POST 请求
%%
%% MCP 是有状态会话协议，server 进程必须**跨请求存活**。历史实现每个请求
%% `beamai_mcp_handler:init(Config)'（新建 server）→ 处理 → `close'（停掉），
%% session id 读了也回显了但从没用它查过 session——于是 initialize 之后的
%% 一切方法都打到全新 server 上，一律 -32600 "Server not initialized"。
%%
%% 现在的流程（对照 MCP Streamable HTTP 规范）：
%%   - 无 mcp-session-id 头 + initialize 请求 → 经 server_sup 起会话级 server，
%%     分发后从响应态取回 server 发的 session id，登记进 registry，
%%     响应头带 mcp-session-id；
%%   - 带 mcp-session-id 头 → registry 找回同一个 server 分发；
%%     查无此会话 → 404（规范语义：客户端须重新 initialize）；
%%   - 无头且不是 initialize → 400；
%%   - DELETE + mcp-session-id → 终止会话（见 handle_session_delete/2）。
handle_streamable_http(Req, Config) ->
    {ok, Body, Req2} = cowboy_req:read_body(Req),
    case cowboy_req:header(<<"mcp-session-id">>, Req2) of
        undefined ->
            case is_initialize_request(Body) of
                true -> start_session(Body, Req2, Config);
                false -> reply_json(400, beamai_mcp_jsonrpc:invalid_request(null), Req2)
            end;
        SessionId ->
            case beamai_mcp_session_registry:lookup(SessionId) of
                {ok, ServerPid} ->
                    dispatch_to_session(ServerPid, Body, Req2, Config);
                {error, not_found} ->
                    %% 规范：未知/过期会话回 404，客户端据此重新 initialize
                    Req3 = cowboy_req:reply(404, #{}, <<>>, Req2),
                    {ok, Req3, undefined}
            end
    end.

%% @private Modern 2026 requests are stateless and never consult session
%% registries. A server is built from the immutable route config for this POST;
%% dynamic primitives must live in a host-owned registry shared by factories.
handle_modern_http(Req, Config) ->
    {ok, Body, Req2} = cowboy_req:read_body(Req),
    Headers = maps:to_list(cowboy_req:headers(Req2)),
    case body_target(Body) of
        {ok, Method, Id, Name, Arguments} ->
            case beamai_mcp_protocol:validate_modern_headers(
                Headers, Method, Name) of
                ok ->
                    case validate_tool_param_headers(
                           Config, Method, Name, Arguments, Headers) of
                        ok ->
                            case Method of
                                ?MCP_METHOD_SUBSCRIPTIONS_LISTEN ->
                                    handle_modern_subscription(
                                        Id, Body, Req2, Config);
                                _ ->
                                    dispatch_modern(Body, Req2, Config)
                            end;
                        {error, SchemaReason} when is_atom(SchemaReason) ->
                            Error = beamai_mcp_protocol:modern_error(
                                Id, ?MCP_ERROR_INVALID_PARAMS,
                                <<"Invalid x-mcp-header tool schema">>, null),
                            reply_json(400, encode_error(Error), Req2);
                        {error, {Kind, Header}} ->
                            Error = beamai_mcp_protocol:modern_error(
                                Id, ?MCP_ERROR_HEADER_MISMATCH,
                                <<"Header/body mismatch">>,
                                #{<<"mismatch">> => #{
                                    <<"header">> => Header,
                                    <<"kind">> => atom_to_binary(Kind, utf8)}}),
                            reply_json(400, encode_error(Error), Req2)
                    end;
                {error, missing_protocol_version} ->
                    modern_header_error(Id, <<"Missing MCP-Protocol-Version">>, Req2);
                {error, missing_method_header} ->
                    modern_header_error(Id, <<"Missing Mcp-Method">>, Req2);
                {error, missing_name_header} ->
                    modern_header_error(Id, <<"Missing Mcp-Name">>, Req2);
                {error, header_mismatch, Value} ->
                    modern_header_error(
                        Id, <<"Header/body mismatch">>,
                        #{<<"headerValue">> => Value}, Req2);
                {error, unsupported_protocol_version, Version} ->
                    Error = beamai_mcp_protocol:modern_error(
                        Id, unsupported_protocol_version,
                        <<"Unsupported protocol version">>,
                        #{<<"received">> => Version,
                          <<"supported">> => ?MCP_MODERN_SUPPORTED_VERSIONS}),
                    reply_json(400, encode_error(Error), Req2)
            end;
        {error, Id} ->
            reply_json(400, beamai_mcp_jsonrpc:parse_error(Id), Req2)
    end.

%% @private SEP-2243 headers can only be validated with the named tool schema.
validate_tool_param_headers(_Config, _Method, undefined, _Arguments,
                            _Headers) ->
    ok;
validate_tool_param_headers(Config, <<"tools/call">>, Name, Arguments,
                            Headers) ->
    case find_tool(Config, Name) of
        {ok, Schema} ->
            beamai_mcp_param_headers:validate(Schema, Arguments, Headers);
        error ->
            %% Unknown tools remain the server's tool-specific error surface.
            ok
    end;
validate_tool_param_headers(_Config, _Method, _Name, _Arguments, _Headers) ->
    ok.

find_tool(Config, Name) ->
    Tools = maps:get(tools, Config, []),
    find_tool_schema(Tools, Name).

find_tool_schema([#mcp_tool{name = Name, input_schema = Schema} | _], Name) ->
    {ok, Schema};
find_tool_schema([#mcp_tool{} | Rest], Name) ->
    find_tool_schema(Rest, Name);
find_tool_schema([#{<<"name">> := Name, <<"inputSchema">> := Schema} | _],
                 Name) ->
    {ok, Schema};
find_tool_schema([_ | Rest], Name) ->
    find_tool_schema(Rest, Name);
find_tool_schema([], _Name) ->
    error.

%% @private subscriptions/listen is the stateless-era exception: the POST
%% response remains open as SSE, while the registry monitors this Cowboy loop.
handle_modern_subscription(Id, Body, Req, Config) ->
    case subscription_request(Body) of
        {ok, Filters} ->
            case maps:get(subscription_registry, Config, undefined) of
                Registry when is_pid(Registry) ->
                    SubscriptionId = beamai_mcp_types:new_session_id(),
                    ServerInfo = maps:get(server_info, Config, #{}),
                    Result = beamai_mcp_protocol:complete_result(
                        #{<<"subscriptionId">> => SubscriptionId},
                        ServerInfo, Id),
                    Initial = beamai_mcp_jsonrpc:encode_response(Id, Result),
                    Req2 = cowboy_req:stream_reply(200, sse_headers(), Req),
                    cowboy_req:stream_body(
                        beamai_mcp_handler:format_sse_response(
                            <<"response">>, Initial), nofin, Req2),
                    ok = beamai_mcp_subscriptions:subscribe(
                        Registry, SubscriptionId, self(), Filters),
                    open_push_loop(Registry, SubscriptionId, Req2, Config);
                _ ->
                    Error = beamai_mcp_protocol:modern_error(
                        Id, ?MCP_ERROR_INTERNAL,
                        <<"Subscription registry is not configured">>, null),
                    reply_json(500, encode_error(Error), Req)
            end;
        {error, missing_client_capability} ->
            Error = beamai_mcp_protocol:modern_error(
                Id, missing_client_capability,
                <<"Client did not declare requested subscription capability">>,
                null),
            reply_json(400, encode_error(Error), Req);
        {error, invalid_filter} ->
            Error = beamai_mcp_jsonrpc:invalid_params(
                Id, <<"Invalid subscriptions/listen filter">>),
            reply_json(400, encode_error(Error), Req);
        {error, invalid_envelope} ->
            Error = beamai_mcp_jsonrpc:invalid_params(
                Id, <<"Invalid modern protocol envelope">>),
            reply_json(400, encode_error(Error), Req)
    end.

%% @private legacy（2025-11-25 及更早）的 GET 推送流。
%%
%% 规范：客户端 MAY 用 GET 开一条 SSE 收服务端主动消息，服务端要么给 SSE、
%% 要么 405。会话可选：带了 mcp-session-id 就必须是活会话（否则 404，客户端
%% 重新 initialize）；不带也照样开流（hub 不按会话分）。不接受 SSE ⇒ 406。
%% 不做 Last-Event-ID 续传（事件不缓存）。
handle_legacy_push(Registry, Req, Config) ->
    case accepts_event_stream(Req) of
        false ->
            Req2 = cowboy_req:reply(406, #{
                <<"content-type">> => <<"application/json">>
            }, beamai_utils:encode_json(#{
                <<"error">> => <<"GET requires Accept: text/event-stream">>
            }), Req),
            {ok, Req2, undefined};
        true ->
            SessionId = cowboy_req:header(<<"mcp-session-id">>, Req),
            case session_ok(SessionId) of
                true ->
                    Headers = add_session_header(sse_headers(), SessionId),
                    Req2 = cowboy_req:stream_reply(200, Headers, Req),
                    ListenerId = beamai_mcp_types:new_session_id(),
                    ok = beamai_mcp_subscriptions:subscribe_legacy(
                        Registry, ListenerId, self()),
                    open_push_loop(Registry, ListenerId, Req2, Config);
                false ->
                    Req2 = cowboy_req:reply(404, #{}, <<>>, Req),
                    {ok, Req2, undefined}
            end
    end.

session_ok(undefined) ->
    true;
session_ok(SessionId) ->
    case beamai_mcp_session_registry:lookup(SessionId) of
        {ok, _ServerPid} -> true;
        {error, not_found} -> false
    end.

accepts_event_stream(Req) ->
    case cowboy_req:header(<<"accept">>, Req) of
        undefined -> false;
        Accept -> binary:match(Accept, <<"text/event-stream">>) =/= nomatch
    end.

%% @private 推送流的公共收尾：盯住 hub（hub 死了就收流）、起心跳。
open_push_loop(Registry, ListenerId, Req, Config) ->
    _ = erlang:monitor(process, Registry),
    Heartbeat = heartbeat_ms(Config),
    schedule_heartbeat(Heartbeat),
    State = #modern_subscription_state{
        registry = Registry,
        subscription_id = ListenerId,
        heartbeat_ms = Heartbeat
    },
    {cowboy_loop, Req, State}.

heartbeat_ms(Config) ->
    case maps:get(heartbeat_ms, Config, ?DEFAULT_HEARTBEAT_MS) of
        Ms when is_integer(Ms), Ms > 0 -> Ms;
        _ -> infinity
    end.

schedule_heartbeat(infinity) -> ok;
schedule_heartbeat(Ms) ->
    _ = erlang:send_after(Ms, self(), beamai_mcp_heartbeat),
    ok.

sse_headers() ->
    #{
        <<"content-type">> => <<"text/event-stream">>,
        <<"cache-control">> => <<"no-cache">>,
        <<"connection">> => <<"keep-alive">>
    }.

%% @private Validate the modern envelope and requested listen filters.
subscription_request(Body) ->
    case beamai_mcp_jsonrpc:decode(Body) of
        {ok, Request} ->
            case beamai_mcp_protocol:request_context(Request) of
                {ok, Context} when is_map(Context) ->
                    Params = maps:get(<<"params">>, Request, #{}),
                    ClientCaps = maps:get(client_capabilities, Context, #{}),
                    validate_subscription_filter(Params, ClientCaps);
                _ ->
                    {error, invalid_envelope}
            end;
        {error, _} ->
            {error, invalid_filter}
    end.

validate_subscription_filter(Params, ClientCaps) ->
    Filter = maps:get(<<"filter">>, Params, Params),
    Allowed = [<<"toolsListChanged">>, <<"promptsListChanged">>,
               <<"resourcesListChanged">>, <<"resourceSubscriptions">>],
    Keys = maps:keys(Filter) -- Allowed,
    case Keys =:= [] andalso has_requested_filter(Filter) of
        true -> validate_filter_values(Filter, ClientCaps, Allowed);
        false -> {error, invalid_filter}
    end.

has_requested_filter(Filter) ->
    lists:any(fun(Key) -> maps:get(Key, Filter, false) =:= true end,
              [<<"toolsListChanged">>, <<"promptsListChanged">>,
               <<"resourcesListChanged">>, <<"resourceSubscriptions">>]).

validate_filter_values(Filter, ClientCaps, [Key | Rest]) ->
    case maps:get(Key, Filter, false) of
        false ->
            validate_filter_values(Filter, ClientCaps, Rest);
        true when is_map_key(Key, ClientCaps) ->
            validate_filter_values(Filter, ClientCaps, Rest);
        Uris when Key =:= <<"resourceSubscriptions">>, is_list(Uris) ->
            case is_map_key(Key, ClientCaps)
                andalso lists:all(fun is_binary/1, Uris) of
                true -> validate_filter_values(Filter, ClientCaps, Rest);
                false -> {error, missing_client_capability}
            end;
        _ ->
            {error, missing_client_capability}
    end;
validate_filter_values(_Filter, _ClientCaps, []) ->
    {ok, maps:without([<<"_meta">>], _Filter)}.

%% @private Build a fresh server per modern request; no session is returned.
dispatch_modern(Body, Req, Config) ->
    {ok, ServerPid} = beamai_mcp_server_sup:start_server(Config),
    HandlerState = beamai_mcp_handler:init_with_server(ServerPid, Config),
    Headers = maps:to_list(cowboy_req:headers(Req)),
    {Type, Response, _NewState} =
        beamai_mcp_handler:handle_post(Body, Headers, HandlerState),
    try
        reply_dispatched(Type, Response, undefined, Req)
    after
        catch beamai_mcp_server_sup:stop_server(ServerPid)
    end.

%% @private Extract only body fields needed for HTTP standard-header checks.
body_target(Body) ->
    try json:decode(Body) of
        #{<<"method">> := Method} = Request when is_binary(Method) ->
            Id = maps:get(<<"id">>, Request, null),
            Params = maps:get(<<"params">>, Request, #{}),
            Arguments = maps:get(<<"arguments">>, Params, #{}),
            Name = case Method of
                <<"tools/call">> -> named_value(Params, <<"name">>);
                <<"prompts/get">> -> named_value(Params, <<"name">>);
                <<"resources/read">> -> named_value(Params, <<"uri">>);
                <<"tasks/get">> -> named_value(Params, <<"taskId">>);
                <<"tasks/update">> -> named_value(Params, <<"taskId">>);
                <<"tasks/cancel">> -> named_value(Params, <<"taskId">>);
                _ -> undefined
            end,
            {ok, Method, Id, Name, Arguments};
        #{<<"id">> := Id} ->
            {error, Id};
        _ ->
            {error, null}
    catch
        _:_ -> {error, null}
    end.

named_value(Params, Key) ->
    case maps:get(Key, Params, undefined) of
        Value when is_binary(Value) -> Value;
        _ -> undefined
    end.

modern_header_error(Id, Message, Req) ->
    modern_header_error(Id, Message, null, Req).

modern_header_error(Id, Message, Data, Req) ->
    Error = beamai_mcp_protocol:modern_error(
        Id, header_mismatch, Message, Data),
    reply_json(400, encode_error(Error), Req).

%% @private Custom errors are protocol maps at this boundary; encode once.
encode_error(Error) when is_map(Error) ->
    beamai_utils:encode_json(Error);
encode_error(Error) ->
    Error.

method_not_allowed(Method, Allow, Req) ->
    Req2 = cowboy_req:reply(405, #{
        <<"content-type">> => <<"application/json">>,
        <<"allow">> => Allow
    }, beamai_utils:encode_json(#{
        <<"error">> => <<"Method not allowed">>,
        <<"method">> => Method
    }), Req),
    {ok, Req2, undefined}.

%% @private initialize：起会话级 server，登记，响应头发 session id
start_session(Body, Req, Config) ->
    {ok, ServerPid} = beamai_mcp_server_sup:start_server(Config),
    HandlerState = beamai_mcp_handler:init_with_server(ServerPid, Config),
    Headers = maps:to_list(cowboy_req:headers(Req)),
    {Type, Response, NewState} =
        beamai_mcp_handler:handle_post(Body, Headers, HandlerState),
    case beamai_mcp_handler:get_session_id(NewState) of
        undefined ->
            %% initialize 没走通（版本不合、参数非法……）：会话没建立，
            %% 不登记、把刚起的 server 停掉，错误照常返回
            catch beamai_mcp_server_sup:stop_server(ServerPid),
            reply_dispatched(Type, Response, undefined, Req);
        SessionId ->
            ok = beamai_mcp_session_registry:register(SessionId, ServerPid),
            reply_dispatched(Type, Response, SessionId, Req)
    end.

%% @private 后续请求：分发到会话既有的 server；**不许 close**（server 要活过本请求）
dispatch_to_session(ServerPid, Body, Req, Config) ->
    HandlerState = beamai_mcp_handler:init_with_server(ServerPid, Config),
    Headers = maps:to_list(cowboy_req:headers(Req)),
    {Type, Response, NewState} =
        beamai_mcp_handler:handle_post(Body, Headers, HandlerState),
    reply_dispatched(Type, Response, beamai_mcp_handler:get_session_id(NewState), Req).

%% @private 按 handler 判定的类型（json/sse）回复
reply_dispatched(json, Response, SessionId, Req) ->
    RespHeaders = build_response_headers(json, SessionId),
    Req2 = cowboy_req:reply(200, RespHeaders, Response, Req),
    {ok, Req2, undefined};
reply_dispatched(sse, Response, SessionId, Req) ->
    RespHeaders = build_response_headers(sse, SessionId),
    Req2 = cowboy_req:stream_reply(200, RespHeaders, Req),
    cowboy_req:stream_body(iolist_to_binary(Response), fin, Req2),
    {ok, Req2, undefined};
reply_dispatched(no_content, _Response, SessionId, Req) ->
    %% 批处理内全是通知：无响应体，按 MCP 规范回 202 Accepted
    RespHeaders = build_response_headers(json, SessionId),
    Req2 = cowboy_req:reply(202, RespHeaders, <<>>, Req),
    {ok, Req2, undefined}.

%% @private DELETE：客户端显式终止会话（规范允许；204 成功，404 查无此会话）
handle_session_delete(Req, _Config) ->
    case cowboy_req:header(<<"mcp-session-id">>, Req) of
        undefined ->
            reply_json(400, beamai_mcp_jsonrpc:invalid_request(null), Req);
        SessionId ->
            case beamai_mcp_session_registry:delete(SessionId) of
                ok ->
                    Req2 = cowboy_req:reply(204, #{}, <<>>, Req),
                    {ok, Req2, undefined};
                {error, not_found} ->
                    Req2 = cowboy_req:reply(404, #{}, <<>>, Req),
                    {ok, Req2, undefined}
            end
    end.

%% @private 请求体是否为 initialize（决定能否免 session id 头）
is_initialize_request(Body) ->
    try json:decode(Body) of
        #{<<"method">> := <<"initialize">>} -> true;
        _ -> false
    catch
        _:_ -> false
    end.

%% @private 以 JSON-RPC 错误体回复
reply_json(Status, ErrorBody, Req) ->
    Req2 = cowboy_req:reply(Status, #{
        <<"content-type">> => <<"application/json">>
    }, ErrorBody, Req),
    {ok, Req2, undefined}.

%%====================================================================
%% SSE 模式处理
%%====================================================================

%% @private 处理 SSE 初始化（GET 请求）
%%
%% SSE 是双端点会话：GET 建立事件流并返回 endpoint 事件（内含 POST 端点），
%% 客户端此后 POST 请求到该端点、响应经本流回推。因此 GET 这一步必须：
%%   - 起一个会话级 server（跨 POST 存活）；
%%   - 把 **session id 编进 endpoint URL**（POST 请求靠它自报身份）；
%%   - 登记 {session_id → server, 本 cowboy_loop 进程} 进 registry。
%%
%% 历史实现每次 GET `beamai_mcp_handler:init'（新建 server）却从不登记、
%% endpoint URL 也不带 session id——POST 进来根本无从定位会话，
%% 那个 handle_sse_message 只能干回 202、请求响应永远回不来。
handle_sse_init(Req, Config) ->
    %% 会话级 server（不能用嵌入式 init/1，那条路用完即停）
    {ok, ServerPid} = beamai_mcp_server_sup:start_server(Config),
    SessionId = beamai_mcp_types:new_session_id(),

    %% POST 端点 = <当前路径>/message?session_id=<id>
    BasePath = maps:get(sse_message_path, Config,
                        <<(cowboy_req:path(Req))/binary, "/message">>),
    Endpoint = <<BasePath/binary, "?session_id=", SessionId/binary>>,
    EndpointEvent = beamai_mcp_handler:format_sse_response(
                      <<"endpoint">>, beamai_utils:encode_json(#{<<"uri">> => Endpoint})),

    Req2 = cowboy_req:stream_reply(200, sse_headers(), Req),
    cowboy_req:stream_body(iolist_to_binary(EndpointEvent), nofin, Req2),

    ok = beamai_mcp_session_registry:register_sse(SessionId, ServerPid, self()),
    %% 配了广播 hub：会话流同时登记为 legacy 推送监听者（收全部 list_changed）
    {Registry, Heartbeat} =
        case maps:get(subscription_registry, Config, undefined) of
            Hub when is_pid(Hub) ->
                ok = beamai_mcp_subscriptions:subscribe_legacy(
                    Hub, SessionId, self()),
                _ = erlang:monitor(process, Hub),
                Ms = heartbeat_ms(Config),
                schedule_heartbeat(Ms),
                {Hub, Ms};
            _ ->
                {undefined, infinity}
        end,
    State = #sse_state{server_pid = ServerPid, session_id = SessionId,
                       config = Config, registry = Registry,
                       heartbeat_ms = Heartbeat},
    {cowboy_loop, Req2, State}.

%% @private 处理 SSE 模式下的消息 POST（`/message?session_id=X'）
%%
%% 用 session_id 从 registry 找到该会话的 server 与 SSE loop 进程：
%% 请求分发到 server，响应 push 给 loop（由 loop 写进 SSE 流），
%% 本 POST 自身回 202 Accepted——这正是 SSE 传输模式的规范形态
%% （POST 只投递，真正的响应从流出来）。
handle_sse_message(Req, _Config) ->
    {ok, Body, Req2} = cowboy_req:read_body(Req),
    case cowboy_req:match_qs([{session_id, [], undefined}], Req2) of
        #{session_id := undefined} ->
            reply_json(400, beamai_mcp_jsonrpc:invalid_request(null), Req2);
        #{session_id := SessionId} ->
            case beamai_mcp_session_registry:lookup_sse(SessionId) of
                {ok, ServerPid, LoopPid} ->
                    Response = dispatch_sse_request(ServerPid, Body),
                    LoopPid ! {send_event, <<"message">>, Response},
                    Req3 = cowboy_req:reply(202, #{
                        <<"content-type">> => <<"application/json">>
                    }, beamai_utils:encode_json(#{<<"status">> => <<"accepted">>}), Req2),
                    {ok, Req3, undefined};
                {error, not_found} ->
                    Req3 = cowboy_req:reply(404, #{}, <<>>, Req2),
                    {ok, Req3, undefined}
            end
    end.

%% @private 分发单条 SSE 消息，返回已编码的 JSON-RPC 响应 binary
dispatch_sse_request(ServerPid, Body) ->
    case beamai_mcp_jsonrpc:decode(Body) of
        {ok, Request} ->
            case beamai_mcp_server:handle_request(ServerPid, Request) of
                {ok, Response} -> Response;
                {error, _} ->
                    beamai_mcp_jsonrpc:internal_error(request_id(Request))
            end;
        {error, _} ->
            beamai_mcp_jsonrpc:parse_error(null)
    end.

request_id(Request) when is_map(Request) -> maps:get(<<"id">>, Request, null);
request_id(_) -> null.

%% @doc 处理 SSE 流中的消息
%%
%% 用于 cowboy_loop 模式
info({send_event, EventType, Data}, Req, State) ->
    %% 把会话响应写进 SSE 流（Data 已是编码好的 JSON-RPC 响应 binary）
    EventData = beamai_mcp_handler:format_sse_response(EventType, Data),
    cowboy_req:stream_body(iolist_to_binary(EventData), nofin, Req),
    {ok, Req, State};

info({subscription_event, Event}, Req, State) ->
    %% modern listen 流、legacy GET 推送流、SSE 会话流都走这里
    cowboy_req:stream_body(iolist_to_binary(Event), nofin, Req),
    {ok, Req, State};

info(beamai_mcp_heartbeat, Req, State) ->
    %% SSE 注释帧：客户端忽略，代理不再把连接当空闲掐掉
    cowboy_req:stream_body(?HEARTBEAT_FRAME, nofin, Req),
    schedule_heartbeat(state_heartbeat(State)),
    {ok, Req, State};

info(subscription_closed, Req, State) ->
    %% hub 的 close_all / 停机：优雅收尾（写 fin），不等对端超时
    graceful_close(Req, State);

info({'DOWN', _Ref, process, Pid, _Reason}, Req, State) ->
    case state_registry(State) of
        Pid -> graceful_close(Req, State);
        _ -> {ok, Req, State}
    end;

info(close, Req, State) ->
    %% registry 已负责停 server（stop_session_pids），这里只收流。
    {stop, Req, State};

info(_Info, Req, State) ->
    {ok, Req, State}.

%% cowboy_loop 进程终止（客户端断连等）：registry 的 monitor 会摘掉会话并停 server
terminate(_Reason, _Req, #modern_subscription_state{
    registry = Registry, subscription_id = Id}) ->
    catch beamai_mcp_subscriptions:unsubscribe(Registry, Id),
    ok;
terminate(_Reason, _Req, #sse_state{registry = Registry, session_id = Id})
  when is_pid(Registry) ->
    catch beamai_mcp_subscriptions:unsubscribe(Registry, Id),
    ok;
terminate(_Reason, _Req, _State) ->
    ok.

%% @private 写一个空的 fin 帧结束 SSE 响应，然后停掉 loop。
graceful_close(Req, State) ->
    catch cowboy_req:stream_body(<<>>, fin, Req),
    {stop, Req, State}.

state_heartbeat(#modern_subscription_state{heartbeat_ms = Ms}) -> Ms;
state_heartbeat(#sse_state{heartbeat_ms = Ms}) -> Ms;
state_heartbeat(_) -> infinity.

state_registry(#modern_subscription_state{registry = Registry}) -> Registry;
state_registry(#sse_state{registry = Registry}) -> Registry;
state_registry(_) -> undefined.

%%====================================================================
%% CORS 和 OPTIONS 处理
%%====================================================================

%% @private 处理 OPTIONS 请求（CORS 预检）
handle_options(Req, Config) ->
    Mode = maps:get(mode, Config, streamable_http),
    Methods = case Mode =:= streamable_http andalso
                   not beamai_mcp_protocol:is_modern_mode(Config) andalso
                   is_pid(maps:get(subscription_registry, Config, undefined)) of
        true -> <<"GET, ", (allowed_methods(Mode))/binary>>;
        false -> allowed_methods(Mode)
    end,
    Req2 = cowboy_req:reply(204, #{
        <<"access-control-allow-methods">> => Methods,
        <<"access-control-allow-headers">> =>
            <<"content-type, mcp-session-id, authorization, "
              "mcp-protocol-version, mcp-method, mcp-name, last-event-id">>,
        <<"access-control-max-age">> => <<"86400">>
    }, <<>>, Req),
    {ok, Req2, undefined}.

%%====================================================================
%% 内部函数
%%====================================================================

%% @private 构建响应头
-spec build_response_headers(json | sse, binary() | undefined) -> map().
build_response_headers(json, SessionId) ->
    %% CORS 头由 init/2 按 origin_allowed 策略挂在 Req 上（缺省仍是 `*'）
    Base = #{
        <<"content-type">> => <<"application/json">>
    },
    add_session_header(Base, SessionId);
build_response_headers(sse, SessionId) ->
    add_session_header(sse_headers(), SessionId).

%% @private 添加会话 ID 头
-spec add_session_header(map(), binary() | undefined) -> map().
add_session_header(Headers, undefined) ->
    Headers;
add_session_header(Headers, SessionId) ->
    Headers#{<<"mcp-session-id">> => SessionId}.

%% @private 获取允许的方法
-spec allowed_methods(atom()) -> binary().
allowed_methods(streamable_http) -> <<"POST, DELETE, OPTIONS">>;
allowed_methods(sse_init) -> <<"GET, OPTIONS">>;
allowed_methods(sse_message) -> <<"POST, OPTIONS">>;
allowed_methods(_) -> <<"POST, GET, OPTIONS">>.
