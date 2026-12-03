%%%-------------------------------------------------------------------
%%% @doc A2A 1.0 客户端
%%%
%%% 支持 JSON-RPC 与 HTTP+JSON 两种绑定，全部 11 个操作。
%%%
%%% ```erlang
%%% %% 发现并按名片挑接口
%%% {ok, Client} = beamai_a2a_client:connect(<<"https://agent.example.com">>, #{api_key => Key}),
%%%
%%% %% 阻塞发送（缺省等到终态 / 中断态）
%%% {ok, #{<<"task">> := Task}} =
%%%     beamai_a2a_client:send_message(Client, beamai_a2a_client:text_message(<<"hi">>)),
%%%
%%% %% 流式：回调收到每个 StreamResponse，返回值是聚合后的最终任务
%%% {ok, #{<<"task">> := Final}} =
%%%     beamai_a2a_client:send_streaming_message(Client, Msg, fun(Ev) -> io:format("~p~n", [Ev]) end).
%%% '''
%%%
%%% 不经发现、直接指定端点：
%%% ```erlang
%%% Client = beamai_a2a_client:new(<<"https://host/a2a/rest">>, #{binding => http_json}).
%%% '''
%%%
%%% 错误统一为 `{error, beamai_a2a_errors:error()}'（对端返回的 A2A 错误）或
%%% `{error, {transport, Reason}}'（网络层）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_client).

-export([
    %% 发现与连接
    discover/1,
    discover/2,
    get_agent_card/2,
    connect/2,
    new/2,

    %% 操作
    send_message/2,
    send_message/3,
    send_streaming_message/3,
    send_streaming_message/4,
    get_task/2,
    get_task/3,
    list_tasks/2,
    cancel_task/2,
    subscribe_to_task/3,
    create_push_config/3,
    get_push_config/3,
    list_push_configs/3,
    delete_push_config/3,
    get_extended_agent_card/1,
    call/3,

    %% 便捷
    text_message/1,
    text_message/2
]).

-type client() :: #{
    url := binary(),
    binding := binary(),
    tenant => binary(),
    version => binary(),
    extensions => [binary()],
    headers => [{binary(), binary()}],
    api_key => binary(),
    timeout => pos_integer(),
    pool => atom(),
    card => map()
}.
-type callback() :: fun((map()) -> term()) | undefined.
-type result() :: {ok, map()} | {error, beamai_a2a_errors:error() | {transport, term()}}.

-export_type([client/0, callback/0, result/0]).

-define(CARD_PATH, <<"/.well-known/agent-card.json">>).
-define(DEFAULT_TIMEOUT, 30000).
-define(STREAM_TIMEOUT, 300000).

%%====================================================================
%% 发现与连接
%%====================================================================

%% @doc 取对端名片（BaseUrl + /.well-known/agent-card.json）
-spec discover(binary() | string()) -> {ok, map()} | {error, term()}.
discover(BaseUrl) ->
    discover(BaseUrl, #{}).

%% @doc 取对端名片（Opts：timeout、headers）
-spec discover(binary() | string(), map()) -> {ok, map()} | {error, term()}.
discover(BaseUrl, Opts) ->
    get_agent_card(<<(strip_slash(beamai_utils:to_binary(BaseUrl)))/binary, ?CARD_PATH/binary>>, Opts).

%% @doc 从完整 URL 取名片
-spec get_agent_card(binary() | string(), map()) -> {ok, map()} | {error, term()}.
get_agent_card(Url, Opts) ->
    HttpOpts = #{timeout => maps:get(timeout, Opts, ?DEFAULT_TIMEOUT),
                 headers => maps:get(headers, Opts, [])},
    case beamai_http:get(Url, #{}, HttpOpts) of
        {ok, Body} -> beamai_a2a_card:decode(Body);
        {error, Reason} -> {error, {discovery_failed, Reason}}
    end.

%% @doc 发现（或直接用给定名片）并挑选接口，得到客户端
%%
%% Opts：`bindings'（偏好的绑定，缺省 [jsonrpc, http_json]）、`api_key'、
%% `headers'、`extensions'、`timeout'。
-spec connect(binary() | string() | map(), map()) -> {ok, client()} | {error, term()}.
connect(Card, Opts) when is_map(Card) ->
    case beamai_a2a_card:select_interface(Card, Opts) of
        {ok, Iface} ->
            Base = maps:with([api_key, headers, extensions, timeout, pool], Opts),
            Client = Base#{
                url => maps:get(<<"url">>, Iface),
                binding => maps:get(<<"protocolBinding">>, Iface),
                version => beamai_a2a_types:protocol_version(),
                card => Card
            },
            {ok, case maps:get(<<"tenant">>, Iface, undefined) of
                undefined -> Client;
                T -> Client#{tenant => T}
            end};
        Error ->
            Error
    end;
connect(BaseUrl, Opts) ->
    case discover(BaseUrl, Opts) of
        {ok, Card} -> connect(Card, Opts);
        Error -> Error
    end.

%% @doc 直接指定端点
%%
%% Opts：`binding'（jsonrpc | http_json，缺省 jsonrpc）、`tenant'、`api_key'、
%% `headers'、`extensions'、`timeout'、`version'。
-spec new(binary() | string(), map()) -> client().
new(Url, Opts) ->
    Base = maps:with([tenant, api_key, headers, extensions, timeout, pool], Opts),
    Base#{
        url => strip_slash(beamai_utils:to_binary(Url)),
        binding => beamai_a2a_card:binding_name(maps:get(binding, Opts, jsonrpc)),
        version => maps:get(version, Opts, beamai_a2a_types:protocol_version())
    }.

%%====================================================================
%% 操作
%%====================================================================

%% @doc SendMessage（阻塞，缺省等到终态 / 中断态）
-spec send_message(client(), map()) -> result().
send_message(Client, Message) ->
    send_message(Client, Message, #{}).

%% @doc SendMessage
%%
%% Opts：`context_id'、`task_id'（继续已有任务）、`history_length'、
%% `return_immediately'、`accepted_output_modes'、`push_config'、`metadata'。
-spec send_message(client(), map(), map()) -> result().
send_message(Client, Message, Opts) ->
    call(Client, send_message, send_params(Message, Opts)).

%% @doc SendStreamingMessage（回调逐个收 StreamResponse；返回聚合结果）
-spec send_streaming_message(client(), map(), callback()) -> result().
send_streaming_message(Client, Message, Callback) ->
    send_streaming_message(Client, Message, Callback, #{}).

%% @doc SendStreamingMessage（带选项，同 send_message/3）
-spec send_streaming_message(client(), map(), callback(), map()) -> result().
send_streaming_message(Client, Message, Callback, Opts) ->
    stream(Client, send_streaming_message, send_params(Message, Opts), Callback).

%% @doc GetTask
-spec get_task(client(), binary()) -> result().
get_task(Client, TaskId) ->
    get_task(Client, TaskId, #{}).

%% @doc GetTask（Opts：history_length）
-spec get_task(client(), binary(), map()) -> result().
get_task(Client, TaskId, Opts) ->
    call(Client, get_task, put_opt(<<"historyLength">>, maps:get(history_length, Opts, undefined),
                                   #{<<"id">> => TaskId})).

%% @doc ListTasks
%%
%% Filters：`context_id'、`status'（atom 或枚举名）、`page_size'、`page_token'、
%% `history_length'、`status_timestamp_after'（毫秒或 ISO 串）、`include_artifacts'。
-spec list_tasks(client(), map()) -> result().
list_tasks(Client, Filters) ->
    Status = case maps:get(status, Filters, undefined) of
        A when is_atom(A), A =/= undefined -> beamai_a2a_types:task_state_to_binary(A);
        S -> S
    end,
    After = case maps:get(status_timestamp_after, Filters, undefined) of
        Ms when is_integer(Ms) -> beamai_a2a_types:timestamp_to_iso8601(Ms);
        T -> T
    end,
    Params = lists:foldl(fun({K, V}, Acc) -> put_opt(K, V, Acc) end, #{}, [
        {<<"contextId">>, maps:get(context_id, Filters, undefined)},
        {<<"status">>, Status},
        {<<"pageSize">>, maps:get(page_size, Filters, undefined)},
        {<<"pageToken">>, maps:get(page_token, Filters, undefined)},
        {<<"historyLength">>, maps:get(history_length, Filters, undefined)},
        {<<"statusTimestampAfter">>, After},
        {<<"includeArtifacts">>, maps:get(include_artifacts, Filters, undefined)}
    ]),
    call(Client, list_tasks, Params).

%% @doc CancelTask
-spec cancel_task(client(), binary()) -> result().
cancel_task(Client, TaskId) ->
    call(Client, cancel_task, #{<<"id">> => TaskId}).

%% @doc SubscribeToTask（回调逐个收 StreamResponse；返回聚合结果）
-spec subscribe_to_task(client(), binary(), callback()) -> result().
subscribe_to_task(Client, TaskId, Callback) ->
    stream(Client, subscribe_to_task, #{<<"id">> => TaskId}, Callback).

%% @doc CreateTaskPushNotificationConfig
%%
%% Config：`#{<<"url">> => ..., <<"token">> => ..., <<"authentication">> => ..., <<"id">> => ...}'。
-spec create_push_config(client(), binary(), map()) -> result().
create_push_config(Client, TaskId, Config) ->
    call(Client, create_push_config, Config#{<<"taskId">> => TaskId}).

%% @doc GetTaskPushNotificationConfig
-spec get_push_config(client(), binary(), binary()) -> result().
get_push_config(Client, TaskId, Id) ->
    call(Client, get_push_config, #{<<"taskId">> => TaskId, <<"id">> => Id}).

%% @doc ListTaskPushNotificationConfigs（Opts：page_size、page_token）
-spec list_push_configs(client(), binary(), map()) -> result().
list_push_configs(Client, TaskId, Opts) ->
    P0 = #{<<"taskId">> => TaskId},
    P1 = put_opt(<<"pageSize">>, maps:get(page_size, Opts, undefined), P0),
    call(Client, list_push_configs, put_opt(<<"pageToken">>, maps:get(page_token, Opts, undefined), P1)).

%% @doc DeleteTaskPushNotificationConfig
-spec delete_push_config(client(), binary(), binary()) -> result().
delete_push_config(Client, TaskId, Id) ->
    call(Client, delete_push_config, #{<<"taskId">> => TaskId, <<"id">> => Id}).

%% @doc GetExtendedAgentCard
-spec get_extended_agent_card(client()) -> result().
get_extended_agent_card(Client) ->
    call(Client, get_extended_agent_card, #{}).

%% @doc 通用调用（非流式操作）
-spec call(client(), beamai_a2a_handler:operation(), map()) -> result().
call(Client, Op, Params0) ->
    Params = with_tenant(Client, Params0),
    case maps:get(binding, Client) of
        <<"JSONRPC">> -> rpc(Client, Op, Params);
        <<"HTTP+JSON">> -> rest(Client, Op, Params);
        Other -> {error, {transport, {unsupported_binding, Other}}}
    end.

%%====================================================================
%% 便捷
%%====================================================================

%% @doc 用户文本消息
-spec text_message(iodata()) -> map().
text_message(Text) ->
    beamai_a2a_convert:text_message(user, Text).

%% @doc 文本消息（指定角色）
-spec text_message(iodata(), user | agent) -> map().
text_message(Text, Role) ->
    beamai_a2a_convert:text_message(Role, Text).

%%====================================================================
%% JSON-RPC
%%====================================================================

rpc(Client, Op, Params) ->
    Body = beamai_a2a_jsonrpc:encode_request(beamai_id:gen_id(<<"req">>),
                                             beamai_a2a_jsonrpc:operation_to_method(Op), Params),
    Headers = [{<<"Content-Type">>, <<"application/json">>} | common_headers(Client)],
    case beamai_http:request(post, maps:get(url, Client), Headers, Body, http_opts(Client)) of
        {ok, Resp} -> rpc_result(decode_body(Resp));
        {error, {http_error, _Status, ErrBody}} -> rpc_result(decode_body(ErrBody));
        {error, {http_error, _Status, ErrBody, _}} -> rpc_result(decode_body(ErrBody));
        {error, Reason} -> {error, {transport, Reason}}
    end.

rpc_result(#{<<"result">> := Result}) -> {ok, Result};
rpc_result(#{<<"error">> := Err}) -> {error, beamai_a2a_errors:from_jsonrpc(Err)};
rpc_result(Other) -> {error, beamai_a2a_errors:new(invalid_agent_response,
                                                   <<"malformed JSON-RPC response">>,
                                                   #{raw => Other})}.

%%====================================================================
%% HTTP+JSON
%%====================================================================

rest(Client, Op, Params) ->
    {Method, Url, Body} = rest_request(Client, Op, Params),
    Headers = [{<<"Content-Type">>, <<"application/a2a+json">>},
               {<<"Accept">>, <<"application/a2a+json">>} | common_headers(Client)],
    case beamai_http:request(method_atom(Method), Url, Headers, Body, http_opts(Client)) of
        {ok, Resp} -> {ok, decode_body(Resp)};
        {error, {http_error, Status, ErrBody}} -> {error, beamai_a2a_errors:from_http(Status, ErrBody)};
        {error, {http_error, Status, ErrBody, _}} -> {error, beamai_a2a_errors:from_http(Status, ErrBody)};
        {error, Reason} -> {error, {transport, Reason}}
    end.

rest_request(Client, Op, Params) ->
    {Method, Path} = beamai_a2a_rest:path_for(Op, Params),
    Rest = maps:without(path_keys(Op), Params),
    Base = <<(maps:get(url, Client))/binary, Path/binary>>,
    case Method of
        M when M =:= <<"GET">>; M =:= <<"DELETE">> ->
            Url = case map_size(Rest) of
                0 -> Base;
                _ -> <<Base/binary, "?", (query_string(Rest))/binary>>
            end,
            {Method, Url, <<>>};
        _ ->
            {Method, Base, beamai_utils:encode_json(Rest)}
    end.

path_keys(get_task) -> [<<"id">>, <<"tenant">>];
path_keys(cancel_task) -> [<<"id">>, <<"tenant">>];
path_keys(subscribe_to_task) -> [<<"id">>, <<"tenant">>];
path_keys(get_push_config) -> [<<"taskId">>, <<"id">>, <<"tenant">>];
path_keys(delete_push_config) -> [<<"taskId">>, <<"id">>, <<"tenant">>];
path_keys(list_push_configs) -> [<<"taskId">>, <<"tenant">>];
path_keys(create_push_config) -> [<<"taskId">>, <<"tenant">>];
path_keys(_) -> [<<"tenant">>].

query_string(Params) ->
    uri_string:compose_query([{K, query_value(V)} || {K, V} <- lists:sort(maps:to_list(Params))]).

query_value(V) when is_binary(V) -> V;
query_value(V) when is_integer(V) -> integer_to_binary(V);
query_value(true) -> <<"true">>;
query_value(false) -> <<"false">>;
query_value(V) when is_atom(V) -> atom_to_binary(V, utf8).

method_atom(<<"GET">>) -> get;
method_atom(<<"POST">>) -> post;
method_atom(<<"DELETE">>) -> delete.

%%====================================================================
%% 流式
%%====================================================================

stream(Client, Op, Params0, Callback) ->
    Params = with_tenant(Client, Params0),
    Binding = maps:get(binding, Client),
    {Method, Url, Body, Headers} = case Binding of
        <<"JSONRPC">> ->
            B = beamai_a2a_jsonrpc:encode_request(beamai_id:gen_id(<<"req">>),
                                                  beamai_a2a_jsonrpc:operation_to_method(Op), Params),
            {post, maps:get(url, Client), B,
             [{<<"Content-Type">>, <<"application/json">>} | common_headers(Client)]};
        <<"HTTP+JSON">> ->
            {M, U, B} = rest_request(Client, Op, Params),
            {method_atom(M), U, B,
             [{<<"Content-Type">>, <<"application/a2a+json">>} | common_headers(Client)]}
    end,
    Acc0 = #{buffer => <<>>, result => undefined, error => undefined, binding => Binding,
             callback => Callback},
    HttpOpts = stream_pool(Client, (http_opts(Client))#{
        timeout => maps:get(timeout, Client, ?STREAM_TIMEOUT),
        init_acc => Acc0
    }),
    Handler = fun(Chunk, Acc) -> on_chunk(Chunk, Acc) end,
    case beamai_http:stream_request(Method, Url, [{<<"Accept">>, <<"text/event-stream">>} | Headers],
                                    Body, HttpOpts, Handler) of
        {ok, Acc} -> finish_stream(Acc);
        {error, {http_error, Status, ErrBody}} -> stream_http_error(Binding, Status, ErrBody);
        {error, {http_error, Status, ErrBody, _}} -> stream_http_error(Binding, Status, ErrBody);
        {error, Reason} -> {error, {transport, Reason}}
    end.

on_chunk(Chunk, #{buffer := Buf} = Acc) ->
    Data = binary:replace(<<Buf/binary, Chunk/binary>>, <<"\r\n">>, <<"\n">>, [global]),
    {Rest, Events} = beamai_sse:parse(Data),
    handle_events(Events, Acc#{buffer := Rest}).

handle_events([], Acc) ->
    {continue, Acc};
handle_events([#{data := Data} | Rest], Acc) ->
    case stream_payload(Data, Acc) of
        {event, SR} ->
            Acc1 = Acc#{result := aggregate(SR, maps:get(result, Acc))},
            case invoke(maps:get(callback, Acc), SR) of
                stop -> {done, Acc1};
                _ -> handle_events(Rest, Acc1)
            end;
        {error, Err} ->
            {done, Acc#{error := Err}};
        skip ->
            handle_events(Rest, Acc)
    end;
handle_events([_ | Rest], Acc) ->
    handle_events(Rest, Acc).

stream_payload(Data, #{binding := Binding}) ->
    try json:decode(Data) of
        #{<<"result">> := SR} when Binding =:= <<"JSONRPC">> -> {event, SR};
        #{<<"error">> := E} when Binding =:= <<"JSONRPC">> -> {error, beamai_a2a_errors:from_jsonrpc(E)};
        #{<<"error">> := _} = E -> {error, beamai_a2a_errors:from_http(500, E)};
        SR when is_map(SR) -> {event, SR};
        _ -> skip
    catch
        _:_ -> skip
    end.

invoke(undefined, _SR) -> ok;
invoke(Fun, SR) when is_function(Fun, 1) -> Fun(SR).

finish_stream(#{error := Err}) when Err =/= undefined ->
    {error, Err};
finish_stream(#{result := undefined, buffer := Buf, binding := Binding}) ->
    %% 没有任何 SSE 事件：对端可能直接回了一个 JSON 错误
    case decode_body(Buf) of
        #{<<"error">> := E} when Binding =:= <<"JSONRPC">> -> {error, beamai_a2a_errors:from_jsonrpc(E)};
        #{<<"error">> := _} = E -> {error, beamai_a2a_errors:from_http(500, E)};
        _ -> {error, beamai_a2a_errors:new(invalid_agent_response, <<"empty stream">>)}
    end;
finish_stream(#{result := Result}) ->
    {ok, Result}.

stream_http_error(<<"JSONRPC">>, _Status, Body) ->
    case decode_body(Body) of
        #{<<"error">> := E} -> {error, beamai_a2a_errors:from_jsonrpc(E)};
        Other -> {error, {transport, {unexpected_body, Other}}}
    end;
stream_http_error(_, Status, Body) ->
    {error, beamai_a2a_errors:from_http(Status, Body)}.

%% 把 StreamResponse 聚合成最终的 `#{<<"task">> => Task}' / `#{<<"message">> => Msg}'
aggregate(#{<<"task">> := Task}, _) ->
    #{<<"task">> => Task};
aggregate(#{<<"message">> := Msg}, _) ->
    #{<<"message">> => Msg};
aggregate(#{<<"statusUpdate">> := Ev}, Acc) ->
    Task = acc_task(Ev, Acc),
    #{<<"task">> => Task#{<<"status">> => maps:get(<<"status">>, Ev)}};
aggregate(#{<<"artifactUpdate">> := Ev}, Acc) ->
    Task = acc_task(Ev, Acc),
    Art = maps:get(<<"artifact">>, Ev),
    Id = maps:get(<<"artifactId">>, Art),
    Arts = maps:get(<<"artifacts">>, Task, []),
    Merged = case {maps:get(<<"append">>, Ev, false), lists:partition(
                     fun(A) -> maps:get(<<"artifactId">>, A, undefined) =:= Id end, Arts)} of
        {true, {[Old], Others}} ->
            Others ++ [Old#{<<"parts">> => maps:get(<<"parts">>, Old, []) ++ maps:get(<<"parts">>, Art, [])}];
        {_, {_, Others}} ->
            Others ++ [Art]
    end,
    #{<<"task">> => Task#{<<"artifacts">> => Merged}};
aggregate(_Other, Acc) ->
    Acc.

acc_task(_Ev, #{<<"task">> := Task}) -> Task;
acc_task(Ev, _) ->
    #{<<"id">> => maps:get(<<"taskId">>, Ev), <<"contextId">> => maps:get(<<"contextId">>, Ev),
      <<"status">> => #{<<"state">> => <<"TASK_STATE_UNSPECIFIED">>}}.

%%====================================================================
%% 内部
%%====================================================================

send_params(Message, Opts) ->
    Msg0 = case maps:is_key(<<"messageId">>, Message) of
        true -> Message;
        false -> Message#{<<"messageId">> => beamai_a2a_convert:generate_message_id()}
    end,
    Msg1 = put_opt(<<"contextId">>, maps:get(context_id, Opts, undefined), Msg0),
    Msg = put_opt(<<"taskId">>, maps:get(task_id, Opts, undefined), Msg1),
    Conf = lists:foldl(fun({K, V}, Acc) -> put_opt(K, V, Acc) end, #{}, [
        {<<"acceptedOutputModes">>, maps:get(accepted_output_modes, Opts, undefined)},
        {<<"historyLength">>, maps:get(history_length, Opts, undefined)},
        {<<"returnImmediately">>, maps:get(return_immediately, Opts, undefined)},
        {<<"taskPushNotificationConfig">>, maps:get(push_config, Opts, undefined)}
    ]),
    P0 = #{<<"message">> => Msg},
    P1 = case map_size(Conf) of
        0 -> P0;
        _ -> P0#{<<"configuration">> => Conf}
    end,
    put_opt(<<"metadata">>, maps:get(metadata, Opts, undefined), P1).

with_tenant(#{tenant := T}, Params) when is_binary(T), T =/= <<>> ->
    case maps:is_key(<<"tenant">>, Params) of
        true -> Params;
        false -> Params#{<<"tenant">> => T}
    end;
with_tenant(_, Params) ->
    Params.

common_headers(Client) ->
    H0 = [{<<"A2A-Version">>, maps:get(version, Client, beamai_a2a_types:protocol_version())}
          | maps:get(headers, Client, [])],
    H1 = case maps:get(extensions, Client, []) of
        [] -> H0;
        Exts -> [{<<"A2A-Extensions">>, iolist_to_binary(lists:join(<<", ">>, Exts))} | H0]
    end,
    case maps:get(api_key, Client, undefined) of
        undefined -> H1;
        Key -> [{<<"Authorization">>, <<"Bearer ", (beamai_utils:to_binary(Key))/binary>>} | H1]
    end.

http_opts(Client) ->
    #{timeout => maps:get(timeout, Client, ?DEFAULT_TIMEOUT)}.

%% SSE 是长连流，Gun 后端走 http_pool_stream；调用方显式给了 pool 就照用
stream_pool(Client, HttpOpts) ->
    case maps:find(pool, Client) of
        {ok, Pool} -> HttpOpts#{pool => Pool};
        error ->
            case beamai_http:get_backend() of
                beamai_http_gun -> HttpOpts#{pool => http_pool_stream};
                _ -> HttpOpts
            end
    end.

decode_body(M) when is_map(M) -> M;
decode_body(L) when is_list(L) -> L;
decode_body(<<>>) -> #{};
decode_body(B) when is_binary(B) ->
    try json:decode(B)
    catch _:_ -> B
    end;
decode_body(Other) -> Other.

put_opt(_K, undefined, M) -> M;
put_opt(K, V, M) -> M#{K => V}.

strip_slash(<<>>) -> <<>>;
strip_slash(Url) ->
    case binary:last(Url) of
        $/ -> binary:part(Url, 0, byte_size(Url) - 1);
        _ -> Url
    end.
