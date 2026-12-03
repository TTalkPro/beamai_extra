%%%-------------------------------------------------------------------
%%% @doc A2A 1.0 HTTP 层（框架无关）
%%%
%%% 把一个 HTTP 请求变成响应，不依赖具体 HTTP 服务器。适配器
%%% （如 {@link beamai_a2a_cowboy_handler}）只需要把请求拆成 map 交进来，
%%% 再把结果写回去。
%%%
%%% 请求：
%%% ```
%%% #{method => <<"POST">>,
%%%   path => <<"/message:send">>,      %% 挂载点之后的路径（REST 用）
%%%   query => [{Key, Value}],
%%%   headers => [{Name, Value}],
%%%   body => binary()}
%%% '''
%%%
%%% 选项：
%%% ```
%%% #{server => Server,                 %% 必需：beamai_a2a_server
%%%   binding => jsonrpc | rest | agent_card,
%%%   cors => true,                     %% 是否加 Access-Control-Allow-Origin: *
%%%   keepalive => 15000}               %% SSE 空闲多久发一次保活注释
%%% '''
%%%
%%% 响应：
%%% - `{reply, Status, Headers, Body}'
%%% - `{stream, Status, Headers, SseStream}'：之后反复调
%%%   {@link next_chunk/1} 取 `{data, Bin, SseStream}'，直到 `done'。
%%%
%%% 处理顺序：解析 → 版本协商（A2A-Version）→ 扩展协商（A2A-Extensions）
%%% → 认证与限流 → 操作。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_http_handler).

-export([
    handle/2,
    next_chunk/1,
    close_stream/1,
    build_rate_limit_headers/1
]).

-type request() :: #{method := binary(), path => binary(), query => [{binary(), binary()}],
                     headers := [{binary(), binary()}], body => binary()}.
-type response() :: {reply, pos_integer(), map(), binary()}
                  | {stream, pos_integer(), map(), sse_stream()}.
-opaque sse_stream() :: #{inner := beamai_a2a_handler:stream(),
                          binding := jsonrpc | rest,
                          rpc_id := term(),
                          keepalive := timeout()}.

-export_type([request/0, response/0, sse_stream/0]).

%% beamai_jsonrpc:decode/1 的 spec 写批量元素是 [map()]，实际会原样透传
%% `[1, 2]' 这类非对象元素；batch_entry/3 的兜底分支在运行时是需要的。
-dialyzer({no_match, batch_entry/3}).

-define(A2A_JSON, <<"application/a2a+json">>).
-define(JSON, <<"application/json">>).
-define(DEFAULT_KEEPALIVE, 15000).

%%====================================================================
%% API
%%====================================================================

%% @doc 处理一个 HTTP 请求
-spec handle(request(), map()) -> response().
handle(Req, Opts) ->
    case maps:get(binding, Opts, jsonrpc) of
        agent_card -> agent_card(Req, Opts);
        jsonrpc -> jsonrpc(Req, Opts);
        rest -> rest(Req, Opts)
    end.

%% @doc 取下一个 SSE 帧
-spec next_chunk(sse_stream()) -> {data, binary(), sse_stream()} | done.
next_chunk(#{inner := Inner, binding := Binding, rpc_id := Id, keepalive := KA} = S) ->
    case beamai_a2a_handler:stream_next(Inner, KA) of
        {event, SR, Inner1} ->
            Frame = case Binding of
                jsonrpc -> beamai_a2a_jsonrpc:sse_frame(beamai_a2a_jsonrpc:success_response(Id, SR));
                rest -> <<"data: ", (beamai_utils:encode_json(SR))/binary, "\n\n">>
            end,
            {data, Frame, S#{inner := Inner1}};
        {timeout, Inner1} ->
            {data, <<": keepalive\n\n">>, S#{inner := Inner1}};
        done ->
            done
    end.

%% @doc 客户端断开时关闭流
-spec close_stream(sse_stream()) -> ok.
close_stream(#{inner := Inner}) ->
    beamai_a2a_handler:stream_close(Inner).

%% @doc 限流响应头
-spec build_rate_limit_headers(map()) -> map().
build_rate_limit_headers(#{enabled := false}) ->
    #{};
build_rate_limit_headers(Info) when map_size(Info) =:= 0 ->
    #{};
build_rate_limit_headers(Info) ->
    Base = #{
        <<"x-ratelimit-limit">> => integer_to_binary(maps:get(limit, Info, 0)),
        <<"x-ratelimit-remaining">> => integer_to_binary(maps:get(remaining, Info, 0)),
        <<"x-ratelimit-reset">> => integer_to_binary(maps:get(reset_at, Info, 0))
    },
    case maps:get(retry_after, Info, 0) of
        R when is_integer(R), R > 0 -> Base#{<<"retry-after">> => integer_to_binary(max(1, R div 1000))};
        _ -> Base
    end.

%%====================================================================
%% 名片
%%====================================================================

agent_card(#{method := <<"GET">>} = Req, Opts) ->
    Config = beamai_a2a_server:config(maps:get(server, Opts)),
    ETag = maps:get(card_etag, Config),
    Headers = (base_headers(Opts, ?JSON))#{
        <<"cache-control">> => <<"public, max-age=300">>,
        <<"etag">> => ETag
    },
    case header(Req, <<"if-none-match">>) of
        ETag -> {reply, 304, maps:remove(<<"content-type">>, Headers), <<>>};
        _ -> {reply, 200, Headers, beamai_utils:encode_json(maps:get(card, Config))}
    end;
agent_card(_Req, Opts) ->
    {reply, 405, (base_headers(Opts, ?JSON))#{<<"allow">> => <<"GET">>}, <<>>}.

%%====================================================================
%% JSON-RPC
%%====================================================================

jsonrpc(#{method := <<"POST">>} = Req, Opts) ->
    case beamai_a2a_jsonrpc:decode(maps:get(body, Req, <<>>)) of
        {ok, {batch, []}} ->
            rpc_reply(200, #{}, beamai_a2a_jsonrpc:error_response(
                null, beamai_a2a_errors:new(invalid_request, <<"empty batch">>)), Opts);
        {ok, {batch, Msgs}} ->
            jsonrpc_batch(Msgs, Req, Opts);
        {ok, Msg} when is_map(Msg) ->
            jsonrpc_single(Msg, Req, Opts);
        {error, _} ->
            rpc_reply(200, #{}, beamai_a2a_jsonrpc:error_response(
                null, beamai_a2a_errors:new(parse_error, <<"Parse error">>)), Opts)
    end;
jsonrpc(_Req, Opts) ->
    {reply, 405, (base_headers(Opts, ?JSON))#{<<"allow">> => <<"POST">>}, <<>>}.

jsonrpc_single(Msg, Req, Opts) ->
    Id = maps:get(<<"id">>, Msg, null),
    case preflight(Req, Opts) of
        {ok, ReqCtx, ExtraHeaders} ->
            case rpc_call(Msg, ReqCtx, Opts) of
                {stream, Stream} ->
                    sse_response(jsonrpc, Id, Stream, ExtraHeaders, Opts);
                Resp ->
                    rpc_reply(200, ExtraHeaders, Resp, Opts)
            end;
        {error, Err, ExtraHeaders} ->
            rpc_reply(preflight_status(Err), ExtraHeaders,
                      beamai_a2a_jsonrpc:error_response(Id, Err), Opts)
    end.

jsonrpc_batch(Msgs, Req, Opts) ->
    case preflight(Req, Opts) of
        {ok, ReqCtx, ExtraHeaders} ->
            Resps = [batch_entry(M, ReqCtx, Opts) || M <- Msgs],
            rpc_reply(200, ExtraHeaders, Resps, Opts);
        {error, Err, ExtraHeaders} ->
            rpc_reply(preflight_status(Err), ExtraHeaders,
                      beamai_a2a_jsonrpc:error_response(null, Err), Opts)
    end.

batch_entry(M, ReqCtx, Opts) when is_map(M) ->
    case rpc_call(M, ReqCtx, Opts) of
        {stream, Stream} ->
            beamai_a2a_handler:stream_close(Stream),
            beamai_a2a_jsonrpc:error_response(
                maps:get(<<"id">>, M, null),
                beamai_a2a_errors:new(invalid_request, <<"streaming methods are not allowed in a batch">>));
        Resp ->
            Resp
    end;
batch_entry(_M, _ReqCtx, _Opts) ->
    beamai_a2a_jsonrpc:error_response(null, beamai_a2a_errors:new(invalid_request, <<"Invalid Request">>)).

rpc_call(#{<<"method">> := Method} = M, ReqCtx, Opts) when is_binary(Method) ->
    Id = maps:get(<<"id">>, M, null),
    case beamai_a2a_jsonrpc:method_to_operation(Method) of
        {ok, Op} ->
            Params = case maps:get(<<"params">>, M, #{}) of
                null -> #{};
                P -> P
            end,
            case beamai_a2a_handler:handle(maps:get(server, Opts), Op, Params, ReqCtx) of
                {ok, Result} -> beamai_a2a_jsonrpc:success_response(Id, Result);
                {stream, Stream} -> {stream, Stream};
                {error, Err} -> beamai_a2a_jsonrpc:error_response(Id, Err)
            end;
        error ->
            beamai_a2a_jsonrpc:error_response(
                Id, beamai_a2a_errors:new(method_not_found, <<"Method not found">>, #{method => Method}))
    end;
rpc_call(M, _ReqCtx, _Opts) ->
    beamai_a2a_jsonrpc:error_response(maps:get(<<"id">>, M, null),
                                      beamai_a2a_errors:new(invalid_request, <<"Invalid Request">>)).

rpc_reply(Status, Extra, Body, Opts) ->
    {reply, Status, maps:merge(base_headers(Opts, ?JSON), Extra), beamai_utils:encode_json(Body)}.

%% 认证 / 限流在 JSON-RPC 下也用 HTTP 状态码表达，其余预检错误照常 200
preflight_status({a2a_error, Type, _, _}) when Type =:= unauthenticated;
                                              Type =:= permission_denied;
                                              Type =:= rate_limited ->
    beamai_a2a_errors:http_status(Type);
preflight_status(_) ->
    200.

%%====================================================================
%% HTTP+JSON
%%====================================================================

rest(#{method := Method} = Req, Opts) ->
    Segments = beamai_a2a_rest:split_path(maps:get(path, Req, <<"/">>)),
    case beamai_a2a_rest:route(Method, Segments) of
        {ok, Op, PathParams} ->
            case rest_params(Method, Req, PathParams) of
                {ok, Params} ->
                    case preflight(Req, Opts) of
                        {ok, ReqCtx, Extra} ->
                            case beamai_a2a_handler:handle(maps:get(server, Opts), Op, Params, ReqCtx) of
                                {ok, Result} -> rest_reply(200, Extra, Result, Opts);
                                {stream, Stream} -> sse_response(rest, null, Stream, Extra, Opts);
                                {error, Err} -> rest_error(Err, Extra, Opts)
                            end;
                        {error, Err, Extra} ->
                            rest_error(Err, Extra, Opts)
                    end;
                {error, Err} ->
                    rest_error(Err, #{}, Opts)
            end;
        {error, not_found} ->
            rest_error(beamai_a2a_errors:new(method_not_found, <<"Not found">>), #{}, Opts);
        {error, method_not_allowed} ->
            {reply, 405, base_headers(Opts, ?A2A_JSON), <<>>}
    end.

rest_params(Method, Req, PathParams) when Method =:= <<"GET">>; Method =:= <<"DELETE">> ->
    Query = maps:from_list([{K, V} || {K, V} <- maps:get(query, Req, []),
                                      K =/= <<"A2A-Version">>]),
    {ok, maps:merge(Query, PathParams)};
rest_params(_Method, Req, PathParams) ->
    case maps:get(body, Req, <<>>) of
        <<>> ->
            {ok, PathParams};
        Body ->
            try json:decode(Body) of
                M when is_map(M) -> {ok, maps:merge(M, PathParams)};
                _ -> {error, beamai_a2a_errors:new(invalid_params, <<"request body must be a JSON object">>)}
            catch
                _:_ -> {error, beamai_a2a_errors:new(parse_error, <<"request body is not valid JSON">>)}
            end
    end.

rest_reply(Status, Extra, Body, Opts) ->
    {reply, Status, maps:merge(base_headers(Opts, ?A2A_JSON), Extra), beamai_utils:encode_json(Body)}.

rest_error(Err, Extra, Opts) ->
    rest_reply(beamai_a2a_errors:http_status(Err), Extra, beamai_a2a_errors:http_body(Err), Opts).

%%====================================================================
%% 预检：版本 → 扩展 → 认证 / 限流
%%====================================================================

preflight(Req, Opts) ->
    Config = beamai_a2a_server:config(maps:get(server, Opts)),
    case negotiate_version(Req, Config) of
        {ok, Version} ->
            case negotiate_extensions(Req, Config) of
                {ok, Active} ->
                    ExtHeaders = case Active of
                        [] -> #{};
                        _ -> #{<<"a2a-extensions">> => iolist_to_binary(lists:join(<<", ">>, Active))}
                    end,
                    case beamai_a2a_middleware:check(maps:get(headers, Req, [])) of
                        {ok, Principal, RateInfo} ->
                            Ctx = Principal#{extensions => Active, version => Version},
                            {ok, Ctx, maps:merge(ExtHeaders, build_rate_limit_headers(RateInfo))};
                        {error, Err, RateInfo} ->
                            {error, Err, build_rate_limit_headers(RateInfo)}
                    end;
                {error, Err} ->
                    {error, Err, #{}}
            end;
        {error, Err} ->
            {error, Err, #{}}
    end.

negotiate_version(Req, Config) ->
    Requested = case header(Req, <<"a2a-version">>) of
        undefined -> query(Req, <<"A2A-Version">>);
        V -> V
    end,
    Version = case Requested of
        undefined -> default_version(Config);
        <<>> -> default_version(Config);
        V1 -> string:trim(V1)
    end,
    Supported = maps:get(supported_versions, Config),
    case lists:member(Version, Supported) of
        true ->
            {ok, Version};
        false ->
            {error, beamai_a2a_errors:new(version_not_supported,
                                          <<"A2A protocol version ", Version/binary, " is not supported">>,
                                          #{requestedVersion => Version,
                                            supportedVersions => Supported})}
    end.

%% 规范 §3.6.2：缺省或空值按 0.3 处理；宿主可用 default_version 放宽
default_version(Config) ->
    case maps:get(default_version, Config) of
        undefined -> <<"0.3">>;
        V -> V
    end.

negotiate_extensions(Req, Config) ->
    Requested = case header(Req, <<"a2a-extensions">>) of
        undefined -> [];
        V -> [string:trim(E) || E <- binary:split(V, <<",">>, [global]), string:trim(E) =/= <<>>]
    end,
    Card = maps:get(card, Config),
    Declared = [U || #{<<"uri">> := U} <- maps:get(<<"extensions">>, maps:get(<<"capabilities">>, Card), [])],
    case [R || R <- maps:get(required_extensions, Config), not lists:member(R, Requested)] of
        [] ->
            {ok, [E || E <- Requested, lists:member(E, Declared)]};
        Missing ->
            {error, beamai_a2a_errors:new(extension_support_required,
                                          <<"the agent requires extensions the client did not declare">>,
                                          #{requiredExtensions => Missing})}
    end.

%%====================================================================
%% 内部
%%====================================================================

sse_response(Binding, Id, Stream, Extra, Opts) ->
    Headers = maps:merge((base_headers(Opts, <<"text/event-stream">>))#{
        <<"cache-control">> => <<"no-cache">>
    }, Extra),
    {stream, 200, Headers, #{inner => Stream, binding => Binding, rpc_id => Id,
                             keepalive => maps:get(keepalive, Opts, ?DEFAULT_KEEPALIVE)}}.

base_headers(Opts, ContentType) ->
    H = #{<<"content-type">> => ContentType},
    case maps:get(cors, Opts, true) of
        true -> H#{<<"access-control-allow-origin">> => <<"*">>,
                   <<"access-control-expose-headers">> => <<"a2a-extensions, etag">>};
        false -> H
    end.

header(Req, Name) ->
    case [V || {K, V} <- maps:get(headers, Req, []), string:lowercase(K) =:= Name] of
        [V | _] -> V;
        [] -> undefined
    end.

query(Req, Name) ->
    case lists:keyfind(Name, 1, maps:get(query, Req, [])) of
        {_, V} when is_binary(V) -> V;
        _ -> undefined
    end.
