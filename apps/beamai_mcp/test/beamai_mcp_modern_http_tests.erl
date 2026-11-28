%%%-------------------------------------------------------------------
%%% @doc MCP 2026-07-28 stateless Streamable HTTP end-to-end tests.
%%%-------------------------------------------------------------------
-module(beamai_mcp_modern_http_tests).

-include_lib("eunit/include/eunit.hrl").
-include("beamai_mcp.hrl").

-define(LISTENER, mcp_modern_test_listener).

modern_http_test_() ->
    {setup, fun setup/0, fun cleanup/1, {with, [
        fun discovery_round_trip/1,
        fun tools_call_round_trip/1,
        fun param_header_round_trip/1,
        fun unicode_param_header_round_trip/1,
        fun param_header_errors/1,
        fun client_completes_mrtr/1,
        fun header_errors/1,
        fun removed_http_surfaces/1,
        fun notification_is_202/1
    ]}}.

setup() ->
    application:ensure_all_started(beamai_mcp),
    application:ensure_all_started(cowboy),
    application:ensure_all_started(inets),
    Tool = beamai_mcp_types:make_tool(
        <<"echo">>, <<"Echo">>,
        #{type => object, properties => #{text => #{type => string}}},
        fun(#{<<"text">> := Text}) -> {ok, Text} end),
    MrtrHandler = fun
        (#{<<"stage">> := <<"start">>}, Ctx) ->
            case maps:get(input_responses, Ctx, #{}) of
                #{<<"approval">> := <<"yes">>} -> {ok, <<"approved">>};
                _ -> {input_required, #{<<"approval">> => #{}},
                      #{<<"run">> => <<"7">>}}
            end
    end,
    MrtrTool = #mcp_tool{name = <<"workflow">>, description = <<"MRTR">>,
                         input_schema = #{}, handler = MrtrHandler},
    ParamTool = beamai_mcp_types:make_tool(
        <<"header-echo">>, <<"Header echo">>,
        #{
            <<"type">> => <<"object">>,
            <<"properties">> => #{
                <<"tenant">> => #{
                    <<"type">> => <<"string">>,
                    <<"x-mcp-header">> => <<"Tenant">>},
                <<"count">> => #{
                    <<"type">> => <<"integer">>,
                    <<"x-mcp-header">> => <<"Count">>}
            }
        },
        fun(#{<<"tenant">> := Tenant, <<"count">> := Count}) ->
            {ok, unicode:characters_to_binary(
                    io_lib:format("tenant=~ts count=~p", [Tenant, Count]))}
        end),
    InvalidSchemaTool = beamai_mcp_types:make_tool(
        <<"bad-header-schema">>, <<"Bad schema">>,
        #{<<"type">> => <<"object">>,
          <<"properties">> => #{<<"value">> => #{
              <<"type">> => <<"number">>,
              <<"x-mcp-header">> => <<"Value">>}}},
        fun(_) -> {ok, <<"never">>} end),
    Config = #{
        tools => [Tool, MrtrTool, ParamTool, InvalidSchemaTool],
        request_state_key => <<"modern-http-key">>,
        server_info => #{<<"name">> => <<"modern-http">>, <<"version">> => <<"1">>}
    },
    Dispatch = cowboy_router:compile(
        [{'_', [{"/mcp", beamai_mcp_cowboy_handler, Config}]}]),
    {ok, _} = cowboy:start_clear(?LISTENER, [{port, 0}],
                                 #{env => #{dispatch => Dispatch}}),
    Port = ranch:get_port(?LISTENER),
    unicode:characters_to_binary(
        io_lib:format("http://127.0.0.1:~p/mcp", [Port])).

cleanup(_Url) ->
    cowboy:stop_listener(?LISTENER),
    ok.

discovery_round_trip(Url) ->
    {200, Headers, Body} = post(Url, good_headers(<<"server/discover">>, undefined),
                                modern_body(1, <<"server/discover">>, #{})),
    ?assertNot(proplists:is_defined("mcp-session-id", Headers)),
    #{<<"result">> := Result} = json:decode(Body),
    ?assertEqual(<<"complete">>, maps:get(<<"resultType">>, Result)),
    ?assertEqual([<<"2026-07-28">>], maps:get(<<"supportedVersions">>, Result)),
    ?assertEqual(<<"modern-http">>,
                 maps:get(<<"name">>, maps:get(?MCP_META_SERVER_INFO,
                                               maps:get(<<"_meta">>, Result)))).

tools_call_round_trip(Url) ->
    Params = #{<<"name">> => <<"echo">>, <<"arguments">> => #{<<"text">> => <<"ok">>}},
    {200, _, Body} = post(Url, good_headers(<<"tools/call">>, <<"echo">>),
                          modern_body(2, <<"tools/call">>, Params)),
    #{<<"result">> := Result} = json:decode(Body),
    ?assertEqual(false, maps:get(<<"isError">>, Result)),
    ?assertMatch([#{<<"text">> := <<"ok">>}], maps:get(<<"content">>, Result)).

param_header_round_trip(Url) ->
    Params = #{
        <<"name">> => <<"header-echo">>,
        <<"arguments">> => #{<<"tenant">> => <<"acme">>, <<"count">> => 42}
    },
    Headers = good_headers(<<"tools/call">>, <<"header-echo">>) ++
              string_headers([
                  {<<"Mcp-Param-Tenant">>, <<"acme">>},
                  {<<"Mcp-Param-Count">>, <<"42">>}
              ]),
    {200, _, Body} = post(Url, Headers,
                          modern_body(21, <<"tools/call">>, Params)),
    #{<<"result">> := Result} = json:decode(Body),
    ?assertMatch([#{<<"text">> := <<"tenant=acme count=42">>}],
                 maps:get(<<"content">>, Result)).

unicode_param_header_round_trip(Url) ->
    Tenant = <<"中文"/utf8>>,
    Params = #{
        <<"name">> => <<"header-echo">>,
        <<"arguments">> => #{<<"tenant">> => Tenant, <<"count">> => 7}
    },
    Headers = good_headers(<<"tools/call">>, <<"header-echo">>) ++
              string_headers([
                  {<<"Mcp-Param-Tenant">>, <<"=?base64?5Lit5paH?=">>},
                  {<<"Mcp-Param-Count">>, <<"7">>}
              ]),
    {200, _, Body} = post(Url, Headers,
                          modern_body(22, <<"tools/call">>, Params)),
    #{<<"result">> := Result} = json:decode(Body),
    Expected = <<"tenant=", Tenant/binary, " count=7">>,
    ?assertMatch([#{<<"text">> := Expected}], maps:get(<<"content">>, Result)).

param_header_errors(Url) ->
    Args = #{<<"tenant">> => <<"acme">>, <<"count">> => 42},
    Params = #{<<"name">> => <<"header-echo">>, <<"arguments">> => Args},
    Missing = good_headers(<<"tools/call">>, <<"header-echo">>),
    {400, _, MissingBody} = post(Url, Missing,
        modern_body(23, <<"tools/call">>, Params)),
    ?assertMatch(#{<<"error">> := #{<<"code">> := -32020,
                                    <<"data">> := #{
                                        <<"mismatch">> := #{
                                            <<"kind">> := <<"missing">>}}}},
                 json:decode(MissingBody)),

    Mismatch = Missing ++ string_headers([
        {<<"Mcp-Param-Tenant">>, <<"other">>},
        {<<"Mcp-Param-Count">>, <<"42">>}
    ]),
    {400, _, MismatchBody} = post(Url, Mismatch,
        modern_body(24, <<"tools/call">>, Params)),
    ?assertMatch(#{<<"error">> := #{<<"code">> := -32020,
                                    <<"data">> := #{
                                        <<"mismatch">> := #{
                                            <<"kind">> := <<"mismatch">>}}}},
                 json:decode(MismatchBody)),

    BadEncoding = Missing ++ string_headers([
        {<<"Mcp-Param-Tenant">>, <<"=?base64?**?=">>},
        {<<"Mcp-Param-Count">>, <<"42">>}
    ]),
    {400, _, BadBody} = post(Url, BadEncoding,
        modern_body(25, <<"tools/call">>, Params)),
    ?assertMatch(#{<<"error">> := #{<<"code">> := -32020,
                                    <<"data">> := #{
                                        <<"mismatch">> := #{
                                            <<"kind">> :=
                                                <<"invalid_encoding">>}}}},
                 json:decode(BadBody)),

    InvalidParams = #{
        <<"name">> => <<"bad-header-schema">>,
        <<"arguments">> => #{<<"value">> => 1}
    },
    {400, _, InvalidBody} = post(
        Url, good_headers(<<"tools/call">>, <<"bad-header-schema">>),
        modern_body(26, <<"tools/call">>, InvalidParams)),
    ?assertMatch(#{<<"error">> := #{<<"code">> := -32602}},
                 json:decode(InvalidBody)).

client_completes_mrtr(Url) ->
    {ok, Pid} = beamai_mcp_client:start_link(#{
        transport => http,
        url => Url,
        timeout => 5000,
        init_timeout => 5000,
        input_required_handler => fun(_) -> {ok, #{<<"approval">> => <<"yes">>}} end
    }),
    try
        ok = beamai_mcp_client:await_connected(Pid, 5000),
        {ok, #{<<"content">> := [#{<<"text">> := <<"approved">>}]}} =
            beamai_mcp_client:call_tool(Pid, <<"workflow">>,
                                        #{<<"stage">> => <<"start">>}, 5000)
    after
        beamai_mcp_client:stop(Pid)
    end.

header_errors(Url) ->
    Params = #{<<"name">> => <<"echo">>, <<"arguments">> => #{<<"text">> => <<"x">>}},
    Body = modern_body(3, <<"tools/call">>, Params),
    BadCases = [
        {[], {3, -32020}},
        {[{<<"mcp-protocol-version">>, <<"2026-07-28">>}], {3, -32020}},
        {[{<<"mcp-protocol-version">>, <<"2026-07-28">>},
          {<<"mcp-method">>, <<"tools/list">>}], {3, -32020}},
        {[{<<"mcp-protocol-version">>, <<"2026-07-28">>},
          {<<"mcp-method">>, <<"tools/call">>}], {3, -32020}},
        {[{<<"mcp-protocol-version">>, <<"2000-01-01">>},
          {<<"mcp-method">>, <<"tools/call">>}], {3, -32022}}
    ],
    lists:foreach(fun({Headers, {Id, Code}}) ->
        {400, _, ErrorBody} = post(Url, Headers, Body),
        Decoded = json:decode(ErrorBody),
        #{<<"error">> := Error} = Decoded,
        ?assertEqual(Code, maps:get(<<"code">>, Error)),
        ?assertEqual(Id, maps:get(<<"id">>, Decoded))
    end, BadCases).

removed_http_surfaces(Url) ->
    {ok, {{_, 405, _}, _, _}} =
        httpc:request(get, {Url, []}, [], [{body_format, binary}]),
    {ok, {{_, 405, _}, _, _}} =
        httpc:request(delete, {Url, []}, [], [{body_format, binary}]).

notification_is_202(Url) ->
    Notification = beamai_mcp_jsonrpc:encode_notification(
        <<"tools/call">>, #{<<"name">> => <<"echo">>,
                            <<"arguments">> => #{<<"text">> => <<"fire">>}}),
    {202, _, <<>>} = post(Url, good_headers(<<"tools/call">>, <<"echo">>),
                          Notification).

good_headers(Method, Name) ->
    Base0 = [
        {<<"mcp-protocol-version">>, <<"2026-07-28">>},
        {<<"mcp-method">>, Method}
    ],
    Base = case Name of
        undefined -> Base0;
        _ -> Base0 ++ [{<<"mcp-name">>, Name}]
    end,
    lists:map(fun({K, V}) ->
        {binary_to_list(K), binary_to_list(V)}
    end, Base).

string_headers(Headers) ->
    lists:map(fun({K, V}) ->
        {binary_to_list(K), binary_to_list(V)}
    end, Headers).

modern_body(Id, Method, Params) ->
    beamai_utils:encode_json(#{
        <<"jsonrpc">> => <<"2.0">>, <<"id">> => Id, <<"method">> => Method,
        <<"params">> => Params#{<<"_meta">> =>
            #{?MCP_META_PROTOCOL_VERSION => <<"2026-07-28">>,
              ?MCP_META_CLIENT_INFO => #{<<"name">> => <<"e2e">>}}}
    }).

post(Url, Headers, Body) ->
    Headers1 = lists:map(
        fun({K, V}) -> {to_list(K), to_list(V)} end, Headers),
    {ok, {{_, Status, _}, RespHeaders, RespBody}} =
        httpc:request(post, {Url, Headers1, "application/json", Body},
                      [], [{body_format, binary}]),
    {Status, RespHeaders, RespBody}.

to_list(Value) when is_binary(Value) -> binary_to_list(Value);
to_list(Value) -> Value.
