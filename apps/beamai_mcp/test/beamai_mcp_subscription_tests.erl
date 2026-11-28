%%%-------------------------------------------------------------------
%%% @doc MCP 2026 subscriptions/listen registry and live SSE tests.
%%%-------------------------------------------------------------------
-module(beamai_mcp_subscription_tests).

-include_lib("eunit/include/eunit.hrl").

-define(LISTENER, mcp_subscription_test_listener).

registry_test_() ->
    {setup, fun start_registry/0, fun stop_registry/1,
     {with, [fun registry_monitors_owner_and_filters/1]}}.

http_sse_test_() ->
    {setup, fun start_http/0, fun stop_http/1,
     {with, [fun listen_streams_publications_and_cleans_up/1]}}.

start_registry() ->
    application:ensure_all_started(beamai_mcp),
    {ok, Registry} = beamai_mcp_subscriptions:start_link(),
    Registry.

stop_registry(Registry) ->
    catch gen_server:stop(Registry),
    ok.

registry_monitors_owner_and_filters(Registry) ->
    Owner = self(),
    ok = beamai_mcp_subscriptions:subscribe(Registry, <<"sub-a">>, Owner,
        #{<<"toolsListChanged">> => true}),
    ?assertEqual(1, beamai_mcp_subscriptions:count(Registry)),
    beamai_mcp_subscriptions:publish_tool_changed(Registry),
    receive
        {subscription_event, Event} ->
            ?assertMatch({_, [#{data := _}]}, beamai_sse:parse(Event))
    after 1000 ->
        ct:fail(subscription_event_timeout)
    end,
    beamai_mcp_subscriptions:publish_prompt_changed(Registry),
    receive
        {subscription_event, _} -> ct:fail(unexpected_subscription_event)
    after 100 -> ok
    end,
    unlink(Owner),
    OwnerExit = spawn(fun() -> receive stop -> exit(normal) end end),
    ok = beamai_mcp_subscriptions:subscribe(Registry, <<"sub-exit">>,
                                            OwnerExit, #{}),
    wait_count(Registry, 2),
    OwnerExit ! stop,
    erlang:monitor(process, OwnerExit),
    wait_count(Registry, 1).

start_http() ->
    {ok, _} = application:ensure_all_started(cowboy),
    {ok, _} = application:ensure_all_started(gun),
    {ok, Registry} = beamai_mcp_subscriptions:start_link(),
    Config = #{
        protocol_mode => modern,
        server_info => #{<<"name">> => <<"subscription-http">>,
                         <<"version">> => <<"1">>},
        subscription_registry => Registry
    },
    Dispatch = cowboy_router:compile(
        [{'_', [{"/mcp", beamai_mcp_cowboy_handler, Config}]}]),
    {ok, _} = cowboy:start_clear(?LISTENER, [{port, 0}],
                                 #{env => #{dispatch => Dispatch}}),
    Port = ranch:get_port(?LISTENER),
    Url = unicode:characters_to_binary(
        io_lib:format("http://127.0.0.1:~p/mcp", [Port])),
    {Registry, Url}.

stop_http({Registry, _Url}) ->
    cowboy:stop_listener(?LISTENER),
    stop_registry(Registry),
    ok.

listen_streams_publications_and_cleans_up({Registry, Url}) ->
    {ok, Conn} = gun:open("127.0.0.1", port_from_url(Url),
                          #{protocols => [http]}),
    {ok, _} = gun:await_up(Conn, 2000),
    Stream = gun:post(Conn, <<"/mcp">>, subscription_headers(),
                      subscription_body()),
    receive
        {gun_response, Conn, Stream, nofin, 200, Headers} ->
            HeadersMap = maps:from_list(Headers),
            ?assertEqual(<<"text/event-stream">>,
                         maps:get(<<"content-type">>, HeadersMap));
        Other ->
            ?assertEqual(unexpected_gun_response, Other)
    after 2000 ->
        ct:fail(subscription_response_timeout)
    end,
    Initial = receive_data(Conn, Stream),
    {_, [#{data := DataBin}]} = beamai_sse:parse(Initial),
    Response = json:decode(DataBin),
    #{<<"result">> := #{<<"subscriptionId">> := _Id}} = Response,
    ?assertEqual(<<"complete">>,
                 maps:get(<<"resultType">>, maps:get(<<"result">>, Response))),
    ?assertEqual(1, beamai_mcp_subscriptions:count(Registry)),
    beamai_mcp_subscriptions:publish_tool_changed(Registry),
    NotificationEvent = receive_data(Conn, Stream),
    ?assertMatch({_, [#{data := _}]}, beamai_sse:parse(NotificationEvent)),
    gun:close(Conn),
    wait_count(Registry, 0).

receive_data(Conn, Stream) ->
    receive
        {gun_data, Conn, Stream, nofin, Data} -> Data;
        {gun_data, Conn, Stream, fin, Data} -> Data
    after 2000 ->
        ct:fail(stream_data_timeout)
    end.

subscription_headers() ->
    [
        {<<"content-type">>, <<"application/json">>},
        {<<"accept">>, <<"application/json, text/event-stream">>},
        {<<"mcp-protocol-version">>, <<"2026-07-28">>},
        {<<"mcp-method">>, <<"subscriptions/listen">>}
    ].

subscription_body() ->
    beamai_utils:encode_json(#{
        <<"jsonrpc">> => <<"2.0">>,
        <<"id">> => 9,
        <<"method">> => <<"subscriptions/listen">>,
        <<"params">> => #{
            <<"filter">> => #{<<"toolsListChanged">> => true},
            <<"_meta">> => #{
                <<"io.modelcontextprotocol/protocolVersion">> => <<"2026-07-28">>,
                <<"io.modelcontextprotocol/clientCapabilities">> =>
                    #{<<"toolsListChanged">> => true}
            }
        }
    }).

port_from_url(Url) ->
    [_, Rest] = binary:split(Url, <<"://">>),
    [Authority, _Path] = binary:split(Rest, <<"/">>),
    [_, Port] = binary:split(Authority, <<":">>),
    binary_to_integer(Port).

wait_count(Registry, Expected) ->
    wait_count(Registry, Expected, 20).

wait_count(_Registry, Expected, 0) ->
    ?assertEqual(Expected, beamai_mcp_subscriptions:count(_Registry));
wait_count(Registry, Expected, Attempts) ->
    case beamai_mcp_subscriptions:count(Registry) of
        Expected -> ok;
        _ ->
            timer:sleep(25),
            wait_count(Registry, Expected, Attempts - 1)
    end.
