%%%-------------------------------------------------------------------
%%% @doc 服务端推送：广播 hub（legacy 监听者）、legacy GET 推送流、SSE 会话流、
%%% 心跳、优雅收尾、listChanged 能力位。
%%%-------------------------------------------------------------------
-module(beamai_mcp_subscriptions_tests).

-include_lib("eunit/include/eunit.hrl").
-include("beamai_mcp.hrl").

-define(LEGACY_LISTENER, mcp_push_legacy_listener).
-define(MODERN_LISTENER, mcp_push_modern_listener).
-define(NOHUB_LISTENER, mcp_push_nohub_listener).

%%====================================================================
%% 广播 hub（registry 单元）
%%====================================================================

hub_test_() ->
    {setup, fun start_registry/0, fun stop_registry/1,
     {with, [fun legacy_listener_receives_everything/1,
             fun notify_counts_and_close_all/1]}}.

start_registry() ->
    {ok, _} = application:ensure_all_started(beamai_mcp),
    {ok, Registry} = beamai_mcp_subscriptions:start_link(),
    unlink(Registry),
    Registry.

stop_registry(Registry) ->
    catch gen_server:stop(Registry),
    ok.

legacy_listener_receives_everything(Registry) ->
    ok = beamai_mcp_subscriptions:subscribe_legacy(Registry, <<"legacy-a">>,
                                                   self()),
    ok = beamai_mcp_subscriptions:subscribe(Registry, <<"modern-a">>, self(),
        #{<<"toolsListChanged">> => true}),
    beamai_mcp_subscriptions:publish_prompt_changed(Registry),
    %% 只有 legacy 收到 prompts（modern 没订阅），事件类型是 message
    Event = receive_event(),
    {_, [#{event := <<"message">>, data := Data}]} = beamai_sse:parse(Event),
    ?assertMatch(#{<<"method">> := <<"notifications/prompts/list_changed">>},
                 json:decode(Data)),
    nothing_more(),
    beamai_mcp_subscriptions:publish_resource_updated(Registry, <<"file:///a">>),
    E2 = receive_event(),
    {_, [#{data := D2}]} = beamai_sse:parse(E2),
    ?assertMatch(#{<<"params">> := #{<<"uri">> := <<"file:///a">>}},
                 json:decode(D2)),
    nothing_more(),
    %% tools：两者都收；modern 仍是 notification 事件类型
    beamai_mcp_subscriptions:publish_tool_changed(Registry),
    Types = lists:sort([event_type(receive_event()), event_type(receive_event())]),
    ?assertEqual([<<"message">>, <<"notification">>], Types),
    ok = beamai_mcp_subscriptions:unsubscribe(Registry, <<"legacy-a">>),
    ok = beamai_mcp_subscriptions:unsubscribe(Registry, <<"modern-a">>),
    ?assertEqual(0, beamai_mcp_subscriptions:count(Registry)).

notify_counts_and_close_all(Registry) ->
    ok = beamai_mcp_subscriptions:subscribe_legacy(Registry, <<"l1">>, self()),
    ok = beamai_mcp_subscriptions:subscribe(Registry, <<"m1">>, self(),
        #{<<"promptsListChanged">> => true}),
    ?assertEqual(2, beamai_mcp_subscriptions:count(Registry)),
    ?assertEqual(1, beamai_mcp_subscriptions:notify(
        Registry, <<"notifications/tools/list_changed">>, #{})),
    _ = receive_event(),
    %% 不认识的方法谁都不收
    ?assertEqual(0, beamai_mcp_subscriptions:notify(
        Registry, <<"notifications/custom">>, #{})),
    ?assertEqual(2, beamai_mcp_subscriptions:close_all(Registry)),
    receive subscription_closed -> ok after 1000 -> ?assert(false) end,
    receive subscription_closed -> ok after 1000 -> ?assert(false) end,
    ?assertEqual(0, beamai_mcp_subscriptions:count(Registry)),
    %% registry 退出时同样通知开着的流
    {ok, R2} = beamai_mcp_subscriptions:start_link(),
    unlink(R2),
    ok = beamai_mcp_subscriptions:subscribe_legacy(R2, <<"l2">>, self()),
    gen_server:stop(R2),
    receive subscription_closed -> ok after 1000 -> ?assert(false) end.

%%====================================================================
%% listChanged 能力位
%%====================================================================

capabilities_test_() ->
    {setup, fun() -> application:ensure_all_started(beamai_mcp) end,
     fun(_) -> ok end,
     [fun list_changed_follows_push/0,
      fun add_capability_maps_atom_keys/0]}.

list_changed_follows_push() ->
    Tool = beamai_mcp_types:make_tool(<<"t">>, <<"t">>, #{},
                                      fun(_) -> {ok, <<"x">>} end),
    Prompt = beamai_mcp_types:make_prompt(<<"p">>, <<"p">>,
                                          fun(_) -> {ok, []} end),
    Hub = spawn(fun() -> receive stop -> ok end end),
    Base = #{tools => [Tool], prompts => [Prompt]},
    ?assertEqual(#{<<"tools">> => #{<<"listChanged">> => true},
                   <<"prompts">> => #{<<"listChanged">> => true}},
                 legacy_caps(Base#{subscription_registry => Hub})),
    ?assertEqual(#{<<"tools">> => #{<<"listChanged">> => true},
                   <<"prompts">> => #{<<"listChanged">> => true}},
                 modern_caps(Base#{subscription_registry => Hub})),
    ?assertEqual(#{<<"tools">> => #{}, <<"prompts">> => #{}}, legacy_caps(Base)),
    %% push => false 强制不报；push => true 无 hub 也报
    ?assertEqual(#{<<"tools">> => #{}, <<"prompts">> => #{}},
                 legacy_caps(Base#{subscription_registry => Hub, push => false})),
    ?assertEqual(#{<<"tools">> => #{<<"listChanged">> => true},
                   <<"prompts">> => #{<<"listChanged">> => true}},
                 legacy_caps(Base#{push => true})),
    %% 动态注册的原语同样带 listChanged
    {ok, Pid} = beamai_mcp_server:start_link(#{push => true}),
    ok = beamai_mcp_server:register_tool(Pid, Tool),
    ?assertEqual(#{<<"tools">> => #{<<"listChanged">> => true}},
                 caps_of(initialize(Pid))),
    beamai_mcp_server:stop(Pid),
    Hub ! stop.

add_capability_maps_atom_keys() ->
    Caps = beamai_mcp_types:server_capabilities_to_map(
        #mcp_server_capabilities{
            tools = #{list_changed => true},
            resources = #{subscribe => true, list_changed => false},
            prompts = #{<<"listChanged">> => true}}),
    ?assertEqual(#{<<"tools">> => #{<<"listChanged">> => true},
                   <<"resources">> => #{<<"subscribe">> => true},
                   <<"prompts">> => #{<<"listChanged">> => true}}, Caps).

legacy_caps(Config) ->
    {ok, Pid} = beamai_mcp_server:start_link(Config),
    try caps_of(initialize(Pid)) after beamai_mcp_server:stop(Pid) end.

modern_caps(Config) ->
    {ok, Pid} = beamai_mcp_server:start_link(Config),
    try
        {ok, Body} = beamai_mcp_server:handle_request(Pid, #{
            <<"jsonrpc">> => <<"2.0">>, <<"id">> => 1,
            <<"method">> => <<"server/discover">>,
            <<"params">> => #{<<"_meta">> =>
                #{?MCP_META_PROTOCOL_VERSION => <<"2026-07-28">>}}}),
        caps_of(Body)
    after
        beamai_mcp_server:stop(Pid)
    end.

initialize(Pid) ->
    {ok, Body} = beamai_mcp_server:handle_request(Pid, #{
        <<"jsonrpc">> => <<"2.0">>, <<"id">> => 1,
        <<"method">> => <<"initialize">>,
        <<"params">> => #{<<"protocolVersion">> => <<"2025-11-25">>,
                          <<"capabilities">> => #{},
                          <<"clientInfo">> => #{<<"name">> => <<"t">>}}}),
    Body.

caps_of(Body) ->
    #{<<"result">> := #{<<"capabilities">> := Caps}} = json:decode(Body),
    Caps.

%%====================================================================
%% HTTP：legacy GET 推送流、SSE 会话流、modern listen 心跳与收尾
%%====================================================================

http_push_test_() ->
    {setup, fun start_http/0, fun stop_http/1,
     {with, [fun legacy_get_rejections/1,
             fun legacy_get_stream_push_heartbeat_and_close/1,
             fun legacy_get_stream_with_session/1,
             fun sse_session_stream_receives_broadcast/1,
             fun modern_listen_heartbeat_and_graceful_close/1,
             fun stream_closes_when_hub_dies/1]}}.

start_http() ->
    {ok, _} = application:ensure_all_started(beamai_mcp),
    {ok, _} = application:ensure_all_started(cowboy),
    {ok, _} = application:ensure_all_started(gun),
    {ok, Registry} = beamai_mcp_subscriptions:start_link(),
    unlink(Registry),
    Tool = beamai_mcp_types:make_tool(<<"echo">>, <<"Echo">>, #{},
                                      fun(_) -> {ok, <<"ok">>} end),
    Legacy = #{protocol_mode => legacy, tools => [Tool],
               subscription_registry => Registry, heartbeat_ms => 150,
               server_info => #{<<"name">> => <<"push">>,
                                <<"version">> => <<"1">>}},
    LegacyPort = start_listener(?LEGACY_LISTENER, [
        {"/mcp", beamai_mcp_cowboy_handler, Legacy},
        {"/mcp/sse", beamai_mcp_cowboy_handler, Legacy#{mode => sse_init}},
        {"/mcp/sse/message", beamai_mcp_cowboy_handler,
         Legacy#{mode => sse_message}}]),
    Modern = #{protocol_mode => modern, subscription_registry => Registry,
               heartbeat_ms => 150, server_info => #{}},
    ModernPort = start_listener(?MODERN_LISTENER,
                                [{"/mcp", beamai_mcp_cowboy_handler, Modern}]),
    NoHubPort = start_listener(?NOHUB_LISTENER,
        [{"/mcp", beamai_mcp_cowboy_handler, #{protocol_mode => legacy}}]),
    #{registry => Registry, legacy => LegacyPort, modern => ModernPort,
      nohub => NoHubPort}.

stop_http(#{registry := Registry}) ->
    cowboy:stop_listener(?LEGACY_LISTENER),
    cowboy:stop_listener(?MODERN_LISTENER),
    cowboy:stop_listener(?NOHUB_LISTENER),
    catch gen_server:stop(Registry),
    ok.

legacy_get_rejections(#{legacy := Port, nohub := NoHub}) ->
    %% 不接受 SSE ⇒ 406；未知会话 ⇒ 404；没配 hub ⇒ 仍是 405
    {406, _} = get_status(Port, [{<<"accept">>, <<"application/json">>}]),
    {404, _} = get_status(Port, [{<<"accept">>, <<"text/event-stream">>},
                                 {<<"mcp-session-id">>, <<"mcp-unknown">>}]),
    {405, _} = get_status(NoHub, [{<<"accept">>, <<"text/event-stream">>}]),
    %% OPTIONS：有 hub 的 legacy 端点宣告 GET
    {204, Headers} = options_status(Port),
    ?assertMatch(<<"GET, ", _/binary>>,
                 proplists:get_value(<<"access-control-allow-methods">>,
                                     Headers)).

legacy_get_stream_push_heartbeat_and_close(#{legacy := Port,
                                             registry := Registry}) ->
    Before = beamai_mcp_subscriptions:count(Registry),
    {Conn, Stream} = open_get_stream(Port, []),
    wait_count(Registry, Before + 1),
    beamai_mcp_subscriptions:publish_tool_changed(Registry),
    Event = receive_until(Conn, Stream, <<"list_changed">>),
    ?assertNotEqual(nomatch, binary:match(Event, <<"event: message">>)),
    %% 心跳是 SSE 注释帧
    _ = receive_until(Conn, Stream, <<": heartbeat">>),
    %% close_all ⇒ 服务端写 fin，流优雅结束
    _ = beamai_mcp_subscriptions:close_all(Registry),
    receive_fin(Conn, Stream),
    wait_count(Registry, 0),
    gun:close(Conn).

legacy_get_stream_with_session(#{legacy := Port, registry := Registry}) ->
    SessionId = legacy_initialize(Port),
    {Conn, Stream} = open_get_stream(Port,
                                     [{<<"mcp-session-id">>, SessionId}]),
    wait_count(Registry, 1),
    beamai_mcp_subscriptions:publish_resource_list_changed(Registry),
    _ = receive_until(Conn, Stream, <<"resources/list_changed">>),
    %% 对端断开 ⇒ 监听者被摘掉
    gun:close(Conn),
    wait_count(Registry, 0).

sse_session_stream_receives_broadcast(#{legacy := Port, registry := Registry}) ->
    {ok, Conn} = gun:open("127.0.0.1", Port, #{protocols => [http]}),
    {ok, _} = gun:await_up(Conn, 2000),
    Stream = gun:get(Conn, <<"/mcp/sse">>,
                     [{<<"accept">>, <<"text/event-stream">>}]),
    {response, nofin, 200, _} = gun:await(Conn, Stream, 2000),
    _ = receive_until(Conn, Stream, <<"endpoint">>),
    wait_count(Registry, 1),
    beamai_mcp_subscriptions:publish_prompt_changed(Registry),
    Event = receive_until(Conn, Stream, <<"prompts/list_changed">>),
    ?assertNotEqual(nomatch, binary:match(Event, <<"event: message">>)),
    gun:close(Conn),
    wait_count(Registry, 0).

modern_listen_heartbeat_and_graceful_close(#{modern := Port,
                                             registry := Registry}) ->
    {ok, Conn} = gun:open("127.0.0.1", Port, #{protocols => [http]}),
    {ok, _} = gun:await_up(Conn, 2000),
    Stream = gun:post(Conn, <<"/mcp">>, listen_headers(), listen_body()),
    {response, nofin, 200, _} = gun:await(Conn, Stream, 2000),
    _ = receive_until(Conn, Stream, <<"subscriptionId">>),
    wait_count(Registry, 1),
    _ = receive_until(Conn, Stream, <<": heartbeat">>),
    ?assertEqual(1, beamai_mcp_subscriptions:close_all(Registry)),
    receive_fin(Conn, Stream),
    gun:close(Conn).

stream_closes_when_hub_dies(#{legacy := _Port}) ->
    %% 一个独立的 hub：被 kill（不走 terminate）时 loop 靠 monitor 收流
    {ok, Hub} = beamai_mcp_subscriptions:start_link(),
    unlink(Hub),
    Config = #{protocol_mode => legacy, subscription_registry => Hub,
               heartbeat_ms => infinity},
    Port = start_listener(mcp_push_kill_listener,
                          [{"/mcp", beamai_mcp_cowboy_handler, Config}]),
    try
        {Conn, Stream} = open_get_stream(Port, []),
        wait_count(Hub, 1),
        exit(Hub, kill),
        receive_fin(Conn, Stream),
        gun:close(Conn)
    after
        cowboy:stop_listener(mcp_push_kill_listener)
    end.

%%====================================================================
%% 辅助
%%====================================================================

start_listener(Name, Routes) ->
    Dispatch = cowboy_router:compile([{'_', Routes}]),
    {ok, _} = cowboy:start_clear(Name, [{port, 0}],
                                 #{env => #{dispatch => Dispatch}}),
    ranch:get_port(Name).

open_get_stream(Port, Extra) ->
    {ok, Conn} = gun:open("127.0.0.1", Port, #{protocols => [http]}),
    {ok, _} = gun:await_up(Conn, 2000),
    Stream = gun:get(Conn, <<"/mcp">>,
                     [{<<"accept">>, <<"text/event-stream">>} | Extra]),
    {response, nofin, 200, Headers} = gun:await(Conn, Stream, 2000),
    ?assertEqual(<<"text/event-stream">>,
                 proplists:get_value(<<"content-type">>, Headers)),
    {Conn, Stream}.

get_status(Port, Headers) ->
    {ok, Conn} = gun:open("127.0.0.1", Port, #{protocols => [http]}),
    {ok, _} = gun:await_up(Conn, 2000),
    Stream = gun:get(Conn, <<"/mcp">>, Headers),
    Result = case gun:await(Conn, Stream, 2000) of
        {response, _, Status, RespHeaders} -> {Status, RespHeaders}
    end,
    gun:close(Conn),
    Result.

options_status(Port) ->
    {ok, Conn} = gun:open("127.0.0.1", Port, #{protocols => [http]}),
    {ok, _} = gun:await_up(Conn, 2000),
    Stream = gun:options(Conn, <<"/mcp">>, []),
    {response, _, Status, Headers} = gun:await(Conn, Stream, 2000),
    gun:close(Conn),
    {Status, Headers}.

legacy_initialize(Port) ->
    Url = lists:flatten(io_lib:format("http://127.0.0.1:~p/mcp", [Port])),
    Body = beamai_utils:encode_json(#{
        <<"jsonrpc">> => <<"2.0">>, <<"id">> => 1,
        <<"method">> => <<"initialize">>,
        <<"params">> => #{<<"protocolVersion">> => <<"2025-11-25">>,
                          <<"capabilities">> => #{},
                          <<"clientInfo">> => #{<<"name">> => <<"t">>}}}),
    {ok, _} = application:ensure_all_started(inets),
    {ok, {{_, 200, _}, Headers, _}} =
        httpc:request(post, {Url, [], "application/json", Body}, [],
                      [{body_format, binary}]),
    list_to_binary(proplists:get_value("mcp-session-id", Headers)).

listen_headers() ->
    [{<<"content-type">>, <<"application/json">>},
     {<<"accept">>, <<"application/json, text/event-stream">>},
     {<<"mcp-protocol-version">>, <<"2026-07-28">>},
     {<<"mcp-method">>, <<"subscriptions/listen">>}].

listen_body() ->
    beamai_utils:encode_json(#{
        <<"jsonrpc">> => <<"2.0">>, <<"id">> => 7,
        <<"method">> => <<"subscriptions/listen">>,
        <<"params">> => #{
            <<"filter">> => #{<<"toolsListChanged">> => true},
            <<"_meta">> => #{
                ?MCP_META_PROTOCOL_VERSION => <<"2026-07-28">>,
                ?MCP_META_CLIENT_CAPABILITIES =>
                    #{<<"toolsListChanged">> => true}}}}).

%% 收数据直到出现 Needle（心跳帧与事件可能分块到达）
receive_until(Conn, Stream, Needle) ->
    receive_until(Conn, Stream, Needle, <<>>).

receive_until(Conn, Stream, Needle, Acc) ->
    receive
        {gun_data, Conn, Stream, nofin, Data} ->
            Acc1 = <<Acc/binary, Data/binary>>,
            case binary:match(Acc1, Needle) of
                nomatch -> receive_until(Conn, Stream, Needle, Acc1);
                _ -> Acc1
            end;
        {gun_data, Conn, Stream, fin, _Data} ->
            ?assertEqual({needle, Needle}, stream_finished)
    after 3000 ->
        ?assertEqual({needle, Needle}, timeout)
    end.

receive_fin(Conn, Stream) ->
    receive
        {gun_data, Conn, Stream, fin, _} -> ok;
        {gun_data, Conn, Stream, nofin, _} -> receive_fin(Conn, Stream)
    after 3000 ->
        ?assertEqual(fin, timeout)
    end.

receive_event() ->
    receive {subscription_event, Event} -> Event
    after 1000 -> ?assertEqual(subscription_event, timeout)
    end.

nothing_more() ->
    receive {subscription_event, E} -> ?assertEqual(no_event, E)
    after 100 -> ok
    end.

event_type(Event) ->
    {_, [#{event := Type}]} = beamai_sse:parse(Event),
    Type.

wait_count(Registry, Expected) ->
    wait_count(Registry, Expected, 40).

wait_count(Registry, Expected, 0) ->
    ?assertEqual(Expected, beamai_mcp_subscriptions:count(Registry));
wait_count(Registry, Expected, N) ->
    case beamai_mcp_subscriptions:count(Registry) of
        Expected -> ok;
        _ -> timer:sleep(25), wait_count(Registry, Expected, N - 1)
    end.
