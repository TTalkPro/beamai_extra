%%%-------------------------------------------------------------------
%%% @doc MCP 2026 request-scoped log metadata tests.
%%%-------------------------------------------------------------------
-module(beamai_mcp_request_runtime_tests).

-include_lib("eunit/include/eunit.hrl").
-include("beamai_mcp.hrl").

request_runtime_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun log_filter_contract/1,
        fun invalid_level_is_invalid_params/1,
        fun tool_receives_request_filter/1,
        fun subscription_terminate_cleans_up/1
    ]}.

setup() ->
    application:ensure_all_started(beamai_mcp),
    Tools = [
        #mcp_tool{name = <<"ctx">>, description = <<"context">>,
                  input_schema = #{},
                  handler = fun(_Args, Ctx) ->
                    %% Keep only JSON-safe data in the tool result; the tuple
                    %% context value is intentionally projected to its level.
                    Filter = maps:get(log_filter, Ctx, opt_out),
                    Level = case Filter of
                        {opt_in, WarningLevel} -> WarningLevel;
                        _ -> <<"opt-out">>
                    end,
                    {ok, #{<<"logFilter">> => Level}}
                  end}
    ],
    {ok, Pid} = beamai_mcp_server:start_link(#{
        tools => Tools,
        server_info => #{<<"name">> => <<"runtime">>, <<"version">> => <<"1">>}
    }),
    {ok, Registry} = beamai_mcp_subscriptions:start_link(),
    {Pid, Registry}.

cleanup({Pid, Registry}) ->
    beamai_mcp_server:stop(Pid),
    catch gen_server:stop(Registry),
    ok.

log_filter_contract(_) ->
    fun() ->
        ?assertEqual({ok, opt_out}, beamai_mcp_protocol:log_filter(legacy)),
        Modern = element(2, beamai_mcp_protocol:request_context(
            request(1, #{}, <<"warning">>))),
        ?assertEqual({ok, {opt_in, <<"warning">>}},
                     beamai_mcp_protocol:log_filter(Modern)),
        Absent = element(2, beamai_mcp_protocol:request_context(
            request(2, #{}, undefined))),
        ?assertEqual({ok, opt_out}, beamai_mcp_protocol:log_filter(Absent)),
        ?assert(beamai_mcp_protocol:should_log({opt_in, <<"warning">>},
                                               <<"error">>)),
        ?assertNot(beamai_mcp_protocol:should_log({opt_in, <<"warning">>},
                                                  <<"info">>)),
        ?assertNot(beamai_mcp_protocol:should_log(opt_out, <<"error">>))
    end.

invalid_level_is_invalid_params({Pid, _Registry}) ->
    fun() ->
        {ok, Body} = beamai_mcp_server:handle_request(
            Pid, request(3, #{}, <<"not-a-level">>)),
        #{<<"error">> := Error} = decode(Body),
        ?assertEqual(-32602, maps:get(<<"code">>, Error))
    end.

tool_receives_request_filter({Pid, _Registry}) ->
    fun() ->
        {ok, Body} = beamai_mcp_server:handle_request(
            Pid, request(4, #{<<"name">> => <<"ctx">>, <<"arguments">> => #{}},
                         <<"warning">>)),
        #{<<"result">> := Result} = decode(Body),
        ?assertEqual(<<"warning">>,
                     maps:get(<<"logFilter">>, hd(maps:get(<<"content">>,
                                                           Result))))
    end.

subscription_terminate_cleans_up({Pid, Registry}) ->
    fun() ->
        _ = Pid,
        State = #modern_subscription_state{
            registry = Registry, subscription_id = <<"sub-cleanup">>},
        ok = beamai_mcp_subscriptions:subscribe(
            Registry, <<"sub-cleanup">>, self(),
            #{<<"toolsListChanged">> => true}),
        ?assertEqual(1, beamai_mcp_subscriptions:count(Registry)),
        beamai_mcp_cowboy_handler:terminate(normal, req, State),
        ?assertEqual(0, beamai_mcp_subscriptions:count(Registry))
    end.

request(Id, Params, LogLevel) ->
    Meta = #{?MCP_META_PROTOCOL_VERSION => ?MCP_MODERN_PROTOCOL_VERSION,
             ?MCP_META_CLIENT_INFO => #{<<"name">> => <<"runtime">>}},
    Meta1 = case LogLevel of
        undefined -> Meta;
        Level -> Meta#{?MCP_META_LOG_LEVEL => Level}
    end,
    #{<<"jsonrpc">> => <<"2.0">>, <<"id">> => Id, <<"method">> => <<"tools/call">>,
      <<"params">> => Params#{<<"_meta">> => Meta1}}.

decode(Body) ->
    {ok, Map} = beamai_mcp_jsonrpc:decode(Body),
    Map.
