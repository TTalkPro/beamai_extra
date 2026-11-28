%%%-------------------------------------------------------------------
%%% @doc MCP 2026 Multi Round-Trip Request server and codec tests.
%%%-------------------------------------------------------------------
-module(beamai_mcp_mrtr_tests).

-include_lib("eunit/include/eunit.hrl").
-include("beamai_mcp.hrl").

mrtr_test_() ->
    {setup, fun setup/0, fun cleanup/1, {with, [
        fun signed_state_codec/1,
        fun two_round_tool_call/1,
        fun tampered_state/1,
        fun mrtr_requires_key/1,
        fun legacy_one_argument_contract/1
    ]}}.

setup() ->
    application:ensure_all_started(beamai_mcp),
    Handler = fun
        (#{<<"stage">> := <<"first">>}, Ctx) ->
            case maps:get(input_responses, Ctx, #{}) of
                #{<<"approval">> := <<"yes">>} ->
                    State = maps:get(request_state, Ctx),
                    {ok, <<"completed-", (maps:get(<<"run">>, State))/binary>>};
                _ ->
                    {input_required,
                     #{<<"approval">> => #{<<"type">> => <<"elicitation">>}},
                     #{<<"run">> => <<"42">>}}
            end
    end,
    Tool = #mcp_tool{name = <<"workflow">>, description = <<"MRTR">>,
                     input_schema = #{}, handler = Handler},
    LegacyTool = #mcp_tool{name = <<"legacy">>, description = <<"legacy">>,
                           input_schema = #{},
                           handler = fun(Args) ->
                               {ok, maps:get(<<"stage">>, Args, <<"legacy">>)}
                           end},
    Config = #{
        tools => [Tool, LegacyTool],
        request_state_key => <<"test-signing-key">>,
        request_state_ttl => 60000,
        server_info => #{<<"name">> => <<"mrtr">>, <<"version">> => <<"1">>}
    },
    {ok, Pid} = beamai_mcp_server:start_link(Config),
    {Pid, Config}.

cleanup({Pid, _Config}) ->
    beamai_mcp_server:stop(Pid).

signed_state_codec(_) ->
    {"signed MRTR state is authenticated and bounded", fun() ->
        {ok, Token} = beamai_mcp_request_state:encode(
            #{<<"answer">> => 42}, <<"key">>, 1000),
        {ok, #{<<"answer">> := 42}} =
            beamai_mcp_request_state:verify(Token, <<"key">>, 0),
        Tampered = flip_first_token_byte(Token),
        ?assertMatch({error, _},
                     beamai_mcp_request_state:verify(Tampered, <<"key">>)),
        ?assertMatch({error, _},
                     beamai_mcp_request_state:verify(Token, <<"wrong">>)),
        timer:sleep(1100),
        ?assertEqual({error, expired},
                     beamai_mcp_request_state:verify(Token, <<"key">>, 0)),
        ?assertEqual({error, bad_key},
                     beamai_mcp_request_state:encode(#{}, <<>>, 1000))
    end}.

two_round_tool_call({_Pid, _Config}) ->
    {"tool call can pause for input and retry the original request", fun(Pid) ->
        First = modern_call(1, #{<<"stage">> => <<"first">>}),
        {ok, Body1} = beamai_mcp_server:handle_request(Pid, First),
        #{<<"result">> := Result1} = decode(Body1),
        ?assertEqual(<<"input_required">>,
                     maps:get(<<"resultType">>, Result1)),
        ?assert(maps:is_key(<<"approval">>,
                            maps:get(<<"inputRequests">>, Result1))),
        Token = maps:get(<<"requestState">>, Result1),

        Params = #{<<"stage">> => <<"first">>,
                   <<"inputResponses">> => #{<<"approval">> => <<"yes">>},
                   <<"requestState">> => Token},
        {ok, Body2} = beamai_mcp_server:handle_request(
            Pid, modern_call(2, Params)),
        #{<<"result">> := Result2} = decode(Body2),
        ?assertEqual(<<"completed-42">>, tool_text(Result2))
    end}.

tampered_state({_Pid, _Config}) ->
    {"tampered request state is rejected before handlers run", fun(Pid) ->
        {ok, Body1} = beamai_mcp_server:handle_request(
            Pid, modern_call(1, #{<<"stage">> => <<"first">>})),
        #{<<"result">> := #{<<"requestState">> := Token}} = decode(Body1),
        Params = #{<<"stage">> => <<"first">>,
                   <<"inputResponses">> => #{<<"approval">> => <<"yes">>},
                   <<"requestState">> => flip_first_token_byte(Token)},
        {ok, Body2} = beamai_mcp_server:handle_request(
            Pid, modern_call(2, Params)),
        #{<<"error">> := Error} = decode(Body2),
        ?assertEqual(-32602, maps:get(<<"code">>, Error))
    end}.

mrtr_requires_key(_Setup) ->
    {"a stateless server without a signing key refuses stateful MRTR", fun() ->
        Handler = fun(_, _) -> {input_required, #{}, #{}} end,
        Tool = #mcp_tool{name = <<"pause">>, description = <<"pause">>,
                         input_schema = #{}, handler = Handler},
        Config = #{tools => [Tool], server_info => #{}},
        {ok, Pid1} = beamai_mcp_server:start_link(Config),
        try
            {ok, Body} = beamai_mcp_server:handle_request(
                Pid1, modern_call(1, #{<<"name">> => <<"pause">>})),
            #{<<"error">> := Error} = decode(Body),
            ?assertEqual(-32602, maps:get(<<"code">>, Error))
        after
            beamai_mcp_server:stop(Pid1)
        end,
        ok
    end}.

legacy_one_argument_contract({_Pid, _Config}) ->
    {"legacy initialize path keeps one-argument handlers unchanged", fun(Pid) ->
        initialize(Pid),
        {ok, Body} = beamai_mcp_server:handle_request(
        Pid, legacy_call(2, #{<<"stage">> => <<"legacy">>})),
        #{<<"result">> := Result} = decode(Body),
        ?assertEqual(<<"legacy">>, tool_text(Result)),
        ?assertNot(maps:is_key(<<"resultType">>, Result))
    end}.

modern_call(Id, Extra) ->
    Params = maps:merge(#{
        <<"name">> => <<"workflow">>,
        <<"arguments">> => #{<<"stage">> => <<"first">>}
    }, Extra),
    #{
        <<"jsonrpc">> => <<"2.0">>, <<"id">> => Id,
        <<"method">> => <<"tools/call">>, <<"params">> =>
            Params#{<<"_meta">> =>
                #{?MCP_META_PROTOCOL_VERSION => <<"2026-07-28">>}}
    }.

legacy_call(Id, Arguments) ->
    #{<<"jsonrpc">> => <<"2.0">>, <<"id">> => Id,
      <<"method">> => <<"tools/call">>,
      <<"params">> => #{<<"name">> => <<"legacy">>,
                        <<"arguments">> => Arguments}}.

flip_first_token_byte(Token) ->
    <<C/utf8, Rest/binary>> = Token,
    Changed = if C =:= $0 -> $1; true -> $0 end,
    <<Changed/utf8, Rest/binary>>.

tool_text(#{<<"content">> := [Content]}) ->
    maps:get(<<"text">>, Content).

decode(Body) ->
    {ok, Map} = beamai_mcp_jsonrpc:decode(Body),
    Map.

initialize(Pid) ->
    {ok, _} = beamai_mcp_server:handle_request(Pid, #{
        <<"jsonrpc">> => <<"2.0">>, <<"id">> => 1,
        <<"method">> => <<"initialize">>, <<"params">> =>
            #{<<"protocolVersion">> => <<"2025-11-25">>,
              <<"capabilities">> => #{},
              <<"clientInfo">> => #{<<"name">> => <<"legacy">>}}}),
    ok.
