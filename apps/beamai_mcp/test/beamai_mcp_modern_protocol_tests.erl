%%%-------------------------------------------------------------------
%%% @doc MCP 2026-07-28 modern envelope, discovery, cache, and ordering tests.
%%%-------------------------------------------------------------------
-module(beamai_mcp_modern_protocol_tests).

-include_lib("eunit/include/eunit.hrl").
-include("beamai_mcp.hrl").

modern_protocol_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun request_context_cases/1,
        fun envelope_helpers/1,
        fun header_validation/1,
        fun modern_discovery/1,
        fun modern_works_without_initialize/1,
        fun modern_removes_legacy_methods/1,
        fun unsupported_modern_version/1,
        fun cacheable_methods/1,
        fun deterministic_lists/1,
        fun resource_error_era/1,
        fun legacy_compatibility/1
    ]}.

setup() ->
    application:ensure_all_started(beamai_mcp),
    Tools = [
        make_tool(<<"zeta">>), make_tool(<<"alpha">>), make_tool(<<"mid">>)
    ],
    Resources = [
        #mcp_resource{uri = <<"mem://z">>, name = <<"z">>,
                      handler = fun() -> {ok, <<"z">>} end},
        #mcp_resource{uri = <<"mem://a">>, name = <<"a">>,
                      handler = fun() -> {ok, <<"a">>} end}
    ],
    Prompts = [
        #mcp_prompt{name = <<"p-b">>, handler = fun(_) -> {ok, []} end},
        #mcp_prompt{name = <<"p-a">>, handler = fun(_) -> {ok, []} end}
    ],
    Config = #{
        tools => Tools,
        resources => Resources,
        prompts => Prompts,
        server_info => #{<<"name">> => <<"modern-test">>, <<"version">> => <<"2">>},
        cache_policy => #{tools_list => {60000, public}}
    },
    {ok, Pid} = beamai_mcp_server:start_link(Config),
    Pid.

cleanup(Pid) ->
    beamai_mcp_server:stop(Pid).

make_tool(Name) ->
    #mcp_tool{name = Name, description = Name, input_schema = #{},
              handler = fun(_) -> {ok, Name} end}.

request_context_cases(_Pid) ->
    {"request envelope classification", fun() ->
        ?assertEqual({ok, legacy}, beamai_mcp_protocol:request_context(
            #{<<"params">> => #{}})),
        ?assertEqual({ok, legacy}, beamai_mcp_protocol:request_context(
            #{})),
        ?assertMatch({ok, #{protocol_version := ?MCP_MODERN_PROTOCOL_VERSION}},
                     beamai_mcp_protocol:request_context(modern_request(1, <<"x">>, #{}))),
        ?assertMatch({error, unsupported_protocol_version, <<"2000-01-01">>},
                     beamai_mcp_protocol:request_context(
                         modern_request(1, <<"x">>, #{}, <<"2000-01-01">>))),
        ?assertEqual({error, invalid_envelope},
                     beamai_mcp_protocol:request_context(
                         #{<<"params">> => #{<<"_meta">> =>
                            #{?MCP_META_PROTOCOL_VERSION => 17}}}))
    end}.

envelope_helpers(_Pid) ->
    {"modern envelope helpers", fun() ->
        Info = #{<<"name">> => <<"s">>},
        Complete = beamai_mcp_protocol:complete_result(#{}, Info, 9),
        ?assertEqual(<<"complete">>, maps:get(<<"resultType">>, Complete)),
        ?assertEqual(Info, maps:get(?MCP_META_SERVER_INFO,
                                    maps:get(<<"_meta">>, Complete))),
        Cached = beamai_mcp_protocol:cacheable_result(
            #{}, Info, 9, 100, public),
        ?assertEqual(100, maps:get(<<"ttlMs">>, Cached)),
        ?assertEqual(<<"public">>, maps:get(<<"cacheScope">>, Cached))
    end}.

header_validation(_Pid) ->
    {"modern HTTP header validation", fun() ->
        Good = [{<<"MCP-Protocol-Version">>, <<"2026-07-28">>},
                {<<"Mcp-Method">>, <<"tools/call">>},
                {<<"Mcp-Name">>, <<"echo">>}],
        ?assertEqual(ok, beamai_mcp_protocol:validate_modern_headers(
            Good, <<"tools/call">>, <<"echo">>)),
        ?assertEqual({error, missing_protocol_version},
                     beamai_mcp_protocol:validate_modern_headers(
                         tl(Good), <<"tools/call">>, <<"echo">>)),
        ?assertEqual({error, missing_method_header},
                     beamai_mcp_protocol:validate_modern_headers(
                         [hd(Good)], <<"tools/call">>, <<"echo">>)),
        ?assertEqual({error, header_mismatch, <<"other">>},
                     beamai_mcp_protocol:validate_modern_headers(
                         [{<<"MCP-Protocol-Version">>, <<"2026-07-28">>},
                          {<<"Mcp-Method">>, <<"other">>},
                          {<<"Mcp-Name">>, <<"echo">>}],
                         <<"tools/call">>, <<"echo">>)),
        ?assertEqual({error, missing_name_header},
                     beamai_mcp_protocol:validate_modern_headers(
                         [hd(Good), lists:nth(2, Good)], <<"tools/call">>, <<"echo">>))
    end}.

modern_discovery(Pid) ->
    {"server/discover does not require initialization", fun() ->
        {ok, Body} = beamai_mcp_server:handle_request(
            Pid, modern_request(1, <<"server/discover">>, #{})),
        #{<<"result">> := Result} = decode(Body),
        ?assertEqual(<<"complete">>, maps:get(<<"resultType">>, Result)),
        ?assertEqual([<<"2026-07-28">>], maps:get(<<"supportedVersions">>, Result)),
        ?assertEqual(0, maps:get(<<"ttlMs">>, Result)),
        ?assertEqual(<<"private">>, maps:get(<<"cacheScope">>, Result)),
        Meta = maps:get(<<"_meta">>, Result),
        ?assertEqual(<<"modern-test">>,
                     maps:get(<<"name">>, maps:get(?MCP_META_SERVER_INFO, Meta)))
    end}.

modern_works_without_initialize(Pid) ->
    {"modern primitive dispatch bypasses initialize", fun() ->
        {ok, Body} = beamai_mcp_server:handle_request(
            Pid, modern_request(2, <<"tools/list">>, #{})),
        #{<<"result">> := Result} = decode(Body),
        ?assertEqual(<<"complete">>, maps:get(<<"resultType">>, Result)),
        ?assertEqual(60000, maps:get(<<"ttlMs">>, Result)),
        ?assertEqual(<<"public">>, maps:get(<<"cacheScope">>, Result)),
        ?assertEqual([<<"alpha">>, <<"mid">>, <<"zeta">>],
                     [maps:get(<<"name">>, T) ||
                      T <- maps:get(<<"tools">>, Result)])
    end}.

modern_removes_legacy_methods(Pid) ->
    {"modern era removes initialize/ping/resource subscription", fun() ->
        lists:foreach(fun(Method) ->
            {ok, Body} = beamai_mcp_server:handle_request(
                Pid, modern_request(3, Method, #{})),
            #{<<"error">> := Error} = decode(Body),
            ?assertEqual(-32601, maps:get(<<"code">>, Error))
        end, [<<"initialize">>, <<"ping">>, <<"resources/subscribe">>])
    end}.

unsupported_modern_version(Pid) ->
    {"unknown modern claim is -32022", fun() ->
        {ok, Body} = beamai_mcp_server:handle_request(
            Pid, modern_request(4, <<"tools/list">>, #{}, <<"2000-01-01">>)),
        #{<<"error">> := Error} = decode(Body),
        ?assertEqual(-32022, maps:get(<<"code">>, Error))
    end}.

cacheable_methods(Pid) ->
    {"all designed cacheable methods carry cache hints", fun() ->
        lists:foreach(fun(Method) ->
            Params = case Method of
                <<"resources/read">> -> #{<<"uri">> => <<"mem://a">>};
                _ -> #{}
            end,
            {ok, Body} = beamai_mcp_server:handle_request(
                Pid, modern_request(5, Method, Params)),
            #{<<"result">> := Result} = decode(Body),
            ?assertEqual(<<"complete">>, maps:get(<<"resultType">>, Result)),
            ?assert(maps:is_key(<<"ttlMs">>, Result)),
            ?assert(maps:is_key(<<"cacheScope">>, Result))
        end, [<<"server/discover">>, <<"tools/list">>, <<"resources/list">>,
              <<"resources/templates/list">>, <<"prompts/list">>,
              <<"resources/read">>])
    end}.

deterministic_lists(Pid) ->
    {"lists are ordered by identifier byte order", fun() ->
        {ok, ToolsBody} = beamai_mcp_server:handle_request(
            Pid, modern_request(6, <<"tools/list">>, #{})),
        #{<<"result">> := ToolsResult} = decode(ToolsBody),
        ?assertEqual([<<"alpha">>, <<"mid">>, <<"zeta">>],
                     [maps:get(<<"name">>, T) ||
                      T <- maps:get(<<"tools">>, ToolsResult)]),

        {ok, ResBody} = beamai_mcp_server:handle_request(
            Pid, modern_request(7, <<"resources/list">>, #{})),
        #{<<"result">> := ResResult} = decode(ResBody),
        ?assertEqual([<<"mem://a">>, <<"mem://z">>],
                     [maps:get(<<"uri">>, R) ||
                      R <- maps:get(<<"resources">>, ResResult)]),

        {ok, PromptBody} = beamai_mcp_server:handle_request(
            Pid, modern_request(8, <<"prompts/list">>, #{})),
        #{<<"result">> := PromptResult} = decode(PromptBody),
        ?assertEqual([<<"p-a">>, <<"p-b">>],
                     [maps:get(<<"name">>, P) ||
                      P <- maps:get(<<"prompts">>, PromptResult)])
    end}.

resource_error_era(Pid) ->
    {"resource-not-found is era-specific", fun() ->
        {ok, Modern} = beamai_mcp_server:handle_request(
            Pid, modern_request(9, <<"resources/read">>,
                                #{<<"uri">> => <<"mem://missing">>})),
        #{<<"error">> := ModernError} = decode(Modern),
        ?assertEqual(-32602, maps:get(<<"code">>, ModernError)),

        initialize_server(Pid),
        {ok, Legacy} = beamai_mcp_server:handle_request(
            Pid, rpc(10, <<"resources/read">>, #{<<"uri">> => <<"mem://missing">>})),
        #{<<"error">> := LegacyError} = decode(Legacy),
        ?assertEqual(-32002, maps:get(<<"code">>, LegacyError))
    end}.

legacy_compatibility(Pid) ->
    {"legacy initialize/session path remains compatible", fun() ->
        initialize_server(Pid),
        {ok, Body} = beamai_mcp_server:handle_request(
            Pid, rpc(11, <<"tools/list">>, #{})),
        #{<<"result">> := Result} = decode(Body),
        ?assertNot(maps:is_key(<<"resultType">>, Result)),
        ?assertNot(maps:is_key(<<"ttlMs">>, Result))
    end}.

%% helpers
modern_request(Id, Method, Params) ->
    modern_request(Id, Method, Params, ?MCP_MODERN_PROTOCOL_VERSION).
modern_request(Id, Method, Params, Version) ->
    #{
        <<"jsonrpc">> => <<"2.0">>, <<"id">> => Id, <<"method">> => Method,
        <<"params">> => Params#{<<"_meta">> =>
            #{?MCP_META_PROTOCOL_VERSION => Version,
              ?MCP_META_CLIENT_INFO => #{<<"name">> => <<"test">>},
              ?MCP_META_CLIENT_CAPABILITIES => #{}}}
    }.

rpc(Id, Method, Params) ->
    #{<<"jsonrpc">> => <<"2.0">>, <<"id">> => Id,
      <<"method">> => Method, <<"params">> => Params}.

decode(Body) ->
    {ok, Map} = beamai_mcp_jsonrpc:decode(Body),
    Map.

initialize_server(Pid) ->
    {ok, _} = beamai_mcp_server:handle_request(Pid, rpc(1, <<"initialize">>,
        #{<<"protocolVersion">> => <<"2025-11-25">>, <<"capabilities">> => #{},
          <<"clientInfo">> => #{<<"name">> => <<"legacy">>}})),
    ok.
