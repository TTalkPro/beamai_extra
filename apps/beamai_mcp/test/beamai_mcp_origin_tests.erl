%%%-------------------------------------------------------------------
%%% @doc 浏览器 Origin 判定：回环名、策略、HTTP 端点上的 403 与 CORS 回显。
%%%-------------------------------------------------------------------
-module(beamai_mcp_origin_tests).

-include_lib("eunit/include/eunit.hrl").
-include("beamai_mcp.hrl").

-define(ORIGIN_LISTENER, mcp_origin_test_listener).
-define(DEFAULT_LISTENER, mcp_origin_default_listener).

%%====================================================================
%% Origin
%%====================================================================

loopback_origin_test() ->
    Yes = [<<"http://localhost">>, <<"http://localhost:3000">>,
           <<"https://LOCALHOST:8443">>, <<"http://127.0.0.1:1">>,
           <<"http://127.3.4.5">>, <<"http://[::1]:9000">>,
           <<"http://[::1]">>, <<" http://localhost:80 ">>],
    No = [<<"null">>, <<"http://evil.com">>, <<"http://localhost.evil.com">>,
          <<"ftp://localhost">>, <<"http://localhost/path">>,
          <<"http://user@localhost">>, <<"http://128.0.0.1">>,
          <<"http://[::2]">>, <<"http://localhost:abc">>,
          <<"http://localhost:">>, <<"http://[::1]x">>, <<"http://">>,
          <<"localhost:3000">>],
    [?assert(beamai_mcp_origin:is_loopback(O)) || O <- Yes],
    [?assertNot(beamai_mcp_origin:is_loopback(O)) || O <- No],
    ?assertNot(beamai_mcp_origin:is_loopback(42)).

origin_policy_test() ->
    O = <<"http://app.example">>,
    %% 没带 Origin 一律放行；未配策略不检查
    ?assert(beamai_mcp_origin:check(loopback, undefined)),
    ?assert(beamai_mcp_origin:check(undefined, O)),
    ?assert(beamai_mcp_origin:check(any, O)),
    ?assert(beamai_mcp_origin:check([O], O)),
    ?assertNot(beamai_mcp_origin:check([O], <<"http://other">>)),
    ?assertNot(beamai_mcp_origin:check(loopback, O)),
    ?assert(beamai_mcp_origin:check(fun(X) -> X =:= O end, O)),
    %% 谓词抛异常 / 回非 true ⇒ 拒；不认识的策略 ⇒ 拒
    ?assertNot(beamai_mcp_origin:check(fun(_) -> error(boom) end, O)),
    ?assertNot(beamai_mcp_origin:check(fun(_) -> yes end, O)),
    ?assertNot(beamai_mcp_origin:check(bogus, O)),
    ?assertEqual(<<"*">>, beamai_mcp_origin:allow_origin_header(undefined, O)),
    ?assertEqual(O, beamai_mcp_origin:allow_origin_header(loopback, O)),
    ?assertEqual(undefined,
                 beamai_mcp_origin:allow_origin_header(loopback, undefined)).

origin_http_test_() ->
    {setup, fun start_origin_http/0, fun stop_origin_http/1,
     {with, [fun origin_enforced_over_http/1,
             fun default_keeps_wildcard_cors/1]}}.

start_origin_http() ->
    {ok, _} = application:ensure_all_started(beamai_mcp),
    {ok, _} = application:ensure_all_started(cowboy),
    {ok, _} = application:ensure_all_started(inets),
    Tool = beamai_mcp_types:make_tool(<<"echo">>, <<"Echo">>, #{},
                                      fun(_) -> {ok, <<"ok">>} end),
    Config = #{tools => [Tool], server_info => #{}},
    Strict = start_listener(?ORIGIN_LISTENER,
                            Config#{origin_allowed => loopback}),
    Default = start_listener(?DEFAULT_LISTENER, Config),
    {Strict, Default}.

stop_origin_http(_) ->
    cowboy:stop_listener(?ORIGIN_LISTENER),
    cowboy:stop_listener(?DEFAULT_LISTENER),
    ok.

origin_enforced_over_http({Strict, _Default}) ->
    {403, _, _} = discover(Strict, [{"origin", "http://evil.example"}]),
    {200, H1, _} = discover(Strict, [{"origin", "http://localhost:5173"}]),
    ?assertEqual("http://localhost:5173",
                 proplists:get_value("access-control-allow-origin", H1)),
    ?assertEqual("origin", proplists:get_value("vary", H1)),
    %% 不带 Origin（curl / 服务端）放行，也不发 allow-origin
    {200, H2, _} = discover(Strict, []),
    ?assertEqual(undefined,
                 proplists:get_value("access-control-allow-origin", H2)),
    %% 预检同样受检
    {ok, {{_, 403, _}, _, _}} = httpc:request(options,
        {url(Strict), [{"origin", "http://evil.example"}]}, [], []).

default_keeps_wildcard_cors({_Strict, Default}) ->
    {200, H, _} = discover(Default, [{"origin", "http://evil.example"}]),
    ?assertEqual("*", proplists:get_value("access-control-allow-origin", H)).

%%====================================================================
%% 辅助
%%====================================================================

start_listener(Name, Config) ->
    Dispatch = cowboy_router:compile(
        [{'_', [{"/mcp", beamai_mcp_cowboy_handler, Config}]}]),
    {ok, _} = cowboy:start_clear(Name, [{port, 0}],
                                 #{env => #{dispatch => Dispatch}}),
    ranch:get_port(Name).

url(Port) ->
    lists:flatten(io_lib:format("http://127.0.0.1:~p/mcp", [Port])).

discover(Port, Extra) ->
    Body = beamai_utils:encode_json(#{
        <<"jsonrpc">> => <<"2.0">>, <<"id">> => 1,
        <<"method">> => <<"server/discover">>,
        <<"params">> => #{<<"_meta">> =>
            #{?MCP_META_PROTOCOL_VERSION => <<"2026-07-28">>}}}),
    Headers = [{"mcp-protocol-version", "2026-07-28"},
               {"mcp-method", "server/discover"} | Extra],
    {ok, {{_, Status, _}, RespHeaders, RespBody}} =
        httpc:request(post, {url(Port), Headers, "application/json", Body},
                      [], [{body_format, binary}]),
    {Status, RespHeaders, RespBody}.

