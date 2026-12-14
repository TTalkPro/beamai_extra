%%%-------------------------------------------------------------------
%%% @doc 客户端特性端到端：clientCapabilities / extensions / trace context、
%%% 通用请求与 completion、-32021 闸与自家客户端的配合、结果缓存、
%%% Mcp-Param-* 头、client registry 服务器池（冷却 + 作用域）。
%%%-------------------------------------------------------------------
-module(beamai_mcp_client_tests).

-include_lib("eunit/include/eunit.hrl").
-include("beamai_mcp.hrl").

-define(LISTENER, mcp_client_features_listener).
-define(TMP_LISTENER, mcp_client_features_tmp).

client_features_test_() ->
    {setup, fun setup/0, fun cleanup/1, {with, [
        fun meta_carries_caps_extensions_and_trace/1,
        fun completion_and_generic_request/1,
        fun mrtr_gate_with_own_client/1,
        fun param_headers_from_cached_schema/1,
        fun legacy_client_capabilities/1
    ]}}.

cache_test_() ->
    {setup, fun setup_base/0, fun(_) -> ok end, [
        {timeout, 30, fun cache_serves_until_invalidated/0},
        {timeout, 30, fun cache_respects_ttl_bound_and_hints/0}
    ]}.

skills_test_() ->
    {setup, fun setup_skills/0, fun cleanup_skills/1, {with, [
        fun skills_round_trip/1,
        fun skills_tampered_content_is_refused/1,
        fun skills_refused_without_declaration/1,
        fun skills_malformed_entries/1
    ]}}.

pool_test_() ->
    {setup, fun setup/0, fun cleanup/1, {with, [
        fun pool_cooldown_on_unreachable/1,
        fun pool_shared_and_per_call/1
    ]}}.

setup_base() ->
    {ok, _} = application:ensure_all_started(beamai_mcp),
    {ok, _} = application:ensure_all_started(cowboy),
    {ok, _} = application:ensure_all_started(gun),
    ok.

setup() ->
    setup_base(),
    Methods = #{<<"test/meta">> => fun(Params) ->
                    {ok, #{<<"meta">> => maps:get(<<"_meta">>, Params, #{})}}
                end},
    Ask = #mcp_tool{name = <<"ask">>, description = <<"ask">>, input_schema = #{},
                    handler = fun(_Args, Ctx) ->
                        case maps:get(input_responses, Ctx, #{}) of
                            #{<<"name">> := Name} -> {ok, <<"hello ", Name/binary>>};
                            _ -> {input_required,
                                  #{<<"name">> => beamai_mcp_types:elicitation_request(
                                                     #{<<"message">> => <<"Name?">>})},
                                  #{}}
                        end
                    end},
    HeaderTool = beamai_mcp_types:make_tool(
        <<"tenant">>, <<"Tenant echo">>,
        #{<<"type">> => <<"object">>,
          <<"properties">> => #{<<"tenant">> => #{<<"type">> => <<"string">>,
                                                  <<"x-mcp-header">> => <<"Tenant">>}}},
        fun(#{<<"tenant">> := T}) -> {ok, <<"tenant=", T/binary>>} end),
    Complete = fun(#{argument := #{<<"value">> := V}}) ->
                       {ok, [<<V/binary, "-1">>, <<V/binary, "-2">>]}
               end,
    Config = #{tools => [Ask, HeaderTool], methods => Methods,
               complete => Complete, request_state_key => <<"client-key">>,
               server_info => #{<<"name">> => <<"features">>,
                                <<"version">> => <<"1">>}},
    Port = start_listener(?LISTENER, Config),
    url(Port).

cleanup(_) ->
    cowboy:stop_listener(?LISTENER),
    ok.

%%====================================================================
%% clientCapabilities / extensions / trace context
%%====================================================================

meta_carries_caps_extensions_and_trace(Url) ->
    with_client(#{url => Url,
                  client_capabilities => #{<<"elicitation">> => #{}},
                  extensions => #{<<"io.modelcontextprotocol/skills">> => #{}},
                  trace_context => fun() ->
                      #{traceparent => <<"00-abc-def-01">>,
                        <<"baggage">> => "k=v", <<"other">> => <<"dropped">>}
                  end}, fun(Pid) ->
        {ok, #{<<"meta">> := Meta}} =
            beamai_mcp_client:request(Pid, <<"test/meta">>, #{}),
        ?assertEqual(#{<<"elicitation">> => #{},
                       <<"extensions">> =>
                           #{<<"io.modelcontextprotocol/skills">> => #{}}},
                     maps:get(?MCP_META_CLIENT_CAPABILITIES, Meta)),
        ?assertEqual(<<"00-abc-def-01">>, maps:get(<<"traceparent">>, Meta)),
        ?assertEqual(<<"k=v">>, maps:get(<<"baggage">>, Meta)),
        ?assertNot(maps:is_key(<<"other">>, Meta)),
        ?assertNot(maps:is_key(<<"tracestate">>, Meta))
    end),
    %% 缺省：没有 handler ⇒ 空能力；trace context 是 map 也行；坏函数 ⇒ 不带
    with_client(#{url => Url, trace_context => fun() -> error(boom) end},
                fun(Pid) ->
        {ok, #{<<"meta">> := Meta}} =
            beamai_mcp_client:request(Pid, <<"test/meta">>, #{}),
        ?assertEqual(#{}, maps:get(?MCP_META_CLIENT_CAPABILITIES, Meta)),
        ?assertNot(maps:is_key(<<"traceparent">>, Meta))
    end).

completion_and_generic_request(Url) ->
    with_client(#{url => Url}, fun(Pid) ->
        {ok, Caps} = beamai_mcp_client:get_capabilities(Pid),
        ?assertEqual(#{}, maps:get(<<"completions">>, Caps)),
        {ok, #{<<"completion">> := #{<<"values">> := Values}}} =
            beamai_mcp_client:complete(
                Pid, #{<<"type">> => <<"ref/prompt">>, <<"name">> => <<"p">>},
                #{<<"name">> => <<"a">>, <<"value">> => <<"x">>},
                #{<<"arguments">> => #{}}),
        ?assertEqual([<<"x-1">>, <<"x-2">>], Values),
        %% 通用请求打到不存在的方法：协议错误原样返回
        {error, #{<<"code">> := -32601}} =
            beamai_mcp_client:request(Pid, <<"vendor/none">>, #{})
    end).

mrtr_gate_with_own_client(Url) ->
    %% 配了 handler：客户端声明 elicitation，闸放行，自动补输入完成
    with_client(#{url => Url,
                  input_required_handler =>
                      fun(_) -> {ok, #{<<"name">> => <<"ada">>}} end},
                fun(Pid) ->
        {ok, #{<<"content">> := [#{<<"text">> := <<"hello ada">>}]}} =
            beamai_mcp_client:call_tool(Pid, <<"ask">>, #{}, 5000)
    end),
    %% 没有 handler：客户端什么都没声明 ⇒ 服务端回 -32021
    with_client(#{url => Url}, fun(Pid) ->
        {error, #{<<"code">> := -32021,
                  <<"data">> := #{<<"requiredCapabilities">> :=
                                      [<<"elicitation">>]}}} =
            beamai_mcp_client:call_tool(Pid, <<"ask">>, #{}, 5000)
    end).

param_headers_from_cached_schema(Url) ->
    with_client(#{url => Url}, fun(Pid) ->
        %% 还不知道 schema：不带 Mcp-Param-*，服务端按 SEP-2243 拒绝
        {error, #{<<"code">> := -32020}} =
            beamai_mcp_client:call_tool(Pid, <<"tenant">>,
                                        #{<<"tenant">> => <<"acme">>}, 5000),
        {ok, #{<<"tools">> := _}} = beamai_mcp_client:list_tools(Pid),
        {ok, #{<<"content">> := [#{<<"text">> := <<"tenant=acme">>}]}} =
            beamai_mcp_client:call_tool(Pid, <<"tenant">>,
                                        #{<<"tenant">> => <<"acme">>}, 5000),
        %% 非 ASCII 走 base64 哨兵编码
        Zh = <<"中文"/utf8>>,
        Expected = <<"tenant=", Zh/binary>>,
        {ok, #{<<"content">> := [#{<<"text">> := Expected}]}} =
            beamai_mcp_client:call_tool(Pid, <<"tenant">>,
                                        #{<<"tenant">> => Zh}, 5000)
    end).

legacy_client_capabilities(_Url) ->
    %% legacy initialize：显式能力 + extensions 进 capabilities
    Tool = beamai_mcp_types:make_tool(<<"t">>, <<"t">>, #{},
                                      fun(_) -> {ok, <<"x">>} end),
    Config = #{protocol_mode => legacy, tools => [Tool]},
    Port = start_listener(?TMP_LISTENER, Config),
    Expected = #{<<"roots">> => #{},
                 <<"extensions">> => #{<<"vendor/ext">> => #{<<"v">> => 1}}},
    try
        with_client(#{url => url(Port), protocol_mode => legacy,
                      client_capabilities => #{<<"roots">> => #{}},
                      extensions => #{<<"vendor/ext">> => #{<<"v">> => 1}}},
                    fun(Pid) ->
            {ok, _} = beamai_mcp_client:list_tools(Pid),
            ?assert(lists:member(Expected, session_capabilities()))
        end)
    after
        cowboy:stop_listener(?TMP_LISTENER)
    end.

%%====================================================================
%% 结果缓存
%%====================================================================

cache_serves_until_invalidated() ->
    Tool = beamai_mcp_types:make_tool(<<"t">>, <<"t">>, #{},
                                      fun(_) -> {ok, <<"x">>} end),
    Config = #{tools => [Tool], cache_policy => #{tools_list => {60000, public}},
               server_info => #{}},
    Port = start_listener(?TMP_LISTENER, Config),
    {ok, Pid} = start_client(#{url => url(Port)}),
    try
        {ok, #{<<"tools">> := [_]} = First} = beamai_mcp_client:list_tools(Pid),
        ?assertNot(maps:is_key(<<"ttlMs">>, First)),
        %% 服务端停了：第二次照样从缓存拿到
        cowboy:stop_listener(?TMP_LISTENER),
        {ok, First} = beamai_mcp_client:list_tools(Pid),
        %% tools/call 不缓存；清缓存后同一请求要走网络 ⇒ 失败
        ok = beamai_mcp_client:invalidate_cache(Pid),
        ?assertMatch({error, _}, beamai_mcp_client:list_tools(Pid))
    after
        catch beamai_mcp_client:stop(Pid),
        catch cowboy:stop_listener(?TMP_LISTENER)
    end.

cache_respects_ttl_bound_and_hints() ->
    Test = self(),
    Res = fun(Uri) -> beamai_mcp_types:make_resource(Uri, Uri, Uri,
                          fun() -> Test ! {read, Uri}, {ok, Uri} end) end,
    Base = #{resources => [Res(<<"mem://a">>), Res(<<"mem://b">>)],
             server_info => #{}},
    Cached = Base#{cache_policy => #{resources_read => {300, private}}},
    Read = fun(Pid, Uri) ->
        {ok, #{<<"contents">> := [_]}} = beamai_mcp_client:read_resource(Pid, Uri)
    end,
    Port = start_listener(?TMP_LISTENER, Cached),
    try
        with_client(#{url => url(Port), cache_max_entries => 1}, fun(Pid) ->
            Read(Pid, <<"mem://a">>), served(<<"mem://a">>),
            Read(Pid, <<"mem://b">>), served(<<"mem://b">>),
            Read(Pid, <<"mem://b">>), not_served(),
            %% 上限 1 条：a 已被挤掉
            Read(Pid, <<"mem://a">>), served(<<"mem://a">>),
            Read(Pid, <<"mem://a">>), not_served(),
            %% TTL 过期 ⇒ 再走网络
            timer:sleep(400),
            Read(Pid, <<"mem://a">>), served(<<"mem://a">>)
        end),
        %% response_cache => false：同样的提示也不缓存
        with_client(#{url => url(Port), response_cache => false}, fun(Pid) ->
            Read(Pid, <<"mem://a">>), served(<<"mem://a">>),
            Read(Pid, <<"mem://a">>), served(<<"mem://a">>)
        end)
    after
        cowboy:stop_listener(?TMP_LISTENER)
    end,
    %% 服务端没给缓存提示（ttlMs = 0）：不缓存
    Port2 = start_listener(?TMP_LISTENER, Base),
    try
        with_client(#{url => url(Port2)}, fun(Pid) ->
            Read(Pid, <<"mem://b">>), served(<<"mem://b">>),
            Read(Pid, <<"mem://b">>), served(<<"mem://b">>)
        end)
    after
        cowboy:stop_listener(?TMP_LISTENER)
    end.

served(Uri) ->
    receive {read, Uri} -> ok after 1000 -> ?assertEqual({served, Uri}, timeout) end.

not_served() ->
    receive {read, Uri} -> ?assertEqual(cache_hit, {served, Uri}) after 50 -> ok end.

%%====================================================================
%% 服务器池
%%====================================================================

pool_cooldown_on_unreachable(_Url) ->
    Name = <<"pool-unreachable">>,
    Dead = <<"http://127.0.0.1:1/mcp">>,
    ok = beamai_mcp_client_registry:register_server(
        Name, #{transport => http, url => Dead, timeout => 1000,
                init_timeout => 1000},
        #{cooldown_ms => 400, connect_timeout => 3000}),
    ?assertEqual({error, {already_registered, Name}},
                 beamai_mcp_client_registry:register_server(Name, #{}, #{})),
    ?assertEqual({error, {invalid_client_scope, bogus}},
                 beamai_mcp_client_registry:register_server(
                     <<"x">>, #{}, #{client_scope => bogus})),
    {ok, #{status := idle}} = beamai_mcp_client_registry:server_status(Name),
    {error, {connection_failed, _}} =
        beamai_mcp_client_registry:call_server_tool(Name, <<"t">>, #{}),
    %% 冷却期内快速失败，不碰网络
    {error, {cooling_down, Name, Remaining, _LastError}} =
        beamai_mcp_client_registry:call_server_tool(Name, <<"t">>, #{}),
    ?assert(Remaining > 0 andalso Remaining =< 400),
    {ok, #{status := cooling_down}} = beamai_mcp_client_registry:server_status(Name),
    timer:sleep(450),
    %% 冷却过了再试（仍然连不上 ⇒ 又进冷却）
    {error, {connection_failed, _}} =
        beamai_mcp_client_registry:call_server_tool(Name, <<"t">>, #{}),
    ok = beamai_mcp_client_registry:unregister_server(Name),
    ?assertEqual({error, not_found},
                 beamai_mcp_client_registry:call_server_tool(Name, <<"t">>, #{})),
    ?assertEqual({error, not_found},
                 beamai_mcp_client_registry:unregister_server(Name)),
    ?assertEqual({error, not_found},
                 beamai_mcp_client_registry:server_status(Name)).

pool_shared_and_per_call(Url) ->
    Shared = <<"pool-shared">>,
    PerCall = <<"pool-per-call">>,
    ClientConfig = #{transport => http, url => Url, timeout => 5000,
                     init_timeout => 5000},
    ok = beamai_mcp_client_registry:register_server(Shared, ClientConfig),
    ok = beamai_mcp_client_registry:register_server(
        PerCall, ClientConfig, #{client_scope => per_call}),
    Self = fun(P) -> {ok, P} end,
    {ok, P1} = beamai_mcp_client_registry:with_server(Shared, Self),
    {ok, P2} = beamai_mcp_client_registry:with_server(Shared, Self),
    ?assertEqual(P1, P2),
    {ok, #{status := up, client_scope := shared}} =
        beamai_mcp_client_registry:server_status(Shared),
    %% server 回的 JSON-RPC 错误说明它活着：不冷却
    {error, #{<<"code">> := _}} =
        beamai_mcp_client_registry:call_server_tool(Shared, <<"missing">>, #{}),
    {ok, #{status := up}} = beamai_mcp_client_registry:server_status(Shared),
    %% shared 客户端死了：下次调用重连
    Ref = erlang:monitor(process, P1),
    beamai_mcp_client:stop(P1),
    receive {'DOWN', Ref, process, P1, _} -> ok after 2000 -> ?assert(false) end,
    timer:sleep(50),
    {ok, P3} = beamai_mcp_client_registry:with_server(Shared, Self),
    ?assertNotEqual(P1, P3),
    %% per_call：每次新建，用完即停
    {ok, Q1} = beamai_mcp_client_registry:with_server(PerCall, Self),
    {ok, Q2} = beamai_mcp_client_registry:with_server(PerCall, Self),
    ?assertNotEqual(Q1, Q2),
    timer:sleep(50),
    ?assertNot(is_process_alive(Q1)),
    {ok, #{status := idle}} = beamai_mcp_client_registry:server_status(PerCall),
    %% Fun 报告传输层失败 ⇒ 进冷却（shared 客户端被丢弃）
    {error, {connection_failed, simulated}} =
        beamai_mcp_client_registry:with_server(
            Shared, fun(_) -> {error, {connection_failed, simulated}} end),
    {ok, #{status := cooling_down, last_error := simulated}} =
        beamai_mcp_client_registry:server_status(Shared),
    ok = beamai_mcp_client_registry:unregister_server(Shared),
    ok = beamai_mcp_client_registry:unregister_server(PerCall).

%%====================================================================
%% Skills 扩展（SEP-2640）：我们的 client 接我们的 server
%%====================================================================

-define(SKILLS_LISTENER, mcp_client_skills_listener).
-define(SKILLS_EXT, <<"io.modelcontextprotocol/skills">>).
-define(TAMPER_KEY, {?MODULE, skills_tamper}).
-define(REFUNDS_ROOT, <<"skill://acme/billing/refunds">>).
-define(REFUNDS_MD, <<"skill://acme/billing/refunds/SKILL.md">>).
-define(REFUNDS_POLICY, <<"skill://acme/billing/refunds/references/POLICY.md">>).

refunds_skill(Policy) ->
    #{name => <<"refunds">>, path => <<"acme/billing/refunds">>,
      description => <<"处理退款申请。"/utf8>>,
      frontmatter => #{license => <<"MIT">>},
      body => <<"# 退款\n细则见 references/POLICY.md。"/utf8>>,
      files => #{<<"references/POLICY.md">> => Policy,
                 <<"assets/logo.bin">> => <<1, 2, 3, 255>>}}.

setup_skills() ->
    setup_base(),
    persistent_term:put(?TAMPER_KEY, <<"三十天内可退。"/utf8>>),
    %% 函数来源：每次请求现取 ⇒ 测试可以在两次请求之间「篡改」内容
    Skills = fun() ->
                 [refunds_skill(persistent_term:get(?TAMPER_KEY)),
                  #{name => <<"live">>, description => <<"每天变"/utf8>>,
                    body => <<"x">>, dynamic => true}]
             end,
    Port = start_listener(?SKILLS_LISTENER,
                          #{skills => Skills, server_info => #{},
                            %% 就算服务端允许缓存 resources/read，skill 文件也不走缓存
                            cache_policy => #{resources_read => {60000, public}}}),
    url(Port).

cleanup_skills(_) ->
    persistent_term:erase(?TAMPER_KEY),
    cowboy:stop_listener(?SKILLS_LISTENER),
    ok.

skills_client(Url) ->
    #{url => Url, extensions => #{?SKILLS_EXT => #{}}}.

skills_round_trip(Url) ->
    with_client(skills_client(Url), fun(Pid) ->
        ?assertEqual({ok, #{<<"directoryRead">> => true}},
                     beamai_mcp_client:skills_extension(Pid)),
        {ok, Entries} = beamai_mcp_client:list_skills(Pid),
        ?assertEqual([<<"skill://live/SKILL.md">>, ?REFUNDS_MD],
                     [maps:get(<<"uri">>, E) || E <- Entries]),
        [_, Entry] = Entries,
        %% 按清单项加载：只取 SKILL.md，digest / size / frontmatter 都核对过
        {ok, #{uri := ?REFUNDS_MD, skill_md := Md, frontmatter := Fm}} =
            beamai_mcp_client:load_skill(Pid, Entry),
        ?assertMatch(<<"---\nname: \"refunds\"", _/binary>>, Md),
        ?assertEqual(<<"MIT">>, maps:get(<<"license">>, Fm)),
        %% 只凭 URI 也能加载
        {ok, #{entry := Entry}} = beamai_mcp_client:load_skill(Pid, ?REFUNDS_MD),
        %% 附属文件用到才读；文本与二进制都核对
        {ok, #{text := <<"三十天内可退。"/utf8>>}} =
            beamai_mcp_client:read_skill_file(Pid, Entry, ?REFUNDS_POLICY),
        {ok, #{bytes := <<1, 2, 3, 255>>} = Logo} =
            beamai_mcp_client:read_skill_file(Pid, Entry, <<?REFUNDS_ROOT/binary, "/assets/logo.bin">>),
        ?assertNot(maps:is_key(text, Logo)),
        %% 清单外的文件、往上跳的路径：本地就拒
        ?assertMatch({error, {skill_verification_failed, unlisted_file, _}},
                     beamai_mcp_client:read_skill_file(Pid, Entry, <<?REFUNDS_ROOT/binary, "/secret.md">>)),
        ?assertMatch({error, {skill_verification_failed, unlisted_file, _}},
                     beamai_mcp_client:read_skill_file(Pid, Entry,
                                                       <<?REFUNDS_ROOT/binary, "/../../etc/passwd">>)),
        %% "dynamic" 的 skill 要显式同意
        ?assertMatch({error, {skill_verification_failed, dynamic_not_allowed, _}},
                     beamai_mcp_client:load_skill(Pid, <<"skill://live/SKILL.md">>)),
        {ok, #{frontmatter := #{<<"name">> := <<"live">>}}} =
            beamai_mcp_client:load_skill(Pid, <<"skill://live/SKILL.md">>, #{allow_dynamic => true}),
        %% 上限可以收紧
        ?assertMatch({error, {skill_verification_failed, too_many_files, _}},
                     beamai_mcp_client:load_skill(Pid, Entry, #{max_files => 2})),
        ?assertMatch({error, {skill_verification_failed, too_large, _}},
                     beamai_mcp_client:load_skill(Pid, Entry, #{max_bytes => 10})),
        %% 目录读取
        {ok, Children} = beamai_mcp_client:read_resource_directory(Pid, ?REFUNDS_ROOT),
        ?assertEqual([<<"SKILL.md">>, <<"assets">>, <<"references">>],
                     [maps:get(<<"name">>, C) || C <- Children]),
        %% 不认识的 skill 是协议错误，不是校验失败
        ?assertMatch({error, #{<<"code">> := -32602}},
                     beamai_mcp_client:get_skill(Pid, <<"skill://nope/SKILL.md">>))
    end).

skills_tampered_content_is_refused(Url) ->
    Original = <<"三十天内可退。"/utf8>>,
    with_client(skills_client(Url), fun(Pid) ->
        {ok, Entry} = beamai_mcp_client:get_skill(Pid, ?REFUNDS_MD),
        {ok, _} = beamai_mcp_client:read_skill_file(Pid, Entry, ?REFUNDS_POLICY),
        try
            %% 中途被换了内容（同长度）⇒ digest 不过（第一次读没进缓存）
            persistent_term:put(?TAMPER_KEY, <<"三十天内可遐。"/utf8>>),
            ?assertMatch({error, {skill_verification_failed, digest_mismatch, _}},
                         beamai_mcp_client:read_skill_file(Pid, Entry, ?REFUNDS_POLICY)),
            %% 被加了一段 ⇒ size 不过
            persistent_term:put(?TAMPER_KEY, <<Original/binary, "!">>),
            ?assertMatch({error, {skill_verification_failed, size_mismatch, _}},
                         beamai_mcp_client:read_skill_file(Pid, Entry, ?REFUNDS_POLICY)),
            %% 恢复的办法：取当前清单项再来
            {ok, Fresh} = beamai_mcp_client:get_skill(Pid, ?REFUNDS_MD),
            {ok, _} = beamai_mcp_client:read_skill_file(Pid, Fresh, ?REFUNDS_POLICY)
        after
            persistent_term:put(?TAMPER_KEY, Original)
        end,
        %% 清单项的 frontmatter 与 SKILL.md 不一致（清单里多一个放宽权限的字段）⇒ 不加载
        Fm = maps:get(<<"frontmatter">>, Entry),
        ?assertMatch({error, {skill_verification_failed, frontmatter_mismatch,
                              #{fields := [<<"allowed-tools">>]}}},
                     beamai_mcp_client:load_skill(
                       Pid, Entry#{<<"frontmatter">> => Fm#{<<"allowed-tools">> => <<"Bash">>}})),
        %% 不篡改就照常
        {ok, _} = beamai_mcp_client:load_skill(Pid, Entry)
    end).

skills_refused_without_declaration(Url) ->
    %% 本端没在 extensions 里声明：本地拒（不声明服务端会回 -32021）
    with_client(#{url => Url}, fun(Pid) ->
        ?assertEqual({error, {extension_not_declared, client, ?SKILLS_EXT}},
                     beamai_mcp_client:list_skills(Pid)),
        ?assertEqual({error, {extension_not_declared, client, ?SKILLS_EXT}},
                     beamai_mcp_client:load_skill(Pid, ?REFUNDS_MD)),
        %% 绕过本地检查直接发：服务端的 -32021 闸
        ?assertMatch({error, #{<<"code">> := -32021}},
                     beamai_mcp_client:request(Pid, <<"skills/list">>, #{}))
    end),
    %% server 没声明扩展：本地拒，不发请求
    Port = start_listener(?TMP_LISTENER, #{server_info => #{}}),
    try
        with_client(skills_client(url(Port)), fun(Pid) ->
            ?assertEqual({error, {extension_not_declared, server, ?SKILLS_EXT}},
                         beamai_mcp_client:list_skills(Pid)),
            ?assertEqual({error, {extension_not_declared, server, ?SKILLS_EXT}},
                         beamai_mcp_client:read_resource_directory(Pid, ?REFUNDS_ROOT))
        end)
    after
        cowboy:stop_listener(?TMP_LISTENER)
    end,
    %% 声明了扩展但没开 directoryRead ⇒ 目录读取本地拒
    Port2 = start_listener(?TMP_LISTENER, #{server_info => #{},
                                            skills => [refunds_skill(<<"p">>)],
                                            extensions => #{?SKILLS_EXT => #{}}}),
    try
        with_client(skills_client(url(Port2)), fun(Pid) ->
            ?assertEqual({error, directory_read_not_declared},
                         beamai_mcp_client:read_resource_directory(Pid, ?REFUNDS_ROOT)),
            {ok, [_]} = beamai_mcp_client:list_skills(Pid)
        end)
    after
        cowboy:stop_listener(?TMP_LISTENER)
    end.

skills_malformed_entries(_Url) ->
    %% 宿主自己用 methods 实现 skills/*（声明了扩展、没配 skills）：坏的清单项
    %% list_skills 丢掉、get_skill 报错
    {ok, Good} = beamai_mcp_skills:skill(refunds_skill(<<"p">>)),
    GoodEntry = beamai_mcp_skills:entry(Good),
    BadEntry = GoodEntry#{<<"resources">> => <<"static">>},
    Methods = #{<<"skills/list">> =>
                    fun(_) -> {ok, #{<<"skills">> => [BadEntry, GoodEntry, #{}]}} end,
                <<"skills/get">> =>
                    fun(_) -> {ok, #{<<"skill">> => BadEntry}} end},
    Port = start_listener(?TMP_LISTENER, #{server_info => #{}, methods => Methods,
                                           extensions => #{?SKILLS_EXT => #{}}}),
    try
        with_client(skills_client(url(Port)), fun(Pid) ->
            ?assertEqual({ok, [GoodEntry]}, beamai_mcp_client:list_skills(Pid)),
            ?assertMatch({error, {skill_verification_failed, bad_entry, _}},
                         beamai_mcp_client:get_skill(Pid, ?REFUNDS_MD)),
            ?assertMatch({error, {skill_verification_failed, bad_entry, _}},
                         beamai_mcp_client:load_skill(Pid, BadEntry))
        end)
    after
        cowboy:stop_listener(?TMP_LISTENER)
    end.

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
    unicode:characters_to_binary(
        io_lib:format("http://127.0.0.1:~p/mcp", [Port])).

start_client(Extra) ->
    {ok, Pid} = beamai_mcp_client:start_link(
        maps:merge(#{transport => http, timeout => 5000, init_timeout => 5000},
                   Extra)),
    unlink(Pid),
    ok = beamai_mcp_client:await_connected(Pid, 5000),
    {ok, Pid}.

with_client(Extra, Fun) ->
    {ok, Pid} = start_client(Extra),
    try Fun(Pid) after beamai_mcp_client:stop(Pid) end.

%% 当前所有 legacy 会话声明的客户端能力
session_capabilities() ->
    lists:filtermap(
        fun({_, Pid, _, _}) when is_pid(Pid) ->
                case catch beamai_mcp_server:get_session(Pid) of
                    {ok, #mcp_session{client_capabilities = Caps}} -> {true, Caps};
                    _ -> false
                end;
           (_) -> false
        end, supervisor:which_children(beamai_mcp_server_sup)).
