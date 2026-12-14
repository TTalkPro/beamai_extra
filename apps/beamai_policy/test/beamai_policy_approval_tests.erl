-module(beamai_policy_approval_tests).

-include_lib("eunit/include/eunit.hrl").

-define(M, beamai_policy_approval).

-import(policy_test_llm, [tool_call/3, tool_resp/1, text_resp/1]).

%%====================================================================
%% 决策 / 规则
%%====================================================================

strictest_test() ->
    ?assertEqual(#{decision => allow}, ?M:strictest([])),
    ?assertMatch(#{decision := forbid, reason := <<"no">>},
                 ?M:strictest([?M:allow(), ?M:prompt(<<"p">>), ?M:forbid(<<"no">>), ?M:prompt()])),
    ?assertMatch(#{decision := prompt, reason := <<"first">>},
                 ?M:strictest([?M:prompt(<<"first">>), ?M:prompt(<<"second">>), undefined])).

shell_rules() ->
    [#{tool => <<"shell*">>,
       where => [#{path => <<"$.argv">>, prefix => [<<"git">>, [<<"status">>, <<"log">>]]}],
       decision => allow, justification => <<"只读 git"/utf8>>,
       match => [#{<<"argv">> => [<<"git">>, <<"status">>, <<"-s">>]}],
       not_match => [#{<<"argv">> => [<<"git">>, <<"push">>]}]},
     #{tool => <<"shell*">>, where => [#{path => <<"$.argv[0]">>, equals => <<"rm">>}],
       decision => forbid, justification => <<"禁止删除"/utf8>>},
     #{tool => <<"shell*">>, where => [#{path => <<"$.argv[0]">>, in => [<<"git">>, <<"rm">>]}],
       decision => prompt, justification => <<"其余 git 要问"/utf8>>}].

rule_policy_test() ->
    P = ?M:rule_policy(shell_rules()),
    Req = fun(Argv) -> #{name => <<"shell_exec">>, args => #{<<"argv">> => Argv}} end,
    %% git status 命中 allow 与 prompt 两条 → 取最严 prompt
    ?assertMatch(#{decision := prompt}, P(Req([<<"git">>, <<"status">>]))),
    ?assertMatch(#{decision := forbid, reason := <<"禁止删除"/utf8>>}, P(Req([<<"rm">>, <<"-rf">>]))),
    ?assertMatch(#{decision := prompt, reason := <<"其余 git 要问"/utf8>>},
                 P(Req([<<"git">>, <<"push">>]))),
    %% 没命中 → fallback（sensitive_policy：非敏感放行）
    ?assertEqual(?M:allow(), P(Req([<<"ls">>]))),
    ?assertEqual(?M:allow(), P(#{name => <<"other">>, args => #{}})),
    ?assertMatch(#{decision := prompt}, P(#{name => <<"other">>, args => #{}, sensitive => true})),
    %% 自定义 fallback
    P2 = ?M:rule_policy([], #{fallback => fun(_) -> ?M:forbid(<<"default deny">>) end}),
    ?assertMatch(#{decision := forbid}, P2(Req([<<"ls">>]))).

rule_ops_and_paths_test() ->
    Mk = fun(Pred) -> ?M:rule_policy([#{tool => <<"t">>, where => [Pred], decision => forbid}]) end,
    Hit = fun(P, Args) -> maps:get(decision, P(#{name => <<"t">>, args => Args})) =:= forbid end,
    Re = Mk(#{path => <<"cmd">>, regex => <<"^sudo\\b">>}),
    ?assert(Hit(Re, #{<<"cmd">> => <<"sudo rm">>})),
    ?assertNot(Hit(Re, #{<<"cmd">> => <<"ls">>})),
    Ex = Mk(#{path => <<"$.opts.force">>, exists => true}),
    ?assert(Hit(Ex, #{<<"opts">> => #{<<"force">> => false}})),
    ?assertNot(Hit(Ex, #{<<"opts">> => #{}})),
    NotEx = Mk(#{path => <<"$.dry">>, exists => false}),
    ?assert(Hit(NotEx, #{})),
    Quoted = Mk(#{path => <<"$['k.x']">>, equals => 1}),
    ?assert(Hit(Quoted, #{<<"k.x">> => 1.0})),
    Idx = Mk(#{path => <<"a.1">>, equals => <<"b">>}),
    ?assert(Hit(Idx, #{<<"a">> => [<<"a">>, <<"b">>]})),
    ?assertNot(Hit(Idx, #{<<"a">> => [<<"a">>]})),
    AtomKeys = Mk(#{path => <<"$.mode">>, equals => <<"write">>}),
    ?assert(Hit(AtomKeys, #{mode => write})).

rule_validation_test() ->
    ?assertError({invalid_rule, missing_tool, _}, ?M:rule_policy([#{decision => allow}])),
    ?assertError({invalid_rule, {bad_decision, perhaps}, _},
                 ?M:rule_policy([#{tool => <<"t">>, decision => perhaps}])),
    ?assertError({invalid_rule, blank_justification, _},
                 ?M:rule_policy([#{tool => <<"t">>, justification => <<"  ">>}])),
    ?assertError({invalid_rule, {predicate_needs_exactly_one_op, _}, _},
                 ?M:rule_policy([#{tool => <<"t">>, where => [#{path => <<"a">>, equals => 1, in => [1]}]}])),
    ?assertError({invalid_rule, {bad_regex, _, _}, _},
                 ?M:rule_policy([#{tool => <<"t">>, where => [#{regex => <<"(">>}]}])),
    ?assertError({invalid_rule, {match_example_missed, _}, _},
                 ?M:rule_policy([#{tool => <<"t">>, where => [#{path => <<"a">>, equals => 1}],
                                   match => [#{<<"a">> => 2}]}])),
    ?assertError({invalid_rule, {not_match_example_hit, _}, _},
                 ?M:rule_policy([#{tool => <<"t">>, where => [#{path => <<"a">>, equals => 1}],
                                   not_match => [#{<<"a">> => 1}]}])),
    ?assertError({invalid_rule, _, _},
                 ?M:rule_policy([#{tool => <<"t">>, where => [#{path => <<"a[x">>, equals => 1}]}])).

glob_test() ->
    ?assert(?M:glob_match(<<"shell*">>, <<"shell_exec">>)),
    ?assert(?M:glob_match(<<"mcp.?s">>, <<"mcp.ls">>)),
    ?assertNot(?M:glob_match(<<"mcp.?s">>, <<"mcpxls">>)),
    ?assertNot(?M:glob_match(<<"shell">>, <<"shell_exec">>)).

hint_policy_test() ->
    Spec = fun(Ann) -> #{name => <<"mcp_t">>, handler => fun(_) -> ok end,
                         metadata => #{annotations => Ann}} end,
    Req = fun(S) -> ?M:tool_request(S, #{}, undefined) end,
    Auto = ?M:hint_policy(#{}),
    ?assertEqual(?M:allow(), Auto(Req(Spec(#{readOnlyHint => true})))),
    ?assertMatch(#{decision := prompt}, Auto(Req(Spec(#{destructiveHint => true})))),
    ?assertMatch(#{decision := prompt}, Auto(Req(Spec(#{})))),
    ?assertEqual(?M:allow(), Auto(Req(Spec(#{<<"destructiveHint">> => false,
                                             <<"openWorldHint">> => false})))),
    %% 不带注解的工具按 sensitive
    ?assertEqual(?M:allow(), Auto(Req(#{name => <<"plain">>, handler => fun(_) -> ok end}))),
    Writes = ?M:hint_policy(#{modes => [{<<"mcp_*">>, writes}]}),
    ?assertMatch(#{decision := prompt, allow_session := false},
                 Writes(Req(Spec(#{destructiveHint => false})))),
    ?assertEqual(?M:allow(), Writes(Req(Spec(#{readOnlyHint => true})))),
    ?assert(?M:requires_approval(#{}, prompt)),
    ?assertNot(?M:requires_approval(#{destructive => true}, approve)),
    Both = ?M:strictest_policy([Auto, fun(_) -> ?M:forbid(<<"x">>) end]),
    ?assertMatch(#{decision := forbid}, Both(Req(Spec(#{readOnlyHint => true})))).

approval_key_test() ->
    ?assertEqual(?M:approval_key(<<"t">>, #{a => 1, b => 2}),
                 ?M:approval_key(<<"t">>, #{<<"b">> => 2, <<"a">> => 1})),
    ?assertNotEqual(?M:approval_key(<<"t">>, #{a => 1}), ?M:approval_key(<<"t">>, #{a => 2})).

%%====================================================================
%% 审批者组合子 / 熔断
%%====================================================================

chain_test() ->
    Abstain = fun(_) -> undefined end,
    Yes = fun(_) -> #{approved => true} end,
    Crash = fun(_) -> error(boom) end,
    ?assertEqual(#{approved => true}, (?M:chain_approver([Abstain, Yes]))(#{})),
    ?assertMatch(#{approved := false, reason := _}, (?M:chain_approver([Abstain]))(#{})),
    ?assertEqual(undefined, (?M:chain_reviewer([Abstain]))(#{})),
    ?assertMatch(#{approved := false}, (?M:chain_approver([Crash, Yes]))(#{})),
    Nested = ?M:chain_approver([?M:chain_reviewer([Abstain]), Yes]),
    ?assertEqual(#{approved => true}, Nested(#{})).

timeout_approver_test() ->
    Slow = ?M:timeout_approver(fun(_) -> timer:sleep(1000), #{approved => true} end, 30),
    ?assertMatch(#{approved := false, timed_out := true}, Slow(#{})),
    Fast = ?M:timeout_approver(fun(_) -> #{approved => true} end, 1000),
    ?assertEqual(#{approved => true}, Fast(#{})),
    Crash = ?M:timeout_approver(fun(_) -> exit(bad) end, 1000),
    ?assertMatch(#{approved := false}, Crash(#{})).

breaker_test() ->
    B0 = ?M:breaker_state(#{max_consecutive => 2, max_recent => 3, window => 4}),
    {B1, false} = ?M:breaker_record(B0, true),
    {B2, false} = ?M:breaker_record(B1, false),        %% 批准清零连拒
    {B3, false} = ?M:breaker_record(B2, true),
    {B4, true} = ?M:breaker_record(B3, true),          %% 连拒 2
    {_B5, false} = ?M:breaker_record(B4, true),        %% 只跳一次
    %% 窗口内累计拒绝
    C0 = ?M:breaker_state(#{max_consecutive => 100, max_recent => 2, window => 3}),
    {C1, false} = ?M:breaker_record(C0, true),
    {C2, false} = ?M:breaker_record(C1, false),
    {_C3, true} = ?M:breaker_record(C2, true).

%%====================================================================
%% filter
%%====================================================================

counting_tool(Name, C, Extra) ->
    maps:merge(#{name => Name, description => <<"t">>, parameters => #{},
                 handler => fun(_A, _Ctx) -> policy_test_llm:bump(C), {ok, <<"ran">>} end},
               Extra).

cc(Filters, Tools) ->
    lists:foldl(fun(T, Acc) -> beamai_chat_client:add_tool(Acc, T) end,
                beamai_chat_client:new(#{}, Filters), Tools).

invoke(CC, Name, Args, Conv) ->
    Ctx = beamai_context:with_conversation_id(beamai_context:new(), Conv),
    beamai_tool_executor:invoke(CC, Name, Args, Ctx).

filter_forbid_and_allow_test() ->
    C = policy_test_llm:counter(),
    F = ?M:filter(#{policy => ?M:rule_policy(shell_rules())}),
    CC = cc([F], [counting_tool(<<"shell">>, C, #{})]),
    {ok, R1, _} = invoke(CC, <<"shell">>, #{<<"argv">> => [<<"rm">>, <<"x">>]}, <<"c">>),
    ?assertEqual(<<"已拒绝执行：禁止删除"/utf8>>, R1),
    ?assertEqual(0, policy_test_llm:count(C)),
    {ok, <<"ran">>, _} = invoke(CC, <<"shell">>, #{<<"argv">> => [<<"ls">>]}, <<"c">>),
    ?assertEqual(1, policy_test_llm:count(C)),
    %% prompt 且没有审批者 → 拒
    {ok, R3, _} = invoke(CC, <<"shell">>, #{<<"argv">> => [<<"git">>, <<"push">>]}, <<"c">>),
    ?assertMatch(<<"已拒绝执行："/utf8, _/binary>>, R3),
    ?assertEqual(1, policy_test_llm:count(C)).

filter_approver_and_session_cache_test() ->
    C = policy_test_llm:counter(),
    Asked = policy_test_llm:counter(),
    Cache = beamai_policy_kv_ets:new(),
    Approver = fun(#{name := <<"deploy">>, reason := undefined}) ->
                       policy_test_llm:bump(Asked),
                       #{approved => true, remember => session}
               end,
    F = ?M:filter(#{approver => Approver, cache => Cache}),
    CC = cc([F], [counting_tool(<<"deploy">>, C, #{sensitive => true})]),
    {ok, <<"ran">>, _} = invoke(CC, <<"deploy">>, #{env => prod}, <<"s1">>),
    {ok, <<"ran">>, _} = invoke(CC, <<"deploy">>, #{env => prod}, <<"s1">>),
    ?assertEqual(1, policy_test_llm:count(Asked)),
    %% 参数不同 / 会话不同 → 再问
    {ok, <<"ran">>, _} = invoke(CC, <<"deploy">>, #{env => dev}, <<"s1">>),
    {ok, <<"ran">>, _} = invoke(CC, <<"deploy">>, #{env => prod}, <<"s2">>),
    ?assertEqual(3, policy_test_llm:count(Asked)),
    ?assertEqual(4, policy_test_llm:count(C)),
    ?assert(?M:is_remembered(Cache, <<"s1">>, <<"deploy">>, #{<<"env">> => prod})),
    ok = beamai_policy_kv_ets:close(Cache).

filter_denial_and_no_session_test() ->
    C = policy_test_llm:counter(),
    Cache = beamai_policy_kv_ets:new(),
    Policy = fun(_) -> (?M:prompt(<<"why">>))#{allow_session => false} end,
    Approver = fun(#{reason := <<"why">>}) -> #{approved => true, remember => session} end,
    F = ?M:filter(#{policy => Policy, approver => Approver, cache => Cache}),
    CC = cc([F], [counting_tool(<<"t">>, C, #{})]),
    {ok, <<"ran">>, _} = invoke(CC, <<"t">>, #{}, <<"s">>),
    %% allow_session=false：不记账
    ?assertNot(?M:is_remembered(Cache, <<"s">>, <<"t">>, #{})),
    Deny = ?M:filter(#{policy => Policy, approver => fun(_) -> #{approved => false,
                                                                 reason => <<"不行"/utf8>>} end}),
    {ok, R, _} = invoke(cc([Deny], [counting_tool(<<"t">>, C, #{})]), <<"t">>, #{}, <<"s">>),
    ?assertEqual(<<"已拒绝执行：不行"/utf8>>, R),
    Timeout = ?M:filter(#{policy => Policy, approver => fun(_) -> #{approved => false,
                                                                    timed_out => true} end}),
    {ok, R2, _} = invoke(cc([Timeout], [counting_tool(<<"t">>, C, #{})]), <<"t">>, #{}, <<"s">>),
    ?assertEqual(<<"已拒绝执行：审批超时"/utf8>>, R2),
    Crash = ?M:filter(#{policy => Policy, approver => fun(_) -> error(oops) end}),
    {ok, R3, _} = invoke(cc([Crash], [counting_tool(<<"t">>, C, #{})]), <<"t">>, #{}, <<"s">>),
    ?assertMatch(<<"已拒绝执行：审批者出错"/utf8, _/binary>>, R3),
    ?assertEqual(1, policy_test_llm:count(C)),
    ok = beamai_policy_kv_ets:close(Cache).

filter_on_prompt_pass_test() ->
    C = policy_test_llm:counter(),
    F = ?M:filter(#{on_prompt => pass}),
    {ok, <<"ran">>, _} = invoke(cc([F], [counting_tool(<<"t">>, C, #{sensitive => true})]),
                                <<"t">>, #{}, <<"s">>),
    ?assertEqual(1, policy_test_llm:count(C)).

breaker_requires_cache_test() ->
    ?assertError({badarg, breaker_requires_cache}, ?M:filter(#{breaker => #{}})).

breaker_stops_turn_test() ->
    C = policy_test_llm:counter(),
    Cache = beamai_policy_kv_ets:new(),
    Self = self(),
    F = ?M:filter(#{approver => fun(_) -> #{approved => false} end, cache => Cache,
                    breaker => #{max_consecutive => 2},
                    on_stop => fun(I) -> Self ! {stopped, I} end}),
    Call = fun(N) -> tool_resp([tool_call(integer_to_binary(N), <<"danger">>, #{n => N})]) end,
    Script = policy_test_llm:scripted([Call(1), Call(2), Call(3), text_resp(<<"never">>)]),
    CC = policy_test_llm:chat_client([F], Script, [counting_tool(<<"danger">>, C,
                                                                 #{sensitive => true})]),
    A = policy_test_llm:agent(CC, #{conversation_id => <<"brk">>}),
    {ok, R, A1} = beamai_agent:run(A, <<"go">>),
    ?assertNotEqual(nomatch, binary:match(maps:get(content, R), <<"本回合已停止"/utf8>>)),
    ?assertEqual(0, policy_test_llm:count(C)),
    receive {stopped, #{by := denial_breaker, conversation_id := <<"brk">>}} -> ok
    after 1000 -> ?assert(false)
    end,
    %% 新 turn 清零：再拒一次不会立刻跳闸
    flush_requests(),
    Script2 = policy_test_llm:scripted([Call(4), text_resp(<<"fine">>)]),
    CC2 = policy_test_llm:chat_client([F], Script2, [counting_tool(<<"danger">>, C,
                                                                   #{sensitive => true})]),
    _ = A1,
    A2 = policy_test_llm:agent(CC2, #{conversation_id => <<"brk">>}),
    ?assertMatch({ok, #{content := <<"fine">>}, _}, beamai_agent:run(A2, <<"again">>)),
    ok = beamai_policy_kv_ets:close(Cache).

confirmation_test() ->
    Cache = beamai_policy_kv_ets:new(),
    #{match := Match} = ?M:confirmation(#{policy => ?M:rule_policy(shell_rules()),
                                          cache => Cache, scope => <<"s">>}),
    ?assertNot(Match(<<"shell">>, #{<<"argv">> => [<<"ls">>]}, undefined)),
    ?assert(Match(<<"shell">>, #{<<"argv">> => [<<"rm">>]}, undefined)),
    Push = #{<<"argv">> => [<<"git">>, <<"push">>]},
    ?assert(Match(<<"shell">>, Push, undefined)),
    ok = ?M:remember(Cache, <<"s">>, <<"shell">>, Push),
    ?assertNot(Match(<<"shell">>, Push, undefined)),
    ok = beamai_policy_kv_ets:close(Cache).

confirmation_pauses_agent_test() ->
    C = policy_test_llm:counter(),
    Conf = ?M:confirmation(#{}),
    Script = policy_test_llm:scripted([tool_resp([tool_call(<<"1">>, <<"t">>, #{})]),
                                       text_resp(<<"done">>)]),
    CC = policy_test_llm:chat_client([], Script, [counting_tool(<<"t">>, C, #{sensitive => true})]),
    A = policy_test_llm:agent(CC, #{confirmation => Conf}),
    ?assertEqual(interrupt, element(1, beamai_agent:run(A, <<"go">>))),
    ?assertEqual(0, policy_test_llm:count(C)).

approve_fun_test() ->
    Fun = ?M:approve_fun(#{approver => fun(#{name := N}) -> #{approved => N =:= <<"ok">>} end}),
    ?assert(Fun(<<"ok">>, #{})),
    ?assertNot(Fun(<<"no">>, #{})),
    ?assertNot((?M:approve_fun(#{}))(<<"ok">>, #{})).

flush_requests() -> receive {llm_request, _, _} -> flush_requests() after 0 -> ok end.
