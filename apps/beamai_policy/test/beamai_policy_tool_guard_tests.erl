%%%-------------------------------------------------------------------
%%% @doc 失败保护（tool_guard）与死循环提醒（dead_loop）端到端测试：真 beamai_agent +
%%% 脚本化假 LLM。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_policy_tool_guard_tests).

-include_lib("eunit/include/eunit.hrl").
-compile([nowarn_unused_function]).

-import(policy_test_llm, [tool_call/3, tool_resp/1, text_resp/1]).

%%====================================================================
%% 辅助
%%====================================================================

tool(Name, Handler) ->
    #{name => Name, description => <<"t">>, parameters => #{}, handler => Handler}.

failing_tool(Counter) ->
    tool(<<"bad">>, fun(_Args, _Ctx) ->
                        policy_test_llm:bump(Counter),
                        {error, <<"boom">>}
                    end).

%% 每轮都用同一组参数调同一个工具
always_call(Name, Args) ->
    C = policy_test_llm:counter(),
    Self = self(),
    fun(Msgs, _Opts) ->
        N = policy_test_llm:bump(C),
        Self ! {llm_request, N, Msgs},
        tool_resp([tool_call(<<"c", (integer_to_binary(N))/binary>>, Name, Args)])
    end.

requests() -> requests([]).
requests(Acc) ->
    receive {llm_request, N, Msgs} -> requests([{N, Msgs} | Acc])
    after 0 -> lists:reverse(Acc)
    end.

flush() -> receive {llm_request, _, _} -> flush() after 0 -> ok end.

contents(Msgs) -> [C || #{content := C} <- Msgs, is_binary(C)].

has_text(Msgs, Needle) ->
    lists:any(fun(C) -> binary:match(C, Needle) =/= nomatch end, contents(Msgs)).

%%====================================================================
%% tool_guard
%%====================================================================

repeat_note_then_stop_test() ->
    flush(),
    Calls = policy_test_llm:counter(),
    Self = self(),
    Guard = beamai_policy_tool_guard:filter(#{disable_threshold => 0,
                                              on_stop => fun(I) -> Self ! {stopped, I} end}),
    CC = policy_test_llm:chat_client([Guard], always_call(<<"bad">>, #{x => 1}),
                                     [failing_tool(Calls)]),
    A = policy_test_llm:agent(CC, #{max_iterations => 10}),
    {ok, Result, _} = beamai_agent:run(A, <<"go">>),
    %% 第 4 次同参失败 ⇒ 停回合，最终答复就是停止说明
    Content = maps:get(content, Result),
    ?assertNotEqual(nomatch, binary:match(Content, <<"本回合到此为止"/utf8>>)),
    ?assertEqual(4, policy_test_llm:count(Calls)),
    Reqs = requests(),
    ?assertEqual(4, length(Reqs)),
    %% 第 4 次请求里，第 3 条工具结果已换成「别再原样重试」+ 原报错
    {4, Msgs4} = lists:last(Reqs),
    ?assert(has_text(Msgs4, <<"这是第 3 次"/utf8>>)),
    ?assert(has_text(Msgs4, <<"boom">>)),
    ?assertNot(has_text(Msgs4, <<"这是第 2 次"/utf8>>)),
    receive {stopped, #{by := tool_guard}} -> ok after 1000 -> ?assert(false) end.

gate_after_consecutive_failures_test() ->
    flush(),
    Calls = policy_test_llm:counter(),
    Guard = beamai_policy_tool_guard:filter(#{repeat_limit => 0, disable_threshold => 2}),
    Script = policy_test_llm:scripted(
               [tool_resp([tool_call(<<"a">>, <<"bad">>, #{x => 1})]),
                tool_resp([tool_call(<<"b">>, <<"bad">>, #{x => 2})]),
                tool_resp([tool_call(<<"c">>, <<"bad">>, #{x => 3})]),
                text_resp(<<"gave up">>)]),
    CC = policy_test_llm:chat_client([Guard], Script, [failing_tool(Calls)]),
    {ok, R, _} = beamai_agent:run(policy_test_llm:agent(CC, #{}), <<"go">>),
    ?assertEqual(<<"gave up">>, maps:get(content, R)),
    %% 第 3 次被门禁拦下，没有执行
    ?assertEqual(2, policy_test_llm:count(Calls)),
    {4, Msgs4} = lists:last(requests()),
    ?assert(has_text(Msgs4, <<"本回合已停用"/utf8>>)).

success_resets_counts_test() ->
    flush(),
    C = policy_test_llm:counter(),
    Flaky = tool(<<"flaky">>, fun(_A, _Ctx) ->
                                  case policy_test_llm:bump(C) of
                                      3 -> {ok, <<"fine">>};
                                      _ -> {error, <<"nope">>}
                                  end
                              end),
    Call = tool_resp([tool_call(<<"x">>, <<"flaky">>, #{k => 1})]),
    Script = policy_test_llm:scripted([Call, Call, Call, Call, Call, text_resp(<<"ok">>)]),
    Guard = beamai_policy_tool_guard:filter(#{repeat_limit => 3, disable_threshold => 3}),
    CC = policy_test_llm:chat_client([Guard], Script, [Flaky]),
    {ok, R, _} = beamai_agent:run(policy_test_llm:agent(CC, #{}), <<"go">>),
    ?assertEqual(<<"ok">>, maps:get(content, R)),
    ?assertEqual(5, policy_test_llm:count(C)),
    {6, Msgs6} = lists:last(requests()),
    ?assertNot(has_text(Msgs6, <<"不要再原样重试"/utf8>>)),
    ?assertNot(has_text(Msgs6, <<"本回合已停用"/utf8>>)).

reported_failures_remind_without_gating_test() ->
    flush(),
    C = policy_test_llm:counter(),
    Biz = tool(<<"biz">>, fun(_A, _Ctx) -> policy_test_llm:bump(C), {ok, <<"FAIL: rejected">>} end),
    Mk = fun(N) -> tool_resp([tool_call(integer_to_binary(N), <<"biz">>, #{n => N})]) end,
    Script = policy_test_llm:scripted([Mk(1), Mk(2), Mk(3), Mk(4), text_resp(<<"done">>)]),
    Classify = fun(#{error := _}) -> raised;
                  (#{result := Res}) ->
                       case binary:match(Res, <<"FAIL">>) of
                           nomatch -> success;
                           _ -> reported
                       end
               end,
    Guard = beamai_policy_tool_guard:filter(#{classify => Classify, report_threshold => 3,
                                              disable_threshold => 1}),
    CC = policy_test_llm:chat_client([Guard], Script, [Biz]),
    {ok, _, _} = beamai_agent:run(policy_test_llm:agent(CC, #{}), <<"go">>),
    %% 业务失败不进门禁：4 次全执行（disable_threshold=1 也没拦）
    ?assertEqual(4, policy_test_llm:count(C)),
    {5, Msgs5} = lists:last(requests()),
    Notes = [X || X <- contents(Msgs5), binary:match(X, <<"已连续失败 3 次"/utf8>>) =/= nomatch],
    ?assertEqual(1, length(Notes)).

default_classify_test() ->
    ?assertEqual(failure, beamai_policy_tool_guard:default_classify(#{error => #{}})),
    ?assertEqual(success, beamai_policy_tool_guard:default_classify(#{result => <<"x">>})),
    ?assertEqual(#{repeats => #{}, fails => #{}, any => #{}},
                 beamai_policy_tool_guard:state(beamai_context:new())).

loop_helpers_test() ->
    ?assertEqual(beamai_policy_loop:fingerprint(<<"t">>, #{a => 1, b => #{c => 2}}),
                 beamai_policy_loop:fingerprint(t, #{<<"b">> => #{<<"c">> => 2}, <<"a">> => 1})),
    Msgs = [#{role => assistant, content => null},
            #{role => tool, tool_call_id => <<"1">>, content => <<"old">>}],
    ?assertMatch([_, #{content := <<"new">>}],
                 beamai_policy_loop:rewrite_tool_result(Msgs, <<"1">>, <<"new">>)),
    ?assertEqual(<<>>, beamai_policy_loop:scope(beamai_context:new())),
    #{status := final, response := Resp} =
        beamai_policy_loop:stop_step(#{status => continue, messages => [], context => x,
                                       tool_calls_made => []}, <<"stop">>, me),
    ?assertEqual(<<"stop">>, beamai_chat_response:content(Resp)),
    ?assertEqual([b], beamai_policy_loop:new_calls(#{tool_calls_made => [a]},
                                                   #{tool_calls_made => [a, b]})).
