%%%-------------------------------------------------------------------
%%% @doc 失败保护（tool_guard）与死循环提醒（dead_loop）端到端测试：真 beamai_agent +
%%% 脚本化假 LLM。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_policy_dead_loop_tests).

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
%% dead_loop
%%====================================================================

ok_tool(Name) -> tool(Name, fun(_A, _Ctx) -> {ok, <<"same">>} end).

dead_loop_reminds_next_request_only_test() ->
    flush(),
    DL = beamai_policy_dead_loop:filter(#{}),
    Script = policy_test_llm:scripted(
               lists:duplicate(5, tool_resp([tool_call(<<"l">>, <<"ls">>, #{})]))
               ++ [text_resp(<<"end">>)]),
    CC = policy_test_llm:chat_client([DL], Script, [ok_tool(<<"ls">>)]),
    {ok, R, _} = beamai_agent:run(policy_test_llm:agent(CC, #{}), <<"go">>),
    ?assertEqual(<<"end">>, maps:get(content, R)),
    Reqs = requests(),
    Reminder = <<"打转"/utf8>>,
    %% 4 轮同指纹之后，第 5 次请求末尾挂了提醒；之前没有，之后也不再带（不落进消息序列）
    {5, M5} = lists:keyfind(5, 1, Reqs),
    #{content := Last} = lists:last(M5),
    ?assertNotEqual(nomatch, binary:match(Last, Reminder)),
    [?assertNot(has_text(M, Reminder)) || {N, M} <- Reqs, N =/= 5].

dead_loop_progress_clears_test() ->
    flush(),
    DL = beamai_policy_dead_loop:filter(#{writes => [<<"write">>]}),
    Both = tool_resp([tool_call(<<"l">>, <<"ls">>, #{}), tool_call(<<"w">>, <<"write">>, #{})]),
    Script = policy_test_llm:scripted(lists:duplicate(5, Both) ++ [text_resp(<<"end">>)]),
    CC = policy_test_llm:chat_client([DL], Script, [ok_tool(<<"ls">>), ok_tool(<<"write">>)]),
    {ok, _, _} = beamai_agent:run(policy_test_llm:agent(CC, #{}), <<"go">>),
    [?assertNot(has_text(M, <<"打转"/utf8>>)) || {_, M} <- requests()].

round_print_test() ->
    P1 = beamai_policy_dead_loop:round_print([#{name => <<"b">>, args => #{y => 1, x => 2}},
                                              #{name => <<"a">>, args => #{}}]),
    P2 = beamai_policy_dead_loop:round_print([#{name => <<"a">>, args => #{}},
                                              #{name => <<"b">>, args => #{<<"x">> => 2, y => 1}}]),
    ?assertEqual(P1, P2),
    Long = beamai_policy_dead_loop:round_print(
             [#{name => <<"z">>, args => #{t => binary:copy(<<"中"/utf8>>, 300)}}]),
    ?assertEqual(100, length(unicode:characters_to_list(Long))).

