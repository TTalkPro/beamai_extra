-module(beamai_policy_compaction_tests).

-include_lib("eunit/include/eunit.hrl").

-define(M, beamai_policy_compaction).

%%====================================================================
%% 辅助
%%====================================================================

txt(I, N) -> iolist_to_binary([<<"msg-">>, integer_to_binary(I), <<" ">>, binary:copy(<<"w">>, N)]).

user(I) -> #{role => user, content => txt(I, 2000)}.
asst(I) -> #{role => assistant, content => txt(I, 2000)}.
call(I) ->
    Id = <<"call", (integer_to_binary(I))/binary>>,
    #{role => assistant, content => null,
      tool_calls => [#{id => Id, type => function,
                       function => #{name => <<"read">>, arguments => #{<<"i">> => I}}}]}.
result(I) ->
    #{role => tool, tool_call_id => <<"call", (integer_to_binary(I))/binary>>,
      content => txt(I, 2000)}.

convo(N) -> lists:append([[user(I), call(I), result(I), asst(I)] || I <- lists:seq(1, N)]).

budget() ->
    #{context_window => 8000, keep_min_tokens => 1000, keep_max_tokens => 3000,
      keep_min_text => 2}.

%% 摘要器：计数 + 固定摘要
counting_summarizer(Counter) ->
    fun(_Transcript) -> policy_test_llm:bump(Counter), <<"SUMMARY-TEXT">> end.

%% 没有孤儿工具结果：每条 tool 消息前面都能找到发起它的调用
paired(Msgs) ->
    {_, Ok} = lists:foldl(
                fun(#{role := tool, tool_call_id := Id}, {Seen, Ok}) ->
                        {Seen, Ok andalso lists:member(Id, Seen)};
                   (#{tool_calls := TCs}, {Seen, Ok}) ->
                        {[maps:get(id, TC) || TC <- TCs] ++ Seen, Ok};
                   (_, Acc) -> Acc
                end, {[], true}, Msgs),
    Ok.

ctx(Conv) -> beamai_context:with_conversation_id(beamai_context:new(), Conv).

capture_llm() ->
    Self = self(),
    fun(Msgs, _Opts) ->
        Self ! {sent, Msgs},
        {ok, #{content => <<"ok">>, tool_calls => [], finish_reason => <<"stop">>,
               usage => #{input_tokens => 100, output_tokens => 1, total_tokens => 101}}}
    end.

sent() -> receive {sent, M} -> M after 1000 -> error(no_request) end.

flush() -> receive {sent, _} -> flush() after 0 -> ok end.

%%====================================================================
%% 纯函数
%%====================================================================

threshold_test() ->
    ?assertEqual(75000, ?M:threshold(#{context_window => 100000})),
    ?assertEqual(500000, ?M:threshold(#{context_window => 1000000, trigger_ratio => 0.5})),
    %% 地板 64k 顶出 50k 窗口 → 0.85
    ?assertEqual(42500, ?M:threshold(#{context_window => 50000})),
    ?assertEqual(1, ?M:threshold(#{context_window => 0})),
    ?assertEqual(75000, ?M:threshold(?M:default_budget())).

forbidden_cuts_test() ->
    Msgs = [user(1), call(1), result(1), asst(1)],
    ?assertEqual(#{2 => true}, ?M:forbidden_cuts(Msgs)),
    %% 孤儿结果不设限
    ?assertEqual(#{}, ?M:forbidden_cuts([user(1), result(9)])).

find_safe_cut_never_splits_test() ->
    Msgs = convo(6),
    F = ?M:forbidden_cuts(Msgs),
    Cut = ?M:find_safe_cut(Msgs, 0, budget()),
    ?assert(is_integer(Cut)),
    ?assertNot(maps:is_key(Cut, F)),
    ?assert(paired(lists:nthtail(Cut, Msgs))),
    ?assertEqual(undefined, ?M:find_safe_cut(Msgs, length(Msgs), budget())).

micro_compact_test() ->
    Msgs = convo(8),
    M1 = ?M:micro_compact(Msgs, 2, 100),
    Tools = [C || #{role := tool, content := C} <- M1],
    ?assertEqual(6, length([C || C <- Tools, C =:= <<"[旧工具结果已清理]"/utf8>>])),
    Kept = [C || C <- Tools, C =/= <<"[旧工具结果已清理]"/utf8>>],
    ?assertEqual(2, length(Kept)),
    [?assert(length(unicode:characters_to_list(C)) =< 100) || C <- Kept],
    ?assertEqual(length(Msgs), length(M1)),
    ?assertEqual(M1, ?M:micro_compact(M1, 2, 100)).

compact_none_test() ->
    Msgs = convo(1),
    ?assertMatch(#{kind := none}, ?M:compact(Msgs, 1000000, #{})).

compact_summary_keeps_pairs_test() ->
    C = policy_test_llm:counter(),
    R = ?M:compact(convo(10), ?M:threshold(budget()),
                   #{budget => budget(), summarizer => counting_summarizer(C)}),
    ?assertMatch(#{kind := summary}, R),
    #{messages := [First | _] = Out, before := B, 'after' := A} = R,
    ?assert(?M:is_summary(First)),
    ?assertNotEqual(nomatch, binary:match(maps:get(content, First), <<"SUMMARY-TEXT">>)),
    ?assert(A < B),
    ?assert(paired(Out)),
    ?assertEqual(1, policy_test_llm:count(C)).

compact_summary_failure_drops_test() ->
    R = ?M:compact(convo(10), ?M:threshold(budget()),
                   #{budget => budget(), summarizer => fun(_) -> error(boom) end}),
    ?assertMatch(#{kind := drop, summary_failed := true}, R),
    #{messages := Out, 'after' := A} = R,
    ?assert(A < ?M:threshold(budget())),
    ?assert(paired(Out)).

compact_without_summarizer_drops_test() ->
    R = ?M:compact(convo(10), ?M:threshold(budget()), #{budget => budget()}),
    ?assertMatch(#{kind := drop}, R),
    ?assertNot(maps:is_key(summary_failed, R)).

render_transcript_test() ->
    T = ?M:render_transcript([user(1), call(1), result(1),
                              ?M:summary_message(<<"old">>)]),
    ?assertNotEqual(nomatch, binary:match(T, <<"调用 read"/utf8>>)),
    ?assertNotEqual(nomatch, binary:match(T, <<"tool(">>)),
    ?assertNotEqual(nomatch, binary:match(T, <<"summary: ">>)).

default_overflow_test() ->
    ?assert(?M:default_overflow({http_error, 400, <<"{\"error\":\"context_length_exceeded\"}">>})),
    ?assert(?M:default_overflow({http_error, 413, <<>>})),
    ?assert(?M:default_overflow(#{'__llm_error__' => true, status => 400, type => client_error,
                                  message => <<"Bad">>, raw => {http_error, 400,
                                  <<"prompt is too long: 210000 tokens">>}})),
    ?assertNot(?M:default_overflow({http_error, 429, <<"slow down">>})),
    ?assertNot(?M:default_overflow(#{response => #{content => <<"context length">>},
                                     context => x})),
    ?assert(?M:default_overflow(#{response => #{raw => #{<<"choices">> =>
                                       [#{<<"finish_reason">> => <<"model_context_window_exceeded">>}]}},
                                  context => x})).

chat_model_summarizer_with_mock_provider_test() ->
    S = ?M:chat_model_summarizer(beamai_chat_model:create(mock, #{})),
    ?assertEqual(<<"This is a mock response.">>, S(<<"transcript">>)),
    Bad = ?M:chat_model_summarizer(policy_test_llm:config(fun(_, _) -> {error, x} end)),
    ?assertEqual(undefined, Bad(<<"t">>)).

%%====================================================================
%% filter
%%====================================================================

filter_summarizes_once_then_uses_cache_test() ->
    flush(),
    C = policy_test_llm:counter(),
    Self = self(),
    F = ?M:filter(#{budget => budget(), summarizer => counting_summarizer(C),
                    on_compaction => fun(I) -> Self ! {compaction, I} end}),
    CC = policy_test_llm:chat_client([F], capture_llm()),
    Msgs = convo(10),
    {ok, _, Ctx1} = beamai_chat_client:invoke_chat(CC, Msgs, #{context => ctx(<<"c1">>)}),
    S1 = sent(),
    ?assert(?M:is_summary(hd(S1))),
    ?assert(length(S1) < length(Msgs)),
    ?assert(paired(S1)),
    receive {compaction, #{kind := summary, conversation_id := <<"c1">>}} -> ok
    after 1000 -> ?assert(false)
    end,
    %% 下一轮：历史前缀没变 → 直接用缓存的摘要，摘要器不再被调
    Msgs2 = Msgs ++ [user(11)],
    {ok, _, _} = beamai_chat_client:invoke_chat(CC, Msgs2, #{context => Ctx1}),
    S2 = sent(),
    ?assert(?M:is_summary(hd(S2))),
    ?assertEqual(user(11), lists:last(S2)),
    ?assertEqual(1, policy_test_llm:count(C)).

filter_store_shares_cache_across_instances_test() ->
    flush(),
    C = policy_test_llm:counter(),
    Store = beamai_policy_kv_ets:new(),
    Mk = fun() ->
             F = ?M:filter(#{budget => budget(), summarizer => counting_summarizer(C),
                             store => Store}),
             policy_test_llm:chat_client([F], capture_llm())
         end,
    Msgs = convo(10),
    {ok, _, _} = beamai_chat_client:invoke_chat(Mk(), Msgs, #{context => ctx(<<"s">>)}),
    _ = sent(),
    %% 新的 filter 实例（新 context，相当于新 turn）共用 store：命中缓存
    {ok, _, _} = beamai_chat_client:invoke_chat(Mk(), Msgs ++ [user(11)],
                                                #{context => ctx(<<"s">>)}),
    ?assert(?M:is_summary(hd(sent()))),
    ?assertEqual(1, policy_test_llm:count(C)),
    ?assertMatch({ok, #{cache := #{prefix_n := _}, failures := 0}},
                 beamai_policy_kv:get(Store, {beamai_policy_compaction, <<"s">>})),
    ok = beamai_policy_kv_ets:close(Store).

filter_disables_summarizer_after_failures_test() ->
    flush(),
    C = policy_test_llm:counter(),
    Store = beamai_policy_kv_ets:new(),
    Failing = fun(_) -> policy_test_llm:bump(C), undefined end,
    F = ?M:filter(#{budget => budget(), summarizer => Failing, store => Store}),
    CC = policy_test_llm:chat_client([F], capture_llm()),
    [begin
         {ok, _, _} = beamai_chat_client:invoke_chat(CC, convo(10), #{context => ctx(<<"f">>)}),
         Sent = sent(),
         ?assert(paired(Sent)),
         ?assert(length(Sent) < 40)
     end || _ <- lists:seq(1, 5)],
    ?assertEqual(3, policy_test_llm:count(C)),
    ok = beamai_policy_kv_ets:close(Store).

filter_write_back_test() ->
    flush(),
    Self = self(),
    WB = fun(Conv, Compacted, Original) -> Self ! {write_back, Conv, Compacted, Original} end,
    F = ?M:filter(#{budget => budget(), summarizer => fun(_) -> <<"S">> end, write_back => WB}),
    CC = policy_test_llm:chat_client([F], capture_llm()),
    Msgs = convo(10),
    {ok, _, _} = beamai_chat_client:invoke_chat(CC, Msgs, #{context => ctx(<<"w">>)}),
    receive
        {write_back, <<"w">>, Compacted, Msgs} -> ?assert(?M:is_summary(hd(Compacted)))
    after 1000 -> ?assert(false)
    end,
    %% 无会话 id：不写回
    {ok, _, _} = beamai_chat_client:invoke_chat(CC, Msgs, #{context => beamai_context:new()}),
    receive {write_back, _, _, _} -> ?assert(false) after 100 -> ok end.

store_write_back_test() ->
    {ok, _} = beamai_chat_memory_ets:start_link(policy_compaction_wb_store),
    Mem = beamai_chat_memory_ets:handle(policy_compaction_wb_store),
    ok = beamai_chat_memory:mem_add(Mem, <<"c">>, convo(3)),
    WB = ?M:store_write_back(Mem),
    ok = WB(<<"c">>, [user(99)], convo(3)),
    ?assertEqual([user(99)], beamai_chat_memory:mem_get(Mem, <<"c">>)).

filter_recovers_from_overflow_test() ->
    flush(),
    Self = self(),
    Calls = policy_test_llm:counter(),
    Script = fun(Msgs, _Opts) ->
                 Self ! {sent, Msgs},
                 case policy_test_llm:bump(Calls) of
                     1 -> {error, {http_error, 400, <<"maximum context length exceeded">>}};
                     _ -> {ok, #{content => <<"ok">>, tool_calls => [],
                                 finish_reason => <<"stop">>}}
                 end
             end,
    %% 窗口很大：正常不会压；超长后强压重发一次
    F = ?M:filter(#{budget => (budget())#{context_window => 10000000},
                    on_compaction => fun(I) -> Self ! {compaction, I} end}),
    CC = policy_test_llm:chat_client([F], Script),
    Msgs = convo(6),
    ?assertMatch({ok, #{content := <<"ok">>}, _},
                 beamai_chat_client:invoke_chat(CC, Msgs, #{context => ctx(<<"o">>)})),
    S1 = sent(),
    S2 = sent(),
    ?assertEqual(Msgs, S1),
    ?assert(beamai_policy_tokens:estimate_messages(S2) < beamai_policy_tokens:estimate_messages(S1)),
    ?assert(paired(S2)),
    ?assertEqual(2, policy_test_llm:count(Calls)),
    receive {compaction, #{kind := overflow_recovery}} -> ok after 1000 -> ?assert(false) end.

filter_overflow_not_compressible_rethrows_test() ->
    flush(),
    Script = fun(_Msgs, _Opts) -> {error, {http_error, 400, <<"context_length_exceeded">>}} end,
    F = ?M:filter(#{}),
    CC = policy_test_llm:chat_client([F], Script),
    ?assertMatch({error, {http_error, 400, _}},
                 beamai_chat_client:invoke_chat(CC, [#{role => user, content => <<"hi">>}],
                                                #{context => ctx(<<"x">>)})).

filter_other_errors_untouched_test() ->
    Calls = policy_test_llm:counter(),
    Script = fun(_M, _O) -> policy_test_llm:bump(Calls), {error, {http_error, 500, <<"oops">>}} end,
    CC = policy_test_llm:chat_client([?M:filter(#{})], Script),
    ?assertMatch({error, {http_error, 500, _}},
                 beamai_chat_client:invoke_chat(CC, convo(3), #{context => ctx(<<"e">>)})),
    ?assertEqual(1, policy_test_llm:count(Calls)).

%% beamai 3.0 的 context_overflow 错误类型（如 400 + 厂商码）直接认作超长
default_overflow_llm_error_type_test() ->
    %% 文案里没有任何超长关键词：只能靠类型判出来
    E = #{'__llm_error__' => true, type => context_overflow, status => 400,
          message => <<"code 1261">>, retryable => false},
    ?assert(beamai_policy_compaction:default_overflow(E)),
    ?assertNot(beamai_policy_compaction:default_overflow(E#{type => rate_limit, status => 429})),
    %% 经 beamai_llm_error 归一的厂商码同样认得
    Body = <<"{\"error\":{\"code\":\"context_length_exceeded\",\"message\":\"x\"}}">>,
    ?assertEqual(context_overflow, beamai_llm_error:type(beamai_llm_error:from_reason({http_error, 400, Body}, openai))).
