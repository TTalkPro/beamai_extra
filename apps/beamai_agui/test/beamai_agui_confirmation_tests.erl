%%%-------------------------------------------------------------------
%%% @doc 确认暂停（beamai 2.2.0 `interrupt_type = confirmation`）走 AG-UI
%%%
%%% 模型一批调了两个标了 `requires_confirmation` 的工具：上游整批停下，两个都
%%% 待确认。AG-UI 这边应当是**两条** interrupt（各自的 tool-call id），续跑时
%%% `resume[]` 逐条答复；少答一条就整次不认（`RUN_ERROR code=missing_decisions`），
%%% 暂停原样保留。
%%%
%%% 与 beamai_agui_resume_tests 同一套路：两次 `beamai_agui_runner:run/3` 之间
%%% 只隔着 pause store。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_agui_confirmation_tests).

-include_lib("eunit/include/eunit.hrl").

%%====================================================================
%% 夹具
%%====================================================================

setup() ->
    {ok, Pid} = beamai_pause_store_ets:start_link(beamai_agui_thread:store_name()),
    Pid.

cleanup(Pid) ->
    unlink(Pid),
    MRef = erlang:monitor(process, Pid),
    exit(Pid, shutdown),
    receive {'DOWN', MRef, process, Pid, _} -> ok
    after 1000 -> erlang:demonitor(MRef, [flush]), ok
    end.

confirmation_test_() ->
    {setup, fun setup/0, fun cleanup/1,
     [fun two_pending_calls_emit_two_interrupts/0,
      fun resume_with_both_decisions_continues/0,
      fun resume_missing_one_decision_errors/0,
      fun bulk_decision_still_works/0]}.

%%====================================================================
%% 辅助
%%====================================================================

tc(Id, Name, Args) ->
    #{id => Id, type => <<"function">>,
      function => #{name => Name, arguments => Args}}.

%% mock：首轮一批调两次 rm（都要确认），之后给最终答案
mock_llm() ->
    CC = counters:new(1, []),
    meck:new(beamai_chat_model, [passthrough]),
    meck:expect(beamai_chat_model, stream_chat,
        fun(_Config, _Messages, _RawCb, Opts) ->
            counters:add(CC, 1, 1),
            TokenCb = maps:get(on_llm_new_token, Opts),
            case counters:get(CC, 1) of
                1 ->
                    {ok, beamai_chat_response:new(
                        #{content => null,
                          tool_calls => [tc(<<"c1">>, <<"rm">>, <<"{\"path\":\"a\"}">>),
                                         tc(<<"c2">>, <<"rm">>, <<"{\"path\":\"b\"}">>)],
                          finish_reason => <<"tool_calls">>})};
                _ ->
                    TokenCb(<<"done">>, #{}),
                    {ok, beamai_chat_response:new(
                        #{content => <<"done">>, finish_reason => <<"stop">>})}
            end
        end),
    CC.

%% 工厂：rm 是**真工具**、标了 requires_confirmation；执行时把参数报给测试进程
factory() ->
    Self = self(),
    fun(_Input, RuntimeCfg) ->
        K0 = beamai_chat_client:add_chat_model(beamai_chat_client:new(),
                                               beamai_chat_model:create(mock, #{})),
        K = beamai_chat_client:add_tool(
              K0, #{name => <<"rm">>, parameters => #{},
                    requires_confirmation => true,
                    handler => fun(Args, _C) ->
                                   Path = maps:get(<<"path">>, Args, undefined),
                                   Self ! {removed, Path},
                                   {ok, <<"REMOVED ", Path/binary>>}
                               end}),
        beamai_agent:new(maps:merge(#{chat_client => K, memory => false}, RuntimeCfg))
    end.

user_msg(Text) -> #{<<"role">> => <<"user">>, <<"content">> => Text}.

input(Thread, Extra) ->
    {ok, Input} = beamai_agui_types:parse_run_input(
                    maps:merge(#{<<"threadId">> => Thread,
                                 <<"messages">> => [user_msg(<<"go">>)]}, Extra)),
    Input.

collect() ->
    receive {ev, Ev} -> [Ev | collect()] after 0 -> [] end.

run(Input) ->
    Self = self(),
    ok = beamai_agui_runner:run(Input, factory(), fun(Ev) -> Self ! {ev, Ev}, ok end),
    collect().

of_type(Type, Events) -> [E || E <- Events, maps:get(<<"type">>, E) =:= Type].

removed() ->
    receive {removed, P} -> [P | removed()] after 0 -> [] end.

%% @private 跑到确认暂停，返回 interrupts[]
pause_at(Thread) ->
    Ev = run(input(Thread, #{})),
    [Finished] = of_type(<<"RUN_FINISHED">>, Ev),
    Outcome = maps:get(<<"outcome">>, Finished),
    ?assertEqual(<<"interrupt">>, maps:get(<<"type">>, Outcome)),
    maps:get(<<"interrupts">>, Outcome).

decision(Id, Decision) ->
    #{<<"interruptId">> => Id, <<"status">> => <<"resolved">>,
      <<"payload">> => #{<<"decision">> => Decision}}.

%%====================================================================
%% 用例
%%====================================================================

%% 两个待确认调用 → 两条 interrupt，各带自己的 id / 工具名 / 参数
two_pending_calls_emit_two_interrupts() ->
    Thread = <<"t-confirm-emit">>,
    _CC = mock_llm(),
    try
        Interrupts = pause_at(Thread),
        ?assertEqual([<<"c1">>, <<"c2">>], [maps:get(<<"id">>, I) || I <- Interrupts]),
        ?assertEqual([<<"c1">>, <<"c2">>], [maps:get(<<"toolCallId">>, I) || I <- Interrupts]),
        [M1, M2] = [maps:get(<<"metadata">>, I) || I <- Interrupts],
        ?assertEqual(<<"approval">>, maps:get(<<"kind">>, M1)),
        ?assertEqual(<<"confirmation">>, maps:get(<<"interruptType">>, M1)),
        ?assertEqual(#{<<"name">> => <<"rm">>, <<"args">> => #{<<"path">> => <<"a">>}},
                     maps:get(<<"pendingTool">>, M1)),
        ?assertEqual(#{<<"name">> => <<"rm">>, <<"args">> => #{<<"path">> => <<"b">>}},
                     maps:get(<<"pendingTool">>, M2)),
        %% 审批那张 schema：要一个决定
        [I1 | _] = Interrupts,
        ?assertEqual([<<"decision">>],
                     maps:get(<<"required">>, maps:get(<<"responseSchema">>, I1))),
        %% 整批一个都没执行
        ?assertEqual([], removed()),
        %% 暂停落库，且认得出是确认暂停
        {ok, Snapshot} = beamai_agui_thread:pending(Thread),
        {ok, Pending} = beamai_agui_thread:confirmation_calls(Snapshot),
        ?assertEqual(2, length(Pending))
    after
        beamai_agui_thread:clear(Thread),
        meck:unload(beamai_chat_model)
    end.

%% 两条都答：批准的真执行，拒绝的补一条拒绝结果，run 跑到终态
resume_with_both_decisions_continues() ->
    Thread = <<"t-confirm-both">>,
    _CC = mock_llm(),
    try
        _ = pause_at(Thread),
        Reject = #{<<"interruptId">> => <<"c2">>, <<"status">> => <<"resolved">>,
                   <<"payload">> => #{<<"decision">> => <<"rejected">>,
                                      <<"message">> => <<"keep b">>}},
        Ev = run(input(Thread, #{<<"resume">> => [decision(<<"c1">>, <<"approved">>),
                                                    Reject]})),
        ?assertEqual([], of_type(<<"RUN_ERROR">>, Ev)),
        Results = maps:from_list([{maps:get(<<"toolCallId">>, R), maps:get(<<"content">>, R)}
                                  || R <- of_type(<<"TOOL_CALL_RESULT">>, Ev)]),
        ?assertEqual(<<"REMOVED a">>, maps:get(<<"c1">>, Results)),
        ?assertEqual(<<"已拒绝执行：keep b"/utf8>>, maps:get(<<"c2">>, Results)),
        %% 模型那一侧收到的拒绝结果与客户端看到的是同一段文字（上游 v2.2.1 修了 /utf8）
        ?assertEqual(maps:get(<<"c2">>, Results), model_tool_result(<<"c2">>)),
        %% 只执行了批准的那个
        ?assertEqual([<<"a">>], removed()),
        [Finished] = of_type(<<"RUN_FINISHED">>, Ev),
        ?assertNot(maps:is_key(<<"outcome">>, Finished)
                   andalso maps:get(<<"type">>, maps:get(<<"outcome">>, Finished)) =:= <<"interrupt">>),
        ?assertEqual(none, beamai_agui_thread:pending(Thread))
    after
        beamai_agui_thread:clear(Thread),
        meck:unload(beamai_chat_model)
    end.

%% 只答了一条：RUN_ERROR(code=missing_decisions) 列出缺的 id，什么都不执行，
%% 暂停原样保留 —— 补齐再来一次照样能跑完
resume_missing_one_decision_errors() ->
    Thread = <<"t-confirm-missing">>,
    _CC = mock_llm(),
    try
        _ = pause_at(Thread),
        Ev = run(input(Thread, #{<<"resume">> => [decision(<<"c1">>, <<"approved">>)]})),
        [Err] = of_type(<<"RUN_ERROR">>, Ev),
        ?assertEqual(<<"missing_decisions">>, maps:get(<<"code">>, Err)),
        ?assertMatch({_, _}, binary:match(maps:get(<<"message">>, Err), <<"c2">>)),
        ?assertEqual(nomatch, binary:match(maps:get(<<"message">>, Err), <<"c1">>)),
        ?assertEqual([], of_type(<<"TOOL_CALL_RESULT">>, Ev)),
        ?assertEqual([], removed()),
        ?assertMatch({ok, _}, beamai_agui_thread:pending(Thread)),

        %% 认不出的决定（`reply`）同样整次不认
        Ev2 = run(input(Thread, #{<<"resume">> =>
                                      [decision(<<"c1">>, <<"approved">>),
                                       #{<<"interruptId">> => <<"c2">>,
                                         <<"status">> => <<"resolved">>}]})),
        [Err2] = of_type(<<"RUN_ERROR">>, Ev2),
        ?assertEqual(<<"invalid_decisions">>, maps:get(<<"code">>, Err2)),
        ?assertMatch({ok, _}, beamai_agui_thread:pending(Thread)),

        %% 补齐
        Ev3 = run(input(Thread, #{<<"resume">> => [decision(<<"c1">>, <<"approved">>),
                                                     decision(<<"c2">>, <<"approved">>)]})),
        ?assertEqual([], of_type(<<"RUN_ERROR">>, Ev3)),
        ?assertEqual([<<"a">>, <<"b">>], lists:sort(removed())),
        ?assertEqual(none, beamai_agui_thread:pending(Thread))
    after
        beamai_agui_thread:clear(Thread),
        meck:unload(beamai_chat_model)
    end.

%% 老写法：一条不带 id 的整批决定（这里是 forwardedProps.resume）对全部生效
bulk_decision_still_works() ->
    Thread = <<"t-confirm-bulk">>,
    _CC = mock_llm(),
    try
        _ = pause_at(Thread),
        Ev = run(input(Thread, #{<<"forwardedProps">> =>
                                     #{<<"resume">> => #{<<"decision">> => <<"rejected">>}}})),
        ?assertEqual([], of_type(<<"RUN_ERROR">>, Ev)),
        Results = [{maps:get(<<"toolCallId">>, R), maps:get(<<"content">>, R)}
                   || R <- of_type(<<"TOOL_CALL_RESULT">>, Ev)],
        ?assertEqual([{<<"c1">>, <<"已拒绝执行"/utf8>>}, {<<"c2">>, <<"已拒绝执行"/utf8>>}],
                     lists:sort(Results)),
        ?assertEqual([], removed()),
        ?assertEqual(none, beamai_agui_thread:pending(Thread))
    after
        beamai_agui_thread:clear(Thread),
        meck:unload(beamai_chat_model)
    end.

%% @private 最后一次 stream_chat 发给模型的消息里，某个 tool_call 的结果文本
model_tool_result(Id) ->
    Calls = [Msgs || {_Pid, {beamai_chat_model, stream_chat, [_C, Msgs, _Cb, _O]}, _Ret}
                         <- meck:history(beamai_chat_model)],
    Last = lists:last(Calls),
    [Content | _] = [maps:get(content, M) || M <- Last, is_map(M),
                                             maps:get(role, M, undefined) =:= tool,
                                             maps:get(tool_call_id, M, undefined) =:= Id],
    Content.
