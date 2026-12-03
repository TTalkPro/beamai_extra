%%%-------------------------------------------------------------------
%%% @doc 任务进程：状态机、历史、产物分块、订阅事件、执行器生命周期
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_task_tests).

-include_lib("eunit/include/eunit.hrl").

-define(T, beamai_a2a_task).

new() ->
    Msg = (beamai_a2a_convert:text_message(user, <<"hi">>)),
    {ok, Pid} = ?T:start(#{context_id => <<"ctx">>, message => Msg}),
    Pid.

transitions_test() ->
    P = new(),
    {ok, #{state := submitted, history := [M]}} = ?T:get(P),
    ?assertEqual(<<"ctx">>, maps:get(<<"contextId">>, M)),
    ok = ?T:working(P),
    ok = ?T:working(P, <<"still going">>),
    ?assertMatch({error, {invalid_transition, working}}, ?T:set_status(P, submitted, undefined)),
    ok = ?T:request_input(P, <<"name?">>),
    ok = ?T:working(P),
    ok = ?T:complete(P, <<"done">>),
    ?assertMatch({error, {invalid_transition, completed}}, ?T:working(P)),
    ?assertEqual({error, not_cancelable}, ?T:cancel(P)),
    ?assertEqual({error, terminal_state}, ?T:add_message(P, beamai_a2a_convert:text_message(user, <<"x">>))),
    {ok, Snap} = ?T:get(P),
    ?assertEqual(completed, maps:get(state, Snap)),
    %% 用户消息 + 两条带消息的状态更新
    ?assertEqual([<<"ROLE_USER">>, <<"ROLE_AGENT">>, <<"ROLE_AGENT">>],
                 [maps:get(<<"role">>, H) || H <- maps:get(history, Snap)]),
    [Art] = maps:get(artifacts, Snap),
    ?assertEqual([#{<<"text">> => <<"done">>}], maps:get(<<"parts">>, Art)),
    ?T:stop(P).

artifact_append_test() ->
    P = new(),
    A = #{<<"artifactId">> => <<"a">>, <<"parts">> => [#{<<"text">> => <<"1">>}]},
    ok = ?T:append_artifact(P, A, false, false),
    ok = ?T:append_artifact(P, A#{<<"parts">> => [#{<<"text">> => <<"2">>}]}, true, true),
    ok = ?T:add_artifact(P, #{<<"artifactId">> => <<"b">>, <<"parts">> => [#{<<"text">> => <<"x">>}]}),
    %% 不带 append 的同 id 产物整体替换
    ok = ?T:add_artifact(P, #{<<"artifactId">> => <<"b">>, <<"parts">> => [#{<<"text">> => <<"y">>}]}),
    {ok, #{artifacts := [A1, B]}} = ?T:get(P),
    ?assertEqual([#{<<"text">> => <<"1">>}, #{<<"text">> => <<"2">>}], maps:get(<<"parts">>, A1)),
    ?assertEqual([#{<<"text">> => <<"y">>}], maps:get(<<"parts">>, B)),
    ?T:stop(P).

subscriber_events_in_order_test() ->
    P = new(),
    {ok, #{id := Id}} = ?T:subscribe(P),
    ok = ?T:working(P),
    ok = ?T:add_artifact(P, <<"r">>),
    ok = ?T:complete(P, undefined),
    Evs = [receive {a2a_task_event, Id, K, E, S} -> {K, E, S} after 1000 -> timeout end
           || _ <- [1, 2, 3]],
    ?assertMatch([{status_update, #{<<"status">> := #{<<"state">> := <<"TASK_STATE_WORKING">>}}, working},
                  {artifact_update, #{<<"artifact">> := _}, working},
                  {status_update, _, completed}], Evs),
    ?T:stop(P).

dead_subscriber_is_dropped_test() ->
    P = new(),
    Sub = spawn(fun() -> {ok, _} = ?T:subscribe(P), receive stop -> ok end end),
    timer:sleep(50),
    Sub ! stop,
    timer:sleep(50),
    ok = ?T:working(P),
    {ok, _} = ?T:get(P),
    ?T:stop(P).

executor_crash_fails_task_test() ->
    P = new(),
    ok = ?T:run(P, fun() -> ok = ?T:working(P), error(boom) end),
    wait_state(P, failed),
    {ok, #{status_message := M}} = ?T:get(P),
    ?assertMatch(<<"executor crashed: boom", _/binary>>, beamai_a2a_convert:message_text(M)),
    ?T:stop(P).

cancel_kills_executor_test() ->
    P = new(),
    Self = self(),
    ok = ?T:run(P, fun() -> Self ! {exec, self()}, receive never -> ok end end),
    Exec = receive {exec, E} -> E after 1000 -> error(no_exec) end,
    ?assertEqual({error, executor_running}, ?T:run(P, fun() -> ok end)),
    ok = ?T:cancel(P),
    timer:sleep(50),
    ?assertNot(is_process_alive(Exec)),
    {ok, #{state := canceled}} = ?T:get(P),
    ?T:stop(P).

retention_test() ->
    {ok, P} = ?T:start(#{context_id => <<"c">>, retention => 50}),
    Ref = monitor(process, P),
    ok = ?T:complete(P, undefined),
    receive {'DOWN', Ref, process, P, normal} -> ok after 1000 -> error(not_retired) end.

wait_state(P, Want) ->
    wait_state(P, Want, 50).
wait_state(_P, Want, 0) -> error({never_reached, Want});
wait_state(P, Want, N) ->
    case ?T:get(P) of
        {ok, #{state := Want}} -> ok;
        _ -> timer:sleep(20), wait_state(P, Want, N - 1)
    end.

%%====================================================================
%% 临时任务 / 只回 Message
%%====================================================================

provisional_reply_message_test() ->
    {ok, Store} = beamai_a2a_store:init(beamai_a2a_store_memory),
    {ok, P} = ?T:start(#{context_id => <<"c">>, store => Store, provisional => true,
                         waiter => self()}),
    {ok, #{id := Id, provisional := true}} = ?T:subscribe(P),
    Ref = monitor(process, P),
    %% 不带消息的进度静默吸收：不发事件、不写存储
    ok = ?T:working(P),
    ?assertEqual({error, not_found}, beamai_a2a_store:get_task(Store, Id)),
    ok = ?T:reply_message(P, <<"hi there">>),
    receive {a2a_task_event, Id, message, M, _} ->
        ?assertEqual(<<"hi there">>, beamai_a2a_convert:message_text(M))
    after 1000 -> error(no_message)
    end,
    receive {'DOWN', Ref, process, P, normal} -> ok after 1000 -> error(not_stopped) end,
    ?assertEqual({error, not_found}, beamai_a2a_store:get_task(Store, Id)),
    beamai_a2a_store:terminate(Store).

provisional_commit_on_visible_event_test() ->
    {ok, Store} = beamai_a2a_store:init(beamai_a2a_store_memory),
    {ok, P} = ?T:start(#{context_id => <<"c">>, store => Store, provisional => true,
                         waiter => self()}),
    {ok, #{id := Id}} = ?T:subscribe(P),
    ok = ?T:working(P, <<"visible progress">>),
    receive {a2a_task_event, Id, task, Snap, submitted} ->
        ?assertEqual(false, maps:get(provisional, Snap))
    after 1000 -> error(no_commit)
    end,
    receive {a2a_task_event, Id, status_update, _, working} -> ok after 1000 -> error(no_status) end,
    ?assertMatch({ok, #{state := working}}, beamai_a2a_store:get_task(Store, Id)),
    %% 已提交后回 Message → 以该消息完成
    ok = ?T:reply_message(P, <<"final">>),
    {ok, #{state := completed, status_message := SM}} = ?T:get(P),
    ?assertEqual(<<"final">>, beamai_a2a_convert:message_text(SM)),
    ?T:stop(P),
    beamai_a2a_store:terminate(Store).

provisional_dies_with_waiter_test() ->
    Waiter = spawn(fun() -> receive stop -> ok end end),
    {ok, P} = ?T:start(#{context_id => <<"c">>, provisional => true, waiter => Waiter}),
    Ref = monitor(process, P),
    Waiter ! stop,
    receive {'DOWN', Ref, process, P, normal} -> ok after 1000 -> error(not_stopped) end.

restore_orphan_fails_test() ->
    {ok, Store} = beamai_a2a_store:init(beamai_a2a_store_memory),
    Now = beamai_a2a_types:now_ms(),
    Rec = #{id => <<"t-r">>, context_id => <<"c">>, owner => <<"o">>, tenant => undefined,
            state => working, status_message => undefined, status_timestamp => Now,
            history => [], artifacts => [], metadata => #{}, created_at => Now, updated_at => Now},
    {ok, P} = ?T:start(#{restore => Rec, store => Store}),
    {ok, #{state := failed}} = ?T:get(P),
    ?assertMatch({ok, #{state := failed}}, beamai_a2a_store:get_task(Store, <<"t-r">>)),
    %% 中断态记录照原样重建
    {ok, P2} = ?T:start(#{restore => Rec#{id => <<"t-i">>, state => input_required}, store => Store}),
    {ok, #{state := input_required}} = ?T:get(P2),
    ?T:stop(P), ?T:stop(P2),
    beamai_a2a_store:terminate(Store).

idle_retire_test() ->
    {ok, P} = ?T:start(#{context_id => <<"c">>, idle_timeout => 50}),
    Ref = monitor(process, P),
    ok = ?T:request_input(P, <<"?">>),
    receive {'DOWN', Ref, process, P, normal} -> ok after 1000 -> error(not_retired) end.
