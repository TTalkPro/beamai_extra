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
