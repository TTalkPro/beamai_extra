-module(beamai_policy_admission_tests).

-include_lib("eunit/include/eunit.hrl").

-define(M, beamai_policy_admission).

acquire_release_test() ->
    {ok, P} = ?M:start_link(#{permits => 2}),
    {ok, T1} = ?M:acquire(P, k, 1000),
    {ok, T2} = ?M:acquire(P, k, 1000),
    ?assertEqual(2, ?M:in_flight(P, k)),
    ?assertEqual({error, timeout}, ?M:acquire(P, k, 50)),
    ?assertEqual({error, timeout}, ?M:acquire(P, k, 0)),
    %% 另一个键互不影响
    {ok, T3} = ?M:acquire(P, other, 0),
    ?assertEqual(3, ?M:in_flight(P)),
    ok = ?M:release(P, T1),
    ok = ?M:release(P, T1),                         %% 幂等
    ?assertEqual(1, ?M:in_flight(P, k)),
    ok = ?M:release(P, T2),
    ok = ?M:release(P, T3),
    ?assertEqual(0, ?M:in_flight(P)),
    ?assertEqual(0, ?M:waiting(P, k)),
    ok = ?M:stop(P).

queue_hand_off_fifo_test() ->
    {ok, P} = ?M:start_link(#{permits => 1}),
    {ok, T} = ?M:acquire(P, k, infinity),
    Self = self(),
    W = fun(Tag) ->
            spawn(fun() ->
                      {ok, X} = ?M:acquire(P, k, infinity),
                      Self ! {got, Tag},
                      receive release -> ?M:release(P, X) end
                  end)
        end,
    A = W(a),
    wait_waiting(P, k, 1),
    B = W(b),
    wait_waiting(P, k, 2),
    ok = ?M:release(P, T),
    receive {got, First} -> ?assertEqual(a, First) after 1000 -> ?assert(false) end,
    ?assertEqual(1, ?M:waiting(P, k)),
    A ! release,
    receive {got, Second} -> ?assertEqual(b, Second) after 1000 -> ?assert(false) end,
    B ! release,
    wait_in_flight(P, k, 0),
    ok = ?M:stop(P).

holder_death_releases_test() ->
    {ok, P} = ?M:start_link(#{permits => 1}),
    Self = self(),
    Pid = spawn(fun() -> {ok, _} = ?M:acquire(P, k, 0), Self ! held,
                         receive never -> ok end end),
    receive held -> ok end,
    ?assertEqual({error, timeout}, ?M:acquire(P, k, 0)),
    exit(Pid, kill),
    ?assertMatch({ok, _}, ?M:acquire(P, k, 1000)),
    ok = ?M:stop(P).

waiter_death_removed_test() ->
    {ok, P} = ?M:start_link(#{permits => 1}),
    {ok, T} = ?M:acquire(P, k, 0),
    Pid = spawn(fun() -> ?M:acquire(P, k, infinity) end),
    wait_waiting(P, k, 1),
    exit(Pid, kill),
    wait_waiting(P, k, 0),
    ok = ?M:release(P, T),
    ?assertEqual(0, ?M:in_flight(P, k)),
    ok = ?M:stop(P).

with_permit_releases_on_throw_test() ->
    {ok, P} = ?M:start_link(#{permits => 1}),
    ?assertEqual(42, ?M:with_permit(P, k, 1000, fun() -> 42 end)),
    ?assertThrow(boom, ?M:with_permit(P, k, 1000, fun() -> throw(boom) end)),
    ?assertEqual(0, ?M:in_flight(P, k)),
    {ok, _T} = ?M:acquire(P, k, 0),
    ?assertThrow({admission_timeout, k}, ?M:with_permit(P, k, 10, fun() -> 1 end)),
    ok = ?M:stop(P).

stop_replies_waiters_test() ->
    {ok, P} = ?M:start_link(#{permits => 1}),
    {ok, _} = ?M:acquire(P, k, 0),
    Self = self(),
    spawn(fun() -> Self ! {res, ?M:acquire(P, k, infinity)} end),
    wait_waiting(P, k, 1),
    ok = ?M:stop(P),
    receive {res, R} -> ?assertEqual({error, stopped}, R) after 1000 -> ?assert(false) end.

parse_rate_limit_test() ->
    ?assertEqual(undefined, ?M:parse_rate_limit(undefined)),
    ?assertEqual(undefined, ?M:parse_rate_limit(#{})),
    ?assertEqual(undefined, ?M:parse_rate_limit(#{<<"retry-after">> => <<"3">>})),
    ?assertEqual(#{requests_limit => 100, requests_remaining => 99, requests_reset => <<"1s">>,
                   tokens_remaining => 5000},
                 ?M:parse_rate_limit(#{<<"limit-requests">> => <<"100">>,
                                       <<"remaining-requests">> => <<"99">>,
                                       <<"reset-requests">> => <<"1s">>,
                                       <<"remaining-tokens">> => <<"5000.4">>})),
    %% Anthropic 词序
    ?assertEqual(#{tokens_limit => 80000, tokens_reset => <<"2026-01-01T00:00:00Z">>,
                   retry_after => 7},
                 ?M:parse_rate_limit(#{<<"tokens-limit">> => <<"80000">>,
                                       <<"tokens-reset">> => <<"2026-01-01T00:00:00Z">>,
                                       <<"Retry-After">> => <<"7">>})).

default_key_test() ->
    CC = beamai_chat_client:add_chat_model(beamai_chat_client:new(),
                                           beamai_chat_model:create(mock, #{model => <<"m1">>})),
    Ctx = beamai_context:with_chat_client(beamai_context:new(), CC),
    ?assertEqual(<<"mock/m1">>, ?M:default_key(#{context => Ctx, opts => #{}})),
    ?assertEqual(<<"mock/m2">>, ?M:default_key(#{context => Ctx, opts => #{model => <<"m2">>}})),
    ?assertEqual(<<"default">>, ?M:default_key(#{context => beamai_context:new()})).

filter_limits_concurrency_and_records_rate_limit_test() ->
    {ok, P} = ?M:start_link(#{permits => 2}),
    Live = counters:new(2, []),     %% 1 = 当前在途，2 = 峰值
    Script = fun(_Msgs, _Opts) ->
                 counters:add(Live, 1, 1),
                 Now = counters:get(Live, 1),
                 case Now > counters:get(Live, 2) of
                     true -> counters:put(Live, 2, Now);
                     false -> ok
                 end,
                 timer:sleep(30),
                 counters:sub(Live, 1, 1),
                 {ok, #{content => <<"ok">>, tool_calls => [], finish_reason => <<"stop">>,
                        metadata => #{rate_limit => #{<<"remaining-requests">> => <<"7">>}}}}
             end,
    Self = self(),
    F = ?M:filter(P, #{on_rate_limit => fun(K, S) -> Self ! {rl, K, S} end}),
    CC = policy_test_llm:chat_client([F], Script),
    Pids = [spawn(fun() ->
                      R = beamai_chat_client:invoke_chat(CC, [#{role => user, content => <<"x">>}],
                                                         #{}),
                      Self ! {done, R}
                  end) || _ <- lists:seq(1, 6)],
    [receive {done, R} -> ?assertMatch({ok, _, _}, R) after 5000 -> ?assert(false) end
     || _ <- Pids],
    ?assertEqual(2, counters:get(Live, 2)),
    receive {rl, <<"mock/m">>, #{requests_remaining := 7}} -> ok after 1000 -> ?assert(false) end,
    ?assertEqual(#{requests_remaining => 7}, ?M:rate_limit(P, <<"mock/m">>)),
    ?assertEqual(undefined, ?M:rate_limit(P, <<"nope">>)),
    ?assertEqual(0, ?M:in_flight(P)),
    ok = ?M:stop(P).

filter_timeout_is_chat_error_test() ->
    {ok, P} = ?M:start_link(#{permits => 1}),
    {ok, _} = ?M:acquire(P, <<"fixed">>, 0),
    F = ?M:filter(P, #{timeout => 20, key_fn => fun(_) -> <<"fixed">> end}),
    CC = policy_test_llm:chat_client([F], fun(_, _) -> error(should_not_be_called) end),
    ?assertEqual({error, {admission_timeout, <<"fixed">>}},
                 beamai_chat_client:invoke_chat(CC, [#{role => user, content => <<"x">>}], #{})),
    ok = ?M:stop(P).

filter_releases_on_llm_error_test() ->
    {ok, P} = ?M:start_link(#{permits => 1}),
    CC = policy_test_llm:chat_client([?M:filter(P)], fun(_, _) -> {error, nope} end),
    ?assertEqual({error, nope},
                 beamai_chat_client:invoke_chat(CC, [#{role => user, content => <<"x">>}], #{})),
    ?assertEqual(0, ?M:in_flight(P)),
    ok = ?M:stop(P).

named_pool_test() ->
    {ok, _} = ?M:start_link(#{name => policy_named_pool}),
    ?assertMatch({ok, _}, ?M:acquire(policy_named_pool, k, 0)),
    ok = ?M:stop(policy_named_pool).

%%====================================================================

wait_waiting(P, K, N) -> wait_until(fun() -> ?M:waiting(P, K) =:= N end, 100).
wait_in_flight(P, K, N) -> wait_until(fun() -> ?M:in_flight(P, K) =:= N end, 100).

wait_until(_F, 0) -> error(timeout);
wait_until(F, N) ->
    case F() of
        true -> ok;
        false -> timer:sleep(10), wait_until(F, N - 1)
    end.
