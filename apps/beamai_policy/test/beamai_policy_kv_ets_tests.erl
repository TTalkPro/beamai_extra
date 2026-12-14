-module(beamai_policy_kv_ets_tests).

-include_lib("eunit/include/eunit.hrl").

basic_test() ->
    KV = beamai_policy_kv_ets:new(),
    ?assertEqual(undefined, beamai_policy_kv:get(KV, a)),
    ok = beamai_policy_kv:put(KV, a, 1),
    ok = beamai_policy_kv:put(KV, a, 2),
    ?assertEqual({ok, 2}, beamai_policy_kv:get(KV, a)),
    ?assertEqual(1, beamai_policy_kv_ets:size(KV)),
    ok = beamai_policy_kv:delete(KV, a),
    ok = beamai_policy_kv:delete(KV, missing),
    ?assertEqual(undefined, beamai_policy_kv:get(KV, a)),
    ok = beamai_policy_kv_ets:close(KV).

lru_eviction_test() ->
    KV = beamai_policy_kv_ets:new(#{max => 2}),
    ok = beamai_policy_kv:put(KV, a, 1),
    ok = beamai_policy_kv:put(KV, b, 2),
    %% 读一下 a，b 成为最久没访问的
    {ok, 1} = beamai_policy_kv:get(KV, a),
    ok = beamai_policy_kv:put(KV, c, 3),
    ?assertEqual(2, beamai_policy_kv_ets:size(KV)),
    ?assertEqual(undefined, beamai_policy_kv:get(KV, b)),
    ?assertEqual({ok, 1}, beamai_policy_kv:get(KV, a)),
    ?assertEqual({ok, 3}, beamai_policy_kv:get(KV, c)),
    ok = beamai_policy_kv_ets:close(KV).

usable_from_other_processes_test() ->
    KV = beamai_policy_kv_ets:new(),
    Self = self(),
    spawn(fun() -> ok = beamai_policy_kv:put(KV, k, v), Self ! done end),
    receive done -> ok end,
    ?assertEqual({ok, v}, beamai_policy_kv:get(KV, k)),
    %% 建表的进程退出不影响（表归持有进程）
    ok = beamai_policy_kv_ets:close(KV).

bad_max_falls_back_test() ->
    KV = beamai_policy_kv_ets:new(#{max => -1}),
    [ok = beamai_policy_kv:put(KV, I, I) || I <- lists:seq(1, 10)],
    ?assertEqual(10, beamai_policy_kv_ets:size(KV)),
    ok = beamai_policy_kv_ets:close(KV).
