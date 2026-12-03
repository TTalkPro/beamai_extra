%%%-------------------------------------------------------------------
%%% @doc 存储接口与内存实现
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_store_tests).

-include_lib("eunit/include/eunit.hrl").

rec(Id, Ctx, State, Ts) ->
    #{id => Id, context_id => Ctx, owner => <<"o">>, tenant => undefined, state => State,
      status_message => undefined, status_timestamp => Ts, history => [], artifacts => [],
      metadata => #{}, created_at => Ts, updated_at => Ts}.

q(Extra) ->
    maps:merge(#{owner => <<"o">>, tenant => undefined, context_id => any, state => any,
                 since => undefined, offset => 0, limit => 10}, Extra).

memory_crud_and_query_test() ->
    {ok, S} = beamai_a2a_store:init(beamai_a2a_store_memory),
    [ok = beamai_a2a_store:put_task(S, rec(<<"t", (integer_to_binary(I))/binary>>,
                                           if I rem 2 =:= 0 -> <<"even">>; true -> <<"odd">> end,
                                           if I =:= 3 -> completed; true -> working end, I))
     || I <- lists:seq(1, 5)],
    ok = beamai_a2a_store:put_task(S, (rec(<<"other">>, <<"odd">>, working, 9))#{owner => <<"x">>}),
    {ok, All, 5} = beamai_a2a_store:list_tasks(S, q(#{})),
    ?assertEqual([<<"t5">>, <<"t4">>, <<"t3">>, <<"t2">>, <<"t1">>], [maps:get(id, R) || R <- All]),
    {ok, [_, _], 3} = beamai_a2a_store:list_tasks(S, q(#{context_id => <<"odd">>, limit => 2})),
    {ok, [#{id := <<"t3">>}], 1} = beamai_a2a_store:list_tasks(S, q(#{state => completed})),
    {ok, _, 2} = beamai_a2a_store:list_tasks(S, q(#{since => 4})),
    {ok, [#{id := <<"t2">>}], 5} = beamai_a2a_store:list_tasks(S, q(#{offset => 3, limit => 1})),
    ?assertEqual({error, not_found}, beamai_a2a_store:get_task(S, <<"nope">>)),
    beamai_a2a_store:terminate(S).

memory_push_configs_test() ->
    {ok, S} = beamai_a2a_store:init(beamai_a2a_store_memory),
    ok = beamai_a2a_store:put_task(S, rec(<<"t">>, <<"c">>, working, 1)),
    ok = beamai_a2a_store:put_push_config(S, <<"t">>, #{<<"id">> => <<"b">>, <<"url">> => <<"u1">>}),
    ok = beamai_a2a_store:put_push_config(S, <<"t">>, #{<<"id">> => <<"a">>, <<"url">> => <<"u2">>}),
    %% 覆盖不改变顺序
    ok = beamai_a2a_store:put_push_config(S, <<"t">>, #{<<"id">> => <<"b">>, <<"url">> => <<"u3">>}),
    {ok, [#{<<"url">> := <<"u3">>}, #{<<"id">> := <<"a">>}]} = beamai_a2a_store:list_push_configs(S, <<"t">>),
    ok = beamai_a2a_store:delete_push_config(S, <<"t">>, <<"a">>),
    {ok, [_]} = beamai_a2a_store:list_push_configs(S, <<"t">>),
    %% 删任务连带删配置
    ok = beamai_a2a_store:delete_task(S, <<"t">>),
    {ok, []} = beamai_a2a_store:list_push_configs(S, <<"t">>),
    beamai_a2a_store:terminate(S).

memory_ttl_and_max_test() ->
    {ok, S} = beamai_a2a_store:init({beamai_a2a_store_memory, #{ttl => 1000, max_tasks => 2}}),
    Now = beamai_a2a_types:now_ms(),
    ok = beamai_a2a_store:put_task(S, rec(<<"old">>, <<"c">>, completed, Now - 5000)),
    ?assertEqual({error, not_found}, beamai_a2a_store:get_task(S, <<"old">>)),
    ok = beamai_a2a_store:put_task(S, rec(<<"a">>, <<"c">>, completed, Now - 10)),
    ok = beamai_a2a_store:put_task(S, rec(<<"b">>, <<"c">>, working, Now)),
    ok = beamai_a2a_store:put_task(S, rec(<<"c">>, <<"c">>, working, Now)),
    %% 超限淘汰最早到终态的任务
    ?assertEqual({error, not_found}, beamai_a2a_store:get_task(S, <<"a">>)),
    ?assertMatch({ok, _}, beamai_a2a_store:get_task(S, <<"b">>)),
    beamai_a2a_store:terminate(S).

record_json_roundtrip_test() ->
    R = (rec(<<"t">>, <<"c">>, input_required, 123))#{tenant => <<"acme">>,
        history => [#{<<"messageId">> => <<"m">>}]},
    J = beamai_a2a_store:record_to_json(R),
    ?assertEqual(<<"TASK_STATE_INPUT_REQUIRED">>, maps:get(<<"state">>, J)),
    Wire = json:decode(beamai_utils:encode_json(J)),
    ?assertEqual(R, beamai_a2a_store:record_from_json(Wire)).
