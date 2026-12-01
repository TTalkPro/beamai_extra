-module(beamai_privacy_words_tests).

-include_lib("eunit/include/eunit.hrl").

-define(U(S), unicode:characters_to_binary(S)).

hits(Rules, Text) ->
    {ok, C} = beamai_privacy_words:compile(#{rules => Rules}),
    [{K, binary:part(Text, S, E - S)} || #{kind := K, start := S, 'end' := E} <- beamai_privacy_words:find(C, Text)].

cue(Cues, Value) -> cue(Cues, Value, #{}).
cue(Cues, Value, Extra) -> maps:merge(#{cues => [?U(C) || C <- Cues], value => Value, kind => <<"T">>}, Extra).

cue_alnum_test_() ->
    R = [cue(["工号", "员工编号", "Employee ID"], alnum, #{min => 4, max => 12})],
    H = fun(T) -> [V || {_, V} <- hits(R, ?U(T))] end,
    [?_assertEqual([<<"A10293">>], H("我的工号：A10293，请查")),
     ?_assertEqual([<<"A10293">>], H("工号是 A10293")),
     ?_assertEqual([<<"A10293">>], H("员工编号为A10293")),
     ?_assertEqual([<<"A10293">>], H("Employee ID A10293")),
     ?_assertEqual([<<"a10293">>], H("employee id: a10293")),
     ?_assertEqual([<<"EMP-2026/07">>], H("工号=EMP-2026/07")),
     %% 至少一个数字；长度范围
     ?_assertEqual([], H("工号：ABCDEF")),
     ?_assertEqual([], H("工号：A1")),
     ?_assertEqual([], H("工号：A123456789012345"))].

cue_shapes_test_() ->
    H = fun(R, T) -> [V || {_, V} <- hits([R], ?U(T))] end,
    [?_assertEqual([<<"2026 0001">>], H(cue(["合同编号"], digits), "合同编号 2026 0001 号")),
     ?_assertEqual([?U("张三丰")], H(cue(["客户"], word), "客户：张三丰，电话见下")),
     ?_assertEqual([?U("北京市朝阳区某路 1 号")], H(cue(["地址"], until_punct), "地址：北京市朝阳区某路 1 号，邮编待补")),
     ?_assertEqual([<<"HT-2026-001">>], H(cue(["合同号"], {regex, <<"HT-\\d{4}-\\d{3}">>}), "合同号为 HT-2026-001。")),
     ?_assertEqual([], H(cue(["合同号"], {regex, <<"HT-\\d{4}-\\d{3}">>}), "合同号为 XX-2026-001。"))].

%% 拉丁字母提示词要求左边是词界；汉字提示词不要求
cue_boundary_test_() ->
    R = [cue(["SN"], alnum, #{min => 4})],
    H = fun(T) -> [V || {_, V} <- hits(R, T)] end,
    [?_assertEqual([], H(<<"DSN: AB12CD34">>)),
     ?_assertEqual([<<"AB12CD34">>], H(<<"SN: AB12CD34">>)),
     ?_assertEqual([<<"A10293">>], hits_values([cue(["工号"], alnum)], ?U("员工工号A10293")))].

hits_values(R, T) -> [V || {_, V} <- hits(R, T)].

capture_count_test_() ->
    Bad = fun(Re, G) -> beamai_privacy_words:compile(#{rules => [#{regex => Re, group => G}]}) end,
    [?_assertMatch({ok, _}, Bad(<<"(a)(?:b)(?<n>c)">>, 2)),
     ?_assertMatch({error, {bad_rule, 0, {bad_group, 3}}}, Bad(<<"(a)(?:b)(?<n>c)">>, 3)),
     ?_assertMatch({error, {bad_rule, 0, {bad_group, 1}}}, Bad(<<"\\(a\\)[(x)](?=y)(?<=z)">>, 1))].

regex_group_test() ->
    R = [#{regex => <<"token\\s+(\\w+)">>, group => 1, kind => <<"TOK">>}],
    ?assertEqual([{<<"TOK">>, <<"abc123">>}], hits(R, <<"token abc123 here">>)),
    ?assertMatch({error, {bad_rule, 0, {bad_group, 2}}},
                 beamai_privacy_words:compile(#{rules => [#{regex => <<"a(b)">>, group => 2}]})).

bad_cue_rules_test_() ->
    C = fun(R) -> beamai_privacy_words:compile(#{rules => [R]}) end,
    [?_assertMatch({error, {bad_rule, 0, cues_required}}, C(#{cues => [<<" ">>], value => word})),
     ?_assertMatch({error, {bad_rule, 0, {bad_value, nope}}}, C(#{cues => [<<"x">>], value => nope})),
     ?_assertMatch({error, {bad_rule, 0, {bad_length, 5, 2}}}, C(#{cues => [<<"x">>], value => word, min => 5, max => 2})),
     ?_assertMatch({error, {bad_rule, 0, _}}, C(#{cues => [<<"x">>], value => {regex, <<"(">>}}))].

max_rules_test_() ->
    Rules = [#{prefix => <<"P", (integer_to_binary(I))/binary, "-">>} || I <- lists:seq(1, 40)],
    [?_assertMatch({error, {too_many_rules, 32, 40}}, beamai_privacy_words:compile(#{rules => Rules})),
     ?_assertMatch({ok, _}, beamai_privacy_words:compile(#{rules => Rules}, #{max_rules => 64})),
     ?_assertMatch({error, {too_many_rules, 2048, 2049}},
                   beamai_privacy_words:compile(#{rules => lists:duplicate(2049, #{prefix => <<"P-">>})}, #{max_rules => 99999}))].

%% 接进脱敏器：只遮值，占位符用规则自己的类型
mask_integration_test() ->
    {ok, M} = beamai_privacy:new(#{key => <<0:256>>, zhname => false,
                                   user => #{rules => [cue(["工号"], alnum, #{kind => <<"EMPLOYEE_ID">>})]}}),
    {ok, #{text := T, found := [#{kind := K}]}} = beamai_privacy:mask_text(M, ?U("工号：A10293，部门研发")),
    ?assertEqual(<<"EMPLOYEE_ID">>, K),
    ?assertMatch({match, _}, re:run(T, ?U("^工号：\\{\\{EMPLOYEE_ID_[a-z2-7]{8}\\}\\}，部门研发$"), [unicode])),
    ?assertEqual(?U("工号：A10293，部门研发"), beamai_privacy:restore(M, T)).

masker_max_rules_test() ->
    Rules = [#{prefix => <<"P", (integer_to_binary(I))/binary, "-">>, kind => <<"P">>} || I <- lists:seq(1, 40)],
    ?assertMatch({error, {too_many_rules, 32, 40}}, beamai_privacy:new(#{key => <<0:256>>, user => #{rules => Rules}})),
    {ok, M} = beamai_privacy:new(#{key => <<0:256>>, max_rules => 64, user => #{rules => Rules}}),
    ?assertMatch({ok, #{found := [#{kind := <<"P">>}]}}, beamai_privacy:mask_text(M, <<"id P40-abc">>)).
