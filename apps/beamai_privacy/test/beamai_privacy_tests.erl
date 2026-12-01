-module(beamai_privacy_tests).

-include_lib("eunit/include/eunit.hrl").

-define(KEY, <<0:256>>).
-define(U(S), unicode:characters_to_binary(S)).

masker() -> masker(#{}).
masker(Opts) ->
    {ok, M} = beamai_privacy:new(maps:merge(#{key => ?KEY}, Opts)),
    M.

masked(M, Text) ->
    {ok, #{text := T}} = beamai_privacy:mask_text(M, Text),
    T.

kinds(M, Text) ->
    {ok, #{found := F}} = beamai_privacy:mask_text(M, Text),
    [K || #{kind := K} <- F].

%%====================================================================
%% 占位符 / 钥匙
%%====================================================================

placeholder_deterministic_test() ->
    P1 = beamai_privacy_placeholder:placeholder(?KEY, <<"PHONE">>, <<"13812345678">>),
    P2 = beamai_privacy_placeholder:placeholder(?KEY, <<"PHONE">>, <<"13812345678">>),
    P3 = beamai_privacy_placeholder:placeholder(<<1:256>>, <<"PHONE">>, <<"13812345678">>),
    ?assertEqual(P1, P2),
    ?assertNotEqual(P1, P3),
    ?assertMatch({match, _}, re:run(P1, <<"^\\{\\{PHONE_[a-z2-7]{8}\\}\\}$">>)).

bad_key_test() ->
    ?assertMatch({error, {bad_key, _}}, beamai_privacy:new(#{key => <<1, 2, 3>>})).

key_file_test() ->
    Dir = filename:join(["/tmp", "beamai_privacy_key_" ++ integer_to_list(erlang:unique_integer([positive]))]),
    Path = filename:join(Dir, "k"),
    try
        S = beamai_privacy_key:file(Path),
        {ok, K1} = beamai_privacy_key:load_or_create(S),
        {ok, K2} = beamai_privacy_key:load_or_create(S),
        ?assertEqual(32, byte_size(K1)),
        ?assertEqual(K1, K2),
        {ok, Info} = file:read_file_info(Path),
        ?assertEqual(8#600, element(8, Info) band 8#777)
    after
        file:del_dir_r(Dir)
    end.

key_unreadable_never_regenerates_test() ->
    S = #{read => fun() -> {error, eacces} end, write => fun(_) -> error(must_not_write) end},
    ?assertEqual({error, {key_unreadable, eacces}}, beamai_privacy_key:load_or_create(S)).

%%====================================================================
%% 规则
%%====================================================================

rules_test_() ->
    M = masker(#{zhname => false}),
    [?_assertEqual([<<"PHONE">>], kinds(M, ?U("手机 13812345678 找我"))),
     ?_assertEqual([], kinds(masker(), ?U("订单号 13912345678"))),
     ?_assertEqual([], kinds(masker(), ?U("共 13712345678 元"))),
     ?_assertEqual([<<"EMAIL">>], kinds(M, <<"mail zhang.san@corp.cn now">>)),
     ?_assertEqual([], kinds(M, <<"mail a@example.com and git@github.com and icon@2x.png">>)),
     ?_assertEqual([<<"ID_NUMBER">>], kinds(M, ?U("身份证 11010519491231002X"))),
     ?_assertEqual([], kinds(M, ?U("身份证 110105194912310021"))),
     ?_assertEqual([<<"BANK_CARD">>], kinds(M, <<"card 4111 1111 1111 1111 ok">>)),
     ?_assertEqual([<<"IBAN">>], kinds(M, <<"iban GB82WEST12345698765432">>)),
     ?_assertEqual([<<"API_KEY">>], kinds(M, <<"key sk-ant-abcdefghijklmnopqrstuvwx">>)),
     ?_assertEqual([<<"SECRET">>], kinds(M, <<"password=hunter2xyz">>)),
     ?_assertEqual([], kinds(M, <<"password=changeme">>)),
     ?_assertEqual([<<"PASSWORD">>], kinds(M, ?U("我的密码是 qwe!2345"))),
     ?_assertEqual([<<"PASSWORD">>], kinds(M, <<"postgres://admin:s3cretpw@db:5432/x">>)),
     ?_assertEqual([<<"JWT">>], kinds(M, <<"eyJhbGciOiJIUzI1.eyJzdWIiOiIxMjM0.abcdefghijk">>)),
     ?_assertEqual([<<"BIRTHDAY">>], kinds(M, ?U("出生日期：1990年5月20日"))),
     ?_assertEqual([], kinds(M, <<"server 8.8.8.8">>)),
     ?_assertEqual([<<"IP">>], kinds(masker(#{enabled => #{<<"IP">> => true}}), <<"server 8.8.8.8">>)),
     ?_assertEqual([], kinds(masker(#{enabled => #{pii => false}}), ?U("手机 13812345678")))].

private_key_test() ->
    Pem = <<"-----BEGIN RSA PRIVATE KEY-----\nMIIBOgIBAAJBAKj34GkxFhD90vcNLYLInFEX6Ppy1tPf9Cnzj4p4WGeKLs1Pt8Qu\n-----END RSA PRIVATE KEY-----">>,
    ?assertEqual([<<"PRIVATE_KEY">>], kinds(masker(), <<"key:\n", Pem/binary, "\nend">>)).

checks_test_() ->
    [?_assert(beamai_privacy_checks:luhn(<<"4111111111111111">>)),
     ?_assertNot(beamai_privacy_checks:luhn(<<"0000000000000000">>)),
     ?_assertNot(beamai_privacy_checks:luhn(<<"4111111111111112">>)),
     ?_assert(beamai_privacy_checks:cn_id(<<"11010519491231002x">>)),
     ?_assert(beamai_privacy_checks:iban(<<"GB82 WEST 1234 5698 7654 32">>)),
     ?_assertNot(beamai_privacy_checks:iban(<<"GB82WEST12345698765433">>)),
     ?_assertNot(beamai_privacy_checks:valid_date(2023, 2, 29))].

%%====================================================================
%% 用户词 / 从不脱敏 / 人名
%%====================================================================

user_words_test_() ->
    M = masker(#{user => #{words => [#{text => ?U("张三"), kind => <<"PERSON">>, whole_word => true},
                                     #{text => <<"acme">>, kind => <<"ORG">>, ignore_case => true,
                                       whole_word => true}],
                           rules => [#{prefix => <<"PRJ-">>, kind => <<"PROJECT">>}],
                           never => [<<"hi@corp.cn">>, <<"build-*-public@corp.cn">>]}}),
    [%% 汉字算词界：中文里的「张三」整词照认
     ?_assertEqual([<<"PERSON">>], kinds(M, ?U("今天张三来了"))),
     ?_assertEqual([<<"ORG">>], kinds(M, <<"Visit ACME today">>)),
     ?_assertEqual([], kinds(M, <<"acmeCorp">>)),
     ?_assertEqual([<<"PROJECT">>], kinds(M, <<"see PRJ-1024">>)),
     ?_assertEqual([], kinds(M, <<"write hi@corp.cn">>)),
     ?_assertEqual([], kinds(M, <<"write build-7-public@corp.cn">>)),
     ?_assertEqual([<<"EMAIL">>], kinds(M, <<"write boss@corp.cn">>))].

never_cannot_whitelist_vendor_keys_test() ->
    Key = <<"sk-ant-abcdefghijklmnopqrstuvwx">>,
    M = masker(#{user => #{never => [Key]}}),
    ?assertEqual([<<"API_KEY">>], kinds(M, <<"k ", Key/binary>>)).

too_many_rules_test() ->
    Rules = [#{prefix => <<"P">>} || _ <- lists:seq(1, 33)],
    ?assertMatch({error, {too_many_rules, 32, 33}}, beamai_privacy:new(#{key => ?KEY, user => #{rules => Rules}})).

zhname_test_() ->
    M = masker(),
    [?_assertEqual([<<"PERSON">>], kinds(M, ?U("联系人：王建国"))),
     ?_assertEqual(?U("请找{{PERSON_"), binary:part(masked(M, ?U("请找李女士")), 0, byte_size(?U("请找{{PERSON_")))),
     ?_assertEqual([<<"PERSON">>], kinds(M, ?U("感谢王建国先生"))),
     ?_assertEqual([], kinds(M, ?U("这位先生")))].

zhname_span_test() ->
    [#{start := S, 'end' := E}] = beamai_privacy_zhname:find(?U("感谢王建国先生")),
    ?assertEqual(?U("王建国"), binary:part(?U("感谢王建国先生"), S, E - S)).

%%====================================================================
%% 合并 / 已知值 / 动作
%%====================================================================

overlap_user_beats_builtin_test() ->
    M = masker(#{user => #{words => [#{text => <<"13812345678">>, kind => <<"VIP">>}]}}),
    ?assertEqual([<<"VIP">>], kinds(M, <<"tel 13812345678">>)).

existing_placeholder_not_remasked_test() ->
    M = masker(),
    Once = masked(M, <<"mail zhang.san@corp.cn">>),
    ?assertEqual(Once, masked(M, Once)).

known_values_test() ->
    M = masker(#{zhname => false}),
    _ = masked(M, <<"mail zhang.san@corp.cn">>),
    %% 第二次出现在规则认不出的位置（前面贴着字母），靠已知值照遮
    T = masked(M, <<"xzhang.san@corp.cnx">>),
    ?assertEqual(nomatch, binary:match(T, <<"zhang.san">>)).

actions_test() ->
    M = masker(#{actions => #{<<"EMAIL">> => warn, <<"PHONE">> => block, default => mask}}),
    {ok, R} = beamai_privacy:mask_text(M, <<"a@corp.cn 13812345678">>),
    #{text := T, found := F, blocked := B} = R,
    ?assert(B),
    ?assertMatch({_, _}, binary:match(T, <<"a@corp.cn">>)),
    ?assertEqual([warn, block], [A || #{action := A} <- F]).

found_has_no_raw_value_test() ->
    {ok, #{found := [F]}} = beamai_privacy:mask_text(masker(), <<"key sk-ant-abcdefghijklmnopqrstuvwx">>),
    ?assertEqual(<<"sk-a">>, maps:get(head, F)),
    ?assertEqual(31, maps:get(length, F)),
    ?assertEqual(nomatch, binary:match(term_to_binary(F), <<"abcdefghijklmnop">>)).

summarize_test() ->
    {ok, #{found := F}} = beamai_privacy:mask_text(masker(), <<"a@corp.cn b a@corp.cn">>),
    ?assertMatch([#{kind := <<"EMAIL">>, count := 2}], beamai_privacy:summarize(F)).

preview_does_not_touch_store_test() ->
    M = masker(),
    {ok, #{text := T}} = beamai_privacy:preview(M, <<"a@corp.cn">>),
    ?assertEqual(T, beamai_privacy:restore(M, T)).

%%====================================================================
%% 识别器
%%====================================================================

detector_spans_test() ->
    Text = ?U("请把包裹给赵敏"),
    D = fun(Texts) ->
            [case binary:match(T, ?U("赵敏")) of
                 {S, L} -> [#{start => S, 'end' => S + L, kind => <<"PERSON">>}];
                 nomatch -> []
             end || T <- Texts]
        end,
    M = masker(#{detectors => [D], zhname => false}),
    ?assertEqual([<<"PERSON">>], kinds(M, Text)).

detector_failure_blocks_test() ->
    M = masker(#{detectors => [fun(_) -> error(boom) end]}),
    ?assertMatch({error, {detector_failed, _}}, beamai_privacy:mask_text(M, <<"hello world">>)).

detector_shape_test() ->
    M = masker(#{detectors => [fun(_) -> [] end]}),
    ?assertMatch({error, {detector_shape, 1, 0}}, beamai_privacy:mask_text(M, <<"hello world">>)).

detector_bad_offsets_dropped_test() ->
    %% 切在多字节字符中间的偏移丢掉
    M = masker(#{detectors => [fun(Ts) -> [[#{start => 1, 'end' => 3, kind => <<"PERSON">>}] || _ <- Ts] end],
                 zhname => false}),
    ?assertEqual([], kinds(M, ?U("赵敏你好"))).

%%====================================================================
%% 还原
%%====================================================================

restore_roundtrip_test() ->
    M = masker(),
    Masked = masked(M, <<"mail zhang.san@corp.cn now">>),
    ?assertEqual(<<"mail zhang.san@corp.cn now">>, beamai_privacy:restore(M, Masked)).

restore_tolerant_test_() ->
    M = masker(),
    Masked = masked(M, <<"zhang.san@corp.cn">>),
    {match, [Kind, Suf]} = re:run(Masked, <<"\\{\\{([A-Z_]+)_([a-z2-7]{8})\\}\\}">>, [{capture, all_but_first, binary}]),
    V = <<"zhang.san@corp.cn">>,
    Forms = [<<"{", Kind/binary, "_", Suf/binary, "}">>,
             <<"{{{", Kind/binary, "_", Suf/binary, "}}}">>,
             <<"{{ ", Kind/binary, "_", Suf/binary, " }}">>,
             <<(string:lowercase(Kind))/binary, "_", (string:uppercase(Suf))/binary>>,
             <<Kind/binary, "_", Suf/binary>>,
             <<"\\{\\{", Kind/binary, "_", Suf/binary, "\\}\\}">>],
    [?_assertEqual(<<"x ", V/binary, " y">>, beamai_privacy:restore(M, <<"x ", F/binary, " y">>)) || F <- Forms]
        ++ [?_assertEqual(<<"x zhang.san%40corp.cn">>,
                          beamai_privacy:restore(M, <<"x %7B%7B", Kind/binary, "_", Suf/binary, "%7D%7D">>)),
            ?_assertEqual(<<"x zhang.san@corp.cn">>,
                          beamai_privacy:restore(M, <<"x &#123;&#123;", Kind/binary, "_", Suf/binary, "&#125;&#125;">>)),
            ?_assertEqual(<<"x {{EMAIL_aaaaaaaa}}">>, beamai_privacy:restore(M, <<"x {{EMAIL_aaaaaaaa}}">>))].

restore_json_escape_test() ->
    M = masker(),
    Masked = masked(M, <<"password=\"ab\\cd\"ef">>),
    %% SECRET 的值不含引号；这里只验证 JSON 转义路径本身
    Ph = beamai_privacy_placeholder:placeholder(?KEY, <<"SECRET">>, <<"a\"b\nc">>),
    beamai_privacy_store:remember(maps:get(store, M), Ph, <<"SECRET">>, <<"a\"b\nc">>),
    ?assertEqual(<<"{\"v\":\"a\\\"b\\nc\"}">>,
                 beamai_privacy:restore(M, <<"{\"v\":\"", Ph/binary, "\"}">>, #{json => true})),
    ?assert(is_binary(Masked)).

stream_equivalence_test() ->
    M = masker(),
    Masked = masked(M, ?U("邮箱 zhang.san@corp.cn，卡 4111 1111 1111 1111，key sk-ant-abcdefghijklmnopqrstuvwx 完")),
    {match, [[P1] | _]} = re:run(Masked, <<"\\{\\{[A-Z_]+_[a-z2-7]{8}\\}\\}">>, [global, {capture, first, binary}]),
    %% 再拼进几种变形与普通文字，随机切 200 次
    Text = <<Masked/binary, " %7B%7B", (strip_braces(P1))/binary, "%7D%7D and ", (strip_braces(P1))/binary,
             " World Hello {{NOT_ok}} 100% & done">>,
    Whole = beamai_privacy:restore(M, Text),
    rand:seed(exsss, {1, 2, 3}),
    lists:foreach(fun(_) ->
                      Chunks = random_chunks(Text),
                      ?assertEqual(Whole, feed(M, Chunks))
                  end, lists:seq(1, 200)).

strip_braces(P) -> binary:part(P, 2, byte_size(P) - 4).

random_chunks(Bin) -> random_chunks(Bin, []).
random_chunks(<<>>, Acc) -> lists:reverse(Acc);
random_chunks(Bin, Acc) ->
    %% 按字符切（provider 的 delta 都是完整的 UTF-8）
    Chars = unicode:characters_to_list(Bin),
    N = min(length(Chars), rand:uniform(7)),
    {Head, Tail} = lists:split(N, Chars),
    random_chunks(unicode:characters_to_binary(Tail), [unicode:characters_to_binary(Head) | Acc]).

feed(M, Chunks) ->
    {Outs, S} = lists:mapfoldl(fun(C, St) -> beamai_privacy:push(St, C) end, beamai_privacy:stream(M), Chunks),
    iolist_to_binary([Outs, beamai_privacy:finish(S)]).

stream_does_not_hold_plain_text_test() ->
    S0 = beamai_privacy:stream(masker()),
    {Out, _} = beamai_privacy:push(S0, <<"hello world, all good. ">>),
    ?assertEqual(<<"hello world, all good. ">>, Out).

partial_test_() ->
    P = fun beamai_privacy_restore:partial/1,
    [?_assert(P(<<"{">>)), ?_assert(P(<<"{{PHO">>)), ?_assert(P(<<"%7">>)), ?_assert(P(<<"&#12">>)),
     ?_assert(P(<<"{{PHONE_abcdefgh">>)), ?_assert(P(<<"{{PHONE_abcdefgh}">>)),
     ?_assert(P(<<"{{PHONE_abcdefgh}}">>)), ?_assert(P(<<"{{PHONE_abcdefgh}}%7">>)),
     ?_assertNot(P(<<"{{PHONE_abcdefgh}} x">>)), ?_assertNot(P(<<"{x y">>)), ?_assert(P(<<"{x">>)),
     ?_assertNot(P(<<"World ">>)), ?_assertNot(P(<<"&amp;">>))].

%%====================================================================
%% 映射表
%%====================================================================

store_evicts_half_test() ->
    S = beamai_privacy_store:new(#{max => 10}),
    try
        [beamai_privacy_store:remember(S, integer_to_binary(I), <<"K">>, integer_to_binary(I)) || I <- lists:seq(1, 11)],
        ?assertEqual(6, beamai_privacy_store:size(S)),
        ?assertEqual(undefined, beamai_privacy_store:lookup(S, <<"1">>)),
        ?assertEqual(<<"11">>, beamai_privacy_store:lookup(S, <<"11">>))
    after
        beamai_privacy_store:close(S)
    end.
