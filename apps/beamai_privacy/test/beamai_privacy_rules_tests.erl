-module(beamai_privacy_rules_tests).

-include_lib("eunit/include/eunit.hrl").

-define(U(S), unicode:characters_to_binary(S)).

all_on() -> maps:from_list([{K, true} || #{kind := K} <- beamai_privacy_rules:catalog()]).

%% 某类型在正文里认出的值
found(Kind, Text) -> found(Kind, Text, all_on()).
found(Kind, Text, Enabled) ->
    %% 同一处可能被同一类型的两条规则认出（去重叠在 beamai_privacy_mask 里做），这里按值去重
    lists:usort([binary:part(Text, S, E - S) || #{kind := K, start := S, 'end' := E} <- beamai_privacy_rules:find_all(Text, Enabled),
                                                K =:= Kind]).

%%====================================================================
%% 类型目录
%%====================================================================

catalog_shape_test() ->
    C = beamai_privacy_rules:catalog(),
    Kinds = [K || #{kind := K} <- C],
    ?assertEqual(length(Kinds), length(lists:usort(Kinds))),
    ?assertEqual(22, length(C)),
    [begin
         ?assert(lists:member(G, [secret, pii, network])),
         ?assert(lists:member(Cl, [secret, pii, network])),
         ?assert(is_boolean(D)),
         ?assert(byte_size(Zh) > 0 andalso byte_size(En) > 0),
         %% 英文名称不含中日韩字符（英文说明里会举中文 / 日文提示词的例子，不查）
         ?assertEqual(nomatch, re:run(En, "[\\x{3000}-\\x{9fff}]", [unicode])),
         ?assertNot(maps:is_key(rules, E))
     end || #{group := G, class := Cl, default := D, name := #{zh := Zh, en := En}} = E <- C],
    %% 与 builtin/0 同源：每条规则的类型都在目录里
    ?assertEqual([], lists:usort([K || #{kind := K} <- beamai_privacy_rules:builtin()]) -- Kinds).

%% 每一类的样例都会被认成这一类（目录与规则对得上）
catalog_examples_test_() ->
    [{binary_to_list(K), fun() ->
          case Det of
              heuristic -> ?assertNotEqual([], beamai_privacy_zhname:find(Ex));
              model -> ok;
              _ -> ?assertNotEqual([], found(K, Ex))
          end
      end} || #{kind := K, example := Ex, detector := Det} <- beamai_privacy_rules:catalog()].

defaults_test() ->
    D = maps:from_list([{K, Def} || #{kind := K, default := Def} <- beamai_privacy_rules:catalog()]),
    ?assertEqual(#{<<"SSN">> => true, <<"SERIAL">> => true, <<"CRYPTO">> => true, <<"IP">> => false,
                   <<"HOME_USER">> => false, <<"USER_HOST">> => false, <<"BUCKET">> => false},
                 maps:with([<<"SSN">>, <<"SERIAL">>, <<"CRYPTO">>, <<"IP">>, <<"HOME_USER">>, <<"USER_HOST">>, <<"BUCKET">>], D)),
    %% 缺省开关下关着的类型不出
    ?assertEqual([], found(<<"HOME_USER">>, <<"cd /home/zhangsan/x">>, #{})).

network_group_switch_test() ->
    T = <<"S/N: C02XK1ABJGH5 and 00:1A:2B:3C:4D:5E">>,
    ?assertEqual([<<"C02XK1ABJGH5">>], found(<<"SERIAL">>, T, #{})),
    ?assertEqual([], found(<<"SERIAL">>, T, #{network => false})),
    %% 兼容：MAC 的开关分组仍是 pii
    ?assertEqual([<<"00:1A:2B:3C:4D:5E">>], found(<<"MAC">>, T, #{network => false})),
    ?assertEqual([], found(<<"MAC">>, T, #{pii => false})).

%%====================================================================
%% 新类型：认什么、不认什么
%%====================================================================

ssn_test_() ->
    F = fun(T) -> found(<<"SSN">>, T) end,
    [?_assertEqual([<<"123-45-6789">>], F(<<"SSN 123-45-6789">>)),
     ?_assertEqual([<<"123 45 6789">>], F(<<"Social Security Number: 123 45 6789">>)),
     ?_assertEqual([<<"123456789">>], F(?U("社会安全号码：123456789"))),
     ?_assertEqual([], F(<<"000-12-3456">>)),
     ?_assertEqual([], F(<<"666-12-3456 and 912-34-5678">>)),
     ?_assertEqual([], F(<<"123-00-6789 123-45-0000">>)),
     ?_assertEqual([], F(<<"order 123456789">>)),
     ?_assertEqual([], F(<<"2026-01-1234-5">>))].

serial_test_() ->
    F = fun(T) -> found(<<"SERIAL">>, T) end,
    [?_assertEqual([<<"C02XK1ABJGH5">>], F(<<"S/N: C02XK1ABJGH5">>)),
     ?_assertEqual([<<"SN-2026-0042A">>], F(?U("设备序列号：SN-2026-0042A"))),
     ?_assertEqual([<<"ABC123456">>], F(<<"Serial Number ABC123456">>)),
     ?_assertEqual([], F(?U("序列号：ABCDEFGH"))),
     ?_assertEqual([], F(<<"DSN: AB12CD34">>)),
     ?_assertEqual([], F(<<"SN: 12">>))].

home_user_test_() ->
    F = fun(T) -> found(<<"HOME_USER">>, T) end,
    [?_assertEqual([<<"zhangsan">>], F(<<"cd /home/zhangsan/project">>)),
     ?_assertEqual([<<"david">>], F(<<"open /Users/david">>)),
     ?_assertEqual([<<"lilei">>], F(<<"C:\\Users\\lilei\\Desktop\\a.txt">>)),
     ?_assertEqual([], F(<<"/home/runner/work /Users/Shared/x /home/root/">>))].

user_host_test_() ->
    F = fun(T) -> found(<<"USER_HOST">>, T) end,
    [?_assertEqual([<<"david@nas">>], F(<<"david@nas:~/src$ make">>)),
     ?_assertEqual([<<"root@web-01">>], F(<<"root@web-01:/etc# ls">>)),
     ?_assertEqual([<<"deploy@10.0.0.5">>], F(<<"ssh -p 2222 deploy@10.0.0.5">>)),
     ?_assertEqual([], F(<<"git clone git@github.com:org/repo.git">>)),
     ?_assertEqual([], F(<<"write to a@b.com today">>))].

bucket_test_() ->
    F = fun(T) -> found(<<"BUCKET">>, T) end,
    [?_assertEqual([<<"acme-prod-logs">>], F(<<"aws s3 cp s3://acme-prod-logs/2026/ .">>)),
     ?_assertEqual([<<"acme-data">>], F(<<"https://acme-data.s3.us-east-1.amazonaws.com/f.csv">>)),
     ?_assertEqual([<<"acme-raw">>], F(<<"https://s3.amazonaws.com/acme-raw/x">>)),
     ?_assertEqual([<<"acme-img">>], F(<<"https://acme-img.oss-cn-hangzhou.aliyuncs.com/a.png">>)),
     ?_assertEqual([<<"acme-cos">>], F(<<"acme-cos.cos.ap-shanghai.myqcloud.com">>)),
     ?_assertEqual([<<"acme-public">>], F(<<"https://storage.googleapis.com/acme-public/x">>)),
     ?_assertEqual([<<"acmestore">>], F(<<"https://acmestore.blob.core.windows.net/c">>)),
     ?_assertEqual([], F(<<"s3://example-bucket/x s3://my-bucket/y">>))].

-define(WIF, <<"5HueCGU8rMjxEXxiPuD5BDku4MkFqeZyd4dZ1jvhTVqvbTLvyTJ">>).
-define(XPRV, <<"xprv9s21ZrQH143K3QTDL4LXw2F7HEK3wJUD2nW2nRk4stbPy6cq3jPPqjiChkVvvNKmPGJxWUtg6LnF5kejMRNNU3TGtRBeJgk33yuGBxrMPHi">>).
-define(MNEMONIC, <<"abandon abandon abandon abandon abandon abandon abandon abandon abandon abandon abandon about">>).

crypto_test_() ->
    F = fun(T) -> found(<<"CRYPTO">>, T) end,
    BadWif = <<(binary:part(?WIF, 0, byte_size(?WIF) - 1))/binary, "K">>,
    Eth = <<"4c0883a69102937d6231471b5dbb6204fe5129617082792ae468d01a3f362318">>,
    [?_assertEqual([?WIF], F(<<"wif ", ?WIF/binary>>)),
     ?_assertEqual([], F(<<"wif ", BadWif/binary>>)),
     ?_assertEqual([?XPRV], F(<<"master ", ?XPRV/binary, " end">>)),
     ?_assertEqual([?MNEMONIC], F(<<"my seed is ", ?MNEMONIC/binary, " ok thanks">>)),
     ?_assertEqual([], F(binary:copy(<<"abandon ">>, 12))),
     ?_assertEqual([<<"0x", Eth/binary>>], F(<<"private key: 0x", Eth/binary>>)),
     ?_assertEqual([Eth], F(?U(["私钥=", Eth]))),
     ?_assertEqual([], F(<<"commit ", Eth/binary>>)),
     %% 地址是公开信息，不遮
     ?_assertEqual([], F(<<"send to 0x52908400098527886E0F7030069857D2E4169EE7">>))].

%%====================================================================
%% 校验函数
%%====================================================================

checks_test_() ->
    C = beamai_privacy_checks,
    [?_assertEqual({ok, <<0, 1, 2, 3>>}, C:base58_decode(<<"1Ldp">>)),
     ?_assertEqual(error, C:base58_decode(<<"0OIl">>)),
     ?_assert(C:wif(?WIF)),
     ?_assertNot(C:wif(<<"5HueCGU8rMjxEXxiPuD5BDku4MkFqeZyd4dZ1jvhTVqvbTLvyTK">>)),
     ?_assert(C:xprv(?XPRV)),
     ?_assertNot(C:xprv(?WIF)),
     ?_assert(C:bip39(binary:split(?MNEMONIC, <<" ">>, [global]))),
     ?_assertNot(C:bip39(lists:duplicate(12, <<"abandon">>))),
     ?_assertNot(C:bip39(lists:duplicate(11, <<"abandon">>))),
     ?_assert(C:bip39(binary:split(<<"legal winner thank year wave sausage worth useful legal winner thank yellow">>,
                                   <<" ">>, [global]))),
     ?_assertEqual(0, C:bip39_index(<<"abandon">>)),
     ?_assertEqual(2047, C:bip39_index(<<"zoo">>)),
     ?_assertEqual(undefined, C:bip39_index(<<"blockchain">>))].
