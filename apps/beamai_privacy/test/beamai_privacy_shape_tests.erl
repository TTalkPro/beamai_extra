-module(beamai_privacy_shape_tests).

-include_lib("eunit/include/eunit.hrl").

-define(KEY, <<1:256>>).

fake(Kind, V) -> beamai_privacy_shape:fake(?KEY, Kind, V).

%% 每个位置的字符类别
classes(V) ->
    [if C >= $0, C =< $9 -> d; C >= $a, C =< $z -> l; C >= $A, C =< $Z -> u; true -> C end || <<C>> <= V].

deterministic_and_different_test() ->
    V = <<"sk-ant-abcdefghijklmnopqrstuvwx">>,
    F = fake(<<"API_KEY">>, V),
    ?assertEqual(F, fake(<<"API_KEY">>, V)),
    ?assertNotEqual(V, F),
    ?assertNotEqual(F, beamai_privacy_shape:fake(<<2:256>>, <<"API_KEY">>, V)),
    ?assertNotEqual(F, fake(<<"SECRET">>, V)).

api_key_keeps_prefix_test_() ->
    [{binary_to_list(V), fun() ->
          F = fake(<<"API_KEY">>, V),
          ?assertEqual(byte_size(V), byte_size(F)),
          ?assertEqual(classes(V), classes(F)),
          ?assert(beamai_privacy_rules:vendor_key(F))
      end} || V <- [<<"sk-ant-abcdefghijklmnopqrstuvwx">>, <<"ghp_ABCDEFGHIJKLMNOPQRSTUVWXYZabcdef1234">>,
                    <<"AKIAABCDEFGHIJKLMNOP">>, <<"xoxb-1234567890-abcdef">>]]
        ++ [?_assertEqual(<<"sk-ant-">>, binary:part(fake(<<"API_KEY">>, <<"sk-ant-abcdefghijklmnopqrstuvwx">>), 0, 7))].

jwt_keeps_segments_test() ->
    V = <<"eyJhbGciOiJIUzI1.eyJzdWIiOiIxMjM0.abcdefghijk">>,
    F = fake(<<"JWT">>, V),
    [A, B, _] = binary:split(F, <<".">>, [global]),
    ?assertMatch(<<"eyJ", _/binary>>, A),
    ?assertMatch(<<"eyJ", _/binary>>, B),
    ?assertEqual(classes(V), classes(F)).

checksums_broken_test_() ->
    [?_assertNot(beamai_privacy_checks:luhn(fake(<<"BANK_CARD">>, <<"4111 1111 1111 1111">>))),
     ?_assertEqual(classes(<<"4111 1111 1111 1111">>), classes(fake(<<"BANK_CARD">>, <<"4111 1111 1111 1111">>))),
     ?_assertNot(beamai_privacy_checks:cn_id(fake(<<"ID_NUMBER">>, <<"11010519491231002X">>))),
     ?_assertNot(beamai_privacy_checks:iban(fake(<<"IBAN">>, <<"GB82WEST12345698765432">>)))].

hex_and_base58_test_() ->
    Hex = <<"dop_v1_4c0883a69102937d6231471b5dbb6204fe5129617082792ae468d01a3f362318ab">>,
    Wif = <<"5HueCGU8rMjxEXxiPuD5BDku4MkFqeZyd4dZ1jvhTVqvbTLvyTJ">>,
    [?_assertMatch({match, _}, re:run(fake(<<"SECRET">>, <<"4c0883a69102937d6231471b5dbb6204">>), <<"^[0-9a-f]{32}$">>)),
     ?_assertEqual(nomatch, re:run(fake(<<"CRYPTO">>, Wif), <<"[0OIl]">>)),
     ?_assertNot(beamai_privacy_checks:wif(fake(<<"CRYPTO">>, Wif))),
     ?_assertEqual(byte_size(Hex), byte_size(fake(<<"API_KEY">>, Hex)))].

non_ascii_kept_test() ->
    V = unicode:characters_to_binary("口令A1b2-C3d4"),
    F = fake(<<"PASSWORD">>, V),
    ?assertEqual(binary:part(V, 0, 6), binary:part(F, 0, 6)),
    ?assertEqual(classes(V), classes(F)).
