%%%-------------------------------------------------------------------
%%% @doc 名片签名：JCS 规范化与 JWS 签名 / 验签
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_card_sign_tests).

-include_lib("eunit/include/eunit.hrl").
-compile([nowarn_untyped_record]).
-include_lib("public_key/include/public_key.hrl").

-define(S, beamai_a2a_card_sign).

%%====================================================================
%% JCS（RFC 8785）
%%====================================================================

jcs_key_order_and_whitespace_test() ->
    ?assertEqual(<<"{\"a\":[1,true,null],\"b\":\"x\"}">>,
                 ?S:canonicalize(#{<<"b">> => <<"x">>, <<"a">> => [1, true, null]})).

jcs_utf16_key_order_test() ->
    %% RFC 8785 §3.2.3：按 UTF-16 码元排序：
    %% "\r"（0x000D）< "€"（0x20AC）< "😀"（0xD83D 0xDE00）
    Euro = <<"€"/utf8>>,
    Emoji = <<"😀"/utf8>>,
    Out = ?S:canonicalize(#{Emoji => 1, Euro => 2, <<"\r">> => 3}),
    ?assertEqual(<<"{\"\\r\":3,\"", Euro/binary, "\":2,\"", Emoji/binary, "\":1}">>, Out).

jcs_string_escape_test() ->
    ?assertEqual(<<"\"a\\\"b\\\\c\\n\\u001f\"">>, ?S:canonicalize(<<"a\"b\\c\n", 31>>)),
    %% 非 ASCII 原样输出
    ?assertEqual(<<"\"", "é"/utf8, "\"">>, ?S:canonicalize(<<"é"/utf8>>)).

jcs_numbers_test() ->
    %% RFC 8785 附录 B 的部分样例
    Cases = [{0.0, <<"0">>}, {-0.0, <<"0">>}, {1.0, <<"1">>}, {-1.5, <<"-1.5">>},
             {1.0e21, <<"1e+21">>}, {1.0e20, <<"100000000000000000000">>},
             {1.0e-7, <<"1e-7">>}, {0.000001, <<"0.000001">>},
             {9007199254740992.0, <<"9007199254740992">>},
             {295147905179352830000.0, <<"295147905179352830000">>},
             {5.0e-324, <<"5e-324">>}, {1.7976931348623157e308, <<"1.7976931348623157e+308">>},
             {333333333.3333333, <<"333333333.3333333">>},
             {0.1, <<"0.1">>}, {123, <<"123">>}],
    [?assertEqual({F, Want}, {F, ?S:canonicalize(F)}) || {F, Want} <- Cases].

%%====================================================================
%% JWS
%%====================================================================

card() ->
    {ok, C} = beamai_a2a_card:generate(#{name => <<"Echo">>, description => <<"Echoes">>,
                                         url => <<"https://agent.example.com/a2a">>}),
    C.

sign_verify_es256_test() ->
    Priv = public_key:generate_key({namedCurve, secp256r1}),
    roundtrip(Priv, <<"ES256">>).

sign_verify_rs256_test_() ->
    {timeout, 60, fun() ->
        Priv = public_key:generate_key({rsa, 2048, 65537}),
        roundtrip(Priv, <<"RS256">>)
    end}.

sign_verify_eddsa_test() ->
    Priv = public_key:generate_key({namedCurve, ed25519}),
    roundtrip(Priv, <<"EdDSA">>).

roundtrip(Priv, Alg) ->
    {ok, Signed} = ?S:sign(card(), #{key => Priv, kid => <<"k1">>}),
    [#{<<"protected">> := P, <<"signature">> := _}] = maps:get(<<"signatures">>, Signed),
    Header = json:decode(base64:decode(P, #{mode => urlsafe, padding => false})),
    ?assertEqual(#{<<"alg">> => Alg, <<"kid">> => <<"k1">>, <<"typ">> => <<"JOSE">>}, Header),
    ?assertEqual(ok, ?S:verify(Signed, #{<<"k1">> => Priv})),
    %% 经 JSON 往返仍然可验（载荷是规范化后的，与键序无关）
    Wire = json:decode(beamai_utils:encode_json(Signed)),
    ?assertEqual(ok, ?S:verify(Wire, fun(<<"k1">>, _) -> {ok, Priv}; (_, _) -> error end)),
    %% 篡改即失败
    ?assertMatch({error, {no_valid_signature, _}},
                 ?S:verify(Signed#{<<"description">> => <<"evil">>}, #{<<"k1">> => Priv})),
    %% 未知 kid
    ?assertMatch({error, {no_valid_signature, [{error, {unknown_kid, <<"k1">>}}]}},
                 ?S:verify(Signed, #{<<"other">> => Priv})).

key_rotation_test() ->
    K1 = public_key:generate_key({namedCurve, secp256r1}),
    K2 = public_key:generate_key({namedCurve, ed25519}),
    {ok, S1} = ?S:sign(card(), #{key => K1, kid => <<"old">>}),
    {ok, S2} = ?S:sign(S1, #{key => K2, kid => <<"new">>}),
    ?assertEqual(2, length(maps:get(<<"signatures">>, S2))),
    %% 只认新钥也能过
    ?assertEqual(ok, ?S:verify(S2, #{<<"new">> => K2})),
    ?assertEqual(ok, ?S:verify(S2, #{<<"old">> => K1})).

pem_and_jwk_keys_test() ->
    #'ECPrivateKey'{privateKey = D, publicKey = <<4, X:32/binary, Y:32/binary>>} = Priv =
        public_key:generate_key({namedCurve, secp256r1}),
    Pem = public_key:pem_encode([public_key:pem_entry_encode('ECPrivateKey', Priv)]),
    B64 = fun(B) -> base64:encode(B, #{mode => urlsafe, padding => false}) end,
    Jwk = #{<<"kty">> => <<"EC">>, <<"crv">> => <<"P-256">>, <<"x">> => B64(X), <<"y">> => B64(Y)},
    {ok, Signed} = ?S:sign(card(), #{key => Pem, kid => <<"pem">>}),
    ?assertEqual(ok, ?S:verify(Signed, #{<<"pem">> => Jwk})),
    {ok, Signed2} = ?S:sign(card(), #{key => Jwk#{<<"d">> => B64(D)}, kid => <<"jwk">>}),
    ?assertEqual(ok, ?S:verify(Signed2, #{<<"jwk">> => Pem})).

generate_with_sign_option_test() ->
    Priv = public_key:generate_key({namedCurve, secp256r1}),
    {ok, C} = beamai_a2a_card:generate(#{name => <<"A">>, description => <<"d">>, url => <<"u">>,
                                         sign => #{key => Priv, kid => <<"k">>}}),
    ?assertEqual(ok, ?S:verify(C, #{<<"k">> => Priv})).

unsigned_test() ->
    ?assertEqual({error, unsigned}, ?S:verify(card(), #{})).
