%%%-------------------------------------------------------------------
%%% @doc Agent Card 签名（规范 §8.4）
%%%
%%% - 载荷：名片去掉 `signatures'、去掉 proto3 缺省值字段后，按
%%%   JCS（RFC 8785）规范化；
%%% - 签名：JWS（RFC 7515）分离载荷形式；受保护头至少含 `alg'、`kid'，
%%%   `typ' = `JOSE'，可选 `jku'；
%%% - 名片上的签名对象：`#{<<"protected">>, <<"signature">>}'（base64url 无填充）。
%%%
%%% 支持 ES256（P-256）、RS256、EdDSA（Ed25519）。
%%%
%%% 密钥可给：
%%% - `public_key' 记录（`#'ECPrivateKey'{}'、`#'RSAPrivateKey'{}' 及对应公钥）；
%%% - PEM 文本；
%%% - JWK map（EC P-256、OKP Ed25519、RSA）。
%%%
%%% ```erlang
%%% {ok, Signed} = beamai_a2a_card_sign:sign(Card, #{key => PrivPem, kid => <<"k1">>}),
%%% ok = beamai_a2a_card_sign:verify(Signed, #{<<"k1">> => PubPem}).
%%% '''
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_card_sign).

%% public_key.hrl 里大量记录没写类型，关掉 warn_untyped_record 的噪音
-compile([nowarn_untyped_record]).
-include_lib("public_key/include/public_key.hrl").

-export([
    sign/2,
    verify/2,
    canonicalize/1,
    signing_payload/1
]).

-define(ED25519_OID, {1, 3, 101, 112}).

%%====================================================================
%% API
%%====================================================================

%% @doc 给名片加一个签名（已有签名保留，便于密钥轮换）
%%
%% Cfg：`key'（必需）、`kid'（必需）、`alg'（缺省按密钥推断）、`jku'（可选）。
-spec sign(map(), map()) -> {ok, map()} | {error, term()}.
sign(Card, Cfg) ->
    try
        Key = load_private(maps:get(key, Cfg)),
        Alg = maps:get(alg, Cfg, default_alg(Key)),
        Kid = maps:get(kid, Cfg),
        Header0 = #{<<"alg">> => Alg, <<"kid">> => Kid, <<"typ">> => <<"JOSE">>},
        Header = case maps:get(jku, Cfg, undefined) of
            undefined -> Header0;
            Jku -> Header0#{<<"jku">> => Jku}
        end,
        Protected = b64(canonicalize(Header)),
        Input = <<Protected/binary, ".", (b64(signing_payload(Card)))/binary>>,
        Sig = b64(do_sign(Alg, Input, Key)),
        Existing = maps:get(<<"signatures">>, Card, []),
        {ok, Card#{<<"signatures">> => Existing ++ [#{<<"protected">> => Protected,
                                                     <<"signature">> => Sig}]}}
    catch
        throw:Reason -> {error, Reason};
        error:{badkey, K} -> {error, {missing_sign_option, K}};
        error:Reason -> {error, {sign_failed, Reason}}
    end.

%% @doc 验证名片签名：至少一个签名能用对应公钥验过即 ok
%%
%% Keys：`#{Kid => PublicKey}'，或 `fun((Kid, Header) -> {ok, PublicKey} | error)'。
-spec verify(map(), map() | fun((binary(), map()) -> {ok, term()} | error)) ->
    ok | {error, term()}.
verify(Card, Keys) ->
    case maps:get(<<"signatures">>, Card, []) of
        [] ->
            {error, unsigned};
        Sigs when is_list(Sigs) ->
            Payload = b64(signing_payload(Card)),
            Results = [verify_one(S, Payload, Keys) || S <- Sigs],
            case lists:member(ok, Results) of
                true -> ok;
                false -> {error, {no_valid_signature, Results}}
            end;
        _ ->
            {error, invalid_signatures}
    end.

%% @doc 签名载荷：去 signatures、去缺省值后 JCS 规范化
-spec signing_payload(map()) -> binary().
signing_payload(Card) ->
    canonicalize(strip_defaults(maps:remove(<<"signatures">>, Card))).

%% @doc JCS（RFC 8785）规范化
-spec canonicalize(term()) -> binary().
canonicalize(Term) ->
    iolist_to_binary(jcs(Term)).

%%====================================================================
%% 签名 / 验签
%%====================================================================

verify_one(#{<<"protected">> := P, <<"signature">> := S}, Payload, Keys) ->
    try
        Header = json:decode(unb64(P)),
        Alg = maps:get(<<"alg">>, Header),
        Kid = maps:get(<<"kid">>, Header),
        Pub = case resolve_key(Keys, Kid, Header) of
            {ok, K} -> load_public(K);
            error -> throw({unknown_kid, Kid})
        end,
        Input = <<P/binary, ".", Payload/binary>>,
        case do_verify(Alg, Input, unb64(S), Pub) of
            true -> ok;
            false -> {error, {bad_signature, Kid}}
        end
    catch
        throw:R -> {error, R};
        _:R -> {error, {verify_failed, R}}
    end;
verify_one(_, _, _) ->
    {error, malformed_signature}.

resolve_key(Keys, Kid, _Header) when is_map(Keys) ->
    maps:find(Kid, Keys);
resolve_key(Fun, Kid, Header) when is_function(Fun, 2) ->
    Fun(Kid, Header).

do_sign(<<"ES256">>, Input, #'ECPrivateKey'{} = Key) ->
    Der = public_key:sign(Input, sha256, Key),
    #'ECDSA-Sig-Value'{r = R, s = S} = public_key:der_decode('ECDSA-Sig-Value', Der),
    <<R:256, S:256>>;
do_sign(<<"RS256">>, Input, #'RSAPrivateKey'{} = Key) ->
    public_key:sign(Input, sha256, Key);
do_sign(<<"EdDSA">>, Input, #'ECPrivateKey'{} = Key) ->
    public_key:sign(Input, none, Key);
do_sign(Alg, _Input, _Key) ->
    throw({unsupported_alg, Alg}).

do_verify(<<"ES256">>, Input, <<R:256, S:256>>, {#'ECPoint'{}, _} = Pub) ->
    Der = public_key:der_encode('ECDSA-Sig-Value', #'ECDSA-Sig-Value'{r = R, s = S}),
    public_key:verify(Input, sha256, Der, Pub);
do_verify(<<"RS256">>, Input, Sig, #'RSAPublicKey'{} = Pub) ->
    public_key:verify(Input, sha256, Sig, Pub);
do_verify(<<"EdDSA">>, Input, Sig, {#'ECPoint'{}, _} = Pub) ->
    public_key:verify(Input, none, Sig, Pub);
do_verify(_Alg, _Input, _Sig, _Pub) ->
    false.

default_alg(#'RSAPrivateKey'{}) -> <<"RS256">>;
default_alg(#'ECPrivateKey'{parameters = {namedCurve, ?ED25519_OID}}) -> <<"EdDSA">>;
default_alg(#'ECPrivateKey'{}) -> <<"ES256">>.

%%====================================================================
%% 密钥
%%====================================================================

load_private(#'ECPrivateKey'{} = K) -> K;
load_private(#'RSAPrivateKey'{} = K) -> K;
load_private(Pem) when is_binary(Pem) -> pem_key(Pem);
load_private(#{<<"kty">> := _} = Jwk) -> jwk_private(Jwk);
load_private(_) -> throw(invalid_private_key).

load_public({#'ECPoint'{}, _} = K) -> K;
load_public(#'RSAPublicKey'{} = K) -> K;
load_public(#'ECPrivateKey'{publicKey = Pub, parameters = Params}) ->
    {#'ECPoint'{point = Pub}, Params};
load_public(#'RSAPrivateKey'{modulus = N, publicExponent = E}) ->
    #'RSAPublicKey'{modulus = N, publicExponent = E};
load_public(Pem) when is_binary(Pem) -> load_public(pem_key(Pem));
load_public(#{<<"kty">> := _} = Jwk) -> jwk_public(Jwk);
load_public(_) -> throw(invalid_public_key).

pem_key(Pem) ->
    case public_key:pem_decode(Pem) of
        [Entry | _] -> public_key:pem_entry_decode(Entry);
        [] -> throw(invalid_pem)
    end.

jwk_private(#{<<"kty">> := <<"EC">>, <<"crv">> := <<"P-256">>,
              <<"x">> := X, <<"y">> := Y, <<"d">> := D}) ->
    #'ECPrivateKey'{version = 1, privateKey = unb64(D),
                    parameters = {namedCurve, ?secp256r1},
                    publicKey = <<4, (unb64(X))/binary, (unb64(Y))/binary>>};
jwk_private(#{<<"kty">> := <<"OKP">>, <<"crv">> := <<"Ed25519">>,
              <<"x">> := X, <<"d">> := D}) ->
    #'ECPrivateKey'{version = 1, privateKey = unb64(D),
                    parameters = {namedCurve, ?ED25519_OID},
                    publicKey = unb64(X)};
jwk_private(#{<<"kty">> := <<"RSA">>} = J) ->
    I = fun(K) -> binary:decode_unsigned(unb64(maps:get(K, J))) end,
    #'RSAPrivateKey'{version = 'two-prime',
                     modulus = I(<<"n">>), publicExponent = I(<<"e">>),
                     privateExponent = I(<<"d">>), prime1 = I(<<"p">>), prime2 = I(<<"q">>),
                     exponent1 = I(<<"dp">>), exponent2 = I(<<"dq">>),
                     coefficient = I(<<"qi">>)};
jwk_private(_) ->
    throw(unsupported_jwk).

jwk_public(#{<<"kty">> := <<"EC">>, <<"crv">> := <<"P-256">>, <<"x">> := X, <<"y">> := Y}) ->
    {#'ECPoint'{point = <<4, (unb64(X))/binary, (unb64(Y))/binary>>},
     {namedCurve, ?secp256r1}};
jwk_public(#{<<"kty">> := <<"OKP">>, <<"crv">> := <<"Ed25519">>, <<"x">> := X}) ->
    {#'ECPoint'{point = unb64(X)}, {namedCurve, ?ED25519_OID}};
jwk_public(#{<<"kty">> := <<"RSA">>, <<"n">> := N, <<"e">> := E}) ->
    #'RSAPublicKey'{modulus = binary:decode_unsigned(unb64(N)),
                    publicExponent = binary:decode_unsigned(unb64(E))};
jwk_public(_) ->
    throw(unsupported_jwk).

%%====================================================================
%% 去缺省值（proto3 字段存在性）
%%====================================================================

%% 有显式存在性（optional）的字段即使是 false 也保留：capabilities 下的布尔量。
strip_defaults(M) when is_map(M) ->
    maps:fold(fun(K, V, Acc) ->
        V1 = strip_defaults(V),
        case is_default(K, V1) of
            true -> Acc;
            false -> Acc#{K => V1}
        end
    end, #{}, M);
strip_defaults(L) when is_list(L) ->
    [strip_defaults(E) || E <- L];
strip_defaults(V) ->
    V.

is_default(_K, []) -> true;
is_default(_K, <<>>) -> true;
is_default(_K, null) -> true;
is_default(K, false) ->
    not lists:member(K, [<<"streaming">>, <<"pushNotifications">>, <<"extendedAgentCard">>]);
is_default(_K, _V) -> false.

%%====================================================================
%% JCS（RFC 8785）
%%====================================================================

jcs(M) when is_map(M) ->
    Keys = lists:sort(fun(A, B) -> utf16(A) =< utf16(B) end, maps:keys(M)),
    [${, lists:join($,, [[jcs_string(K), $:, jcs(maps:get(K, M))] || K <- Keys]), $}];
jcs(L) when is_list(L) ->
    [$[, lists:join($,, [jcs(E) || E <- L]), $]];
jcs(true) -> <<"true">>;
jcs(false) -> <<"false">>;
jcs(null) -> <<"null">>;
jcs(B) when is_binary(B) -> jcs_string(B);
jcs(A) when is_atom(A) -> jcs_string(atom_to_binary(A, utf8));
jcs(I) when is_integer(I) -> integer_to_binary(I);
jcs(F) when is_float(F) -> es_number(F).

utf16(Bin) ->
    unicode:characters_to_binary(Bin, utf8, utf16).

jcs_string(B) ->
    [$", escape(B, []), $"].

escape(<<>>, Acc) -> lists:reverse(Acc);
escape(<<$", R/binary>>, Acc) -> escape(R, [<<"\\\"">> | Acc]);
escape(<<$\\, R/binary>>, Acc) -> escape(R, [<<"\\\\">> | Acc]);
escape(<<$\b, R/binary>>, Acc) -> escape(R, [<<"\\b">> | Acc]);
escape(<<$\t, R/binary>>, Acc) -> escape(R, [<<"\\t">> | Acc]);
escape(<<$\n, R/binary>>, Acc) -> escape(R, [<<"\\n">> | Acc]);
escape(<<$\f, R/binary>>, Acc) -> escape(R, [<<"\\f">> | Acc]);
escape(<<$\r, R/binary>>, Acc) -> escape(R, [<<"\\r">> | Acc]);
escape(<<C, R/binary>>, Acc) when C < 16#20 ->
    Hex = string:lowercase(integer_to_binary(C, 16)),
    Pad = binary:copy(<<"0">>, 4 - byte_size(Hex)),
    escape(R, [<<"\\u", Pad/binary, Hex/binary>> | Acc]);
escape(<<C, R/binary>>, Acc) -> escape(R, [C | Acc]).

%% ECMAScript Number::toString（RFC 8785 §3.2.2.3）
es_number(F) when F == 0.0 -> <<"0">>;
es_number(F) when F < 0 -> <<"-", (es_number(-F))/binary>>;
es_number(F) ->
    {Digits, Exp} = shortest(F),
    K = length(Digits),
    N = Exp,                        %% 值 = 0.Digits × 10^N
    if
        K =< N, N =< 21 ->
            list_to_binary(Digits ++ lists:duplicate(N - K, $0));
        0 < N, N =< 21 ->
            {Int, Frac} = lists:split(N, Digits),
            list_to_binary(Int ++ "." ++ Frac);
        -6 < N, N =< 0 ->
            list_to_binary("0." ++ lists:duplicate(-N, $0) ++ Digits);
        true ->
            E = N - 1,
            Sign = case E < 0 of true -> "-"; false -> "+" end,
            Mant = case Digits of
                [D] -> [D];
                [D | Rest] -> [D, $. | Rest]
            end,
            list_to_binary(Mant ++ "e" ++ Sign ++ integer_to_list(abs(E)))
    end.

%% 最短往返十进制位与指数：F = 0.D1D2…Dk × 10^N
shortest(F) ->
    S = float_to_list(F, [short]),
    {Mant, Exp10} = case string:split(S, "e") of
        [M, E] -> {M, list_to_integer(E)};
        [M] -> {M, 0}
    end,
    {IntPart, FracPart} = case string:split(Mant, ".") of
        [I, Fr] -> {I, Fr};
        [I] -> {I, ""}
    end,
    All = IntPart ++ FracPart,
    Lead = length(lists:takewhile(fun(C) -> C =:= $0 end, All)),
    Trimmed = string:trim(lists:nthtail(Lead, All), trailing, "0"),
    N = length(IntPart) - Lead + Exp10,
    {Trimmed, N}.

%%====================================================================
%% base64url
%%====================================================================

b64(Bin) ->
    base64:encode(Bin, #{mode => urlsafe, padding => false}).

unb64(Bin) ->
    base64:decode(Bin, #{mode => urlsafe, padding => false}).
