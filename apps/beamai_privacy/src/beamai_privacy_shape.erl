%%%-------------------------------------------------------------------
%%% @doc 形状替身（2.5.0，设计见 designs/privacy_catalog_cues.md §6）：
%%% 给「保留密钥格式」用——不换成占位符，而是换成**同格式**的假值，上游模型看到的
%%% 仍「像真的」（例如它要写进配置文件时格式不会乱），回复里再由宿主按映射换回原值。
%%%
%%% - **确定性**：同一把钥匙、同一类型、同一个值 ⇒ 同一个替身（HMAC-SHA256 驱动）；
%%% - **保格式**：长度、每个位置的字符类别（数字 / 小写 / 大写；十六进制仍是十六进制，
%%%   Base58 仍在 Base58 字母表里）、分隔符与非 ASCII 字符原样、已知前缀（`sk-' `ghp_'
%%%   `AKIA' `xoxb-' …，JWT 每段开头的 `eyJ'）原样；
%%% - **不会是真值**：不等于原值；有校验的格式（BANK_CARD 的 Luhn、ID_NUMBER 的校验位、
%%%   IBAN 的 mod-97）生成**校验不通过**的替身，免得替身被当成另一个真号码。
%%%
%%% 只对密钥类、号码类有意义；人名、地址这类仍用占位符。还原由宿主做（替身没有括号，
%%% 宿主按字面映射替换）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_privacy_shape).

-export([fake/3]).

-define(B58, "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz").
-define(PREFIX_RE,
        "^(?:sk-ant-|sk-proj-|sk-or-|sk_live_|sk-|ghp_|github_pat_|glpat-|AIza|xox[abprs]-|AKIA|ASIA|hf_|gsk_"
        "|xai-|npm_|pypi-|ark-|dop_v1_|lgk-)").

%% @doc 值 ⇒ 同格式的确定性替身（Key 为 32 字节钥匙）
-spec fake(binary(), binary(), binary()) -> binary().
fake(Key, Kind, Value) ->
    fake(Key, Kind, Value, 0).

fake(Key, Kind, Value, Round) when Round < 16 ->
    {Keep, Body} = split_prefix(Kind, Value),
    Alpha = alphabets(Kind, Body),
    Stream = stream(Key, Kind, Value, Round, byte_size(Body)),
    Fake0 = <<Keep/binary, (replace(Kind, Body, Alpha, Stream))/binary>>,
    Fake = break_check(Kind, Fake0),
    case Fake =:= Value of
        true -> fake(Key, Kind, Value, Round + 1);
        false -> Fake
    end;
fake(_Key, _Kind, Value, _Round) ->
    %% 极端情况（全是不可替换的字符）：原样回，宿主应改用占位符
    Value.

%%====================================================================
%% 内部
%%====================================================================

%% 原样保留的前缀
split_prefix(<<"API_KEY">>, Value) ->
    case re:run(Value, ?PREFIX_RE, [{capture, first, index}]) of
        {match, [{0, L}]} -> {binary:part(Value, 0, L), binary:part(Value, L, byte_size(Value) - L)};
        nomatch -> {<<>>, Value}
    end;
split_prefix(_Kind, Value) ->
    {<<>>, Value}.

%% 各字符类别用的字母表：十六进制的值仍用十六进制，Base58 的值仍用 Base58
alphabets(Kind, Body) ->
    Letters = [C || <<C>> <= Body, (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z)],
    Hex = Letters =/= [] andalso lists:all(fun(C) -> (C >= $a andalso C =< $f) orelse (C >= $A andalso C =< $F) end, Letters),
    B58 = Kind =:= <<"CRYPTO">> andalso
        lists:all(fun(C) -> lists:member(C, ?B58) end, [C || <<C>> <= Body, C < 128,
                                                             (C >= $0 andalso C =< $9) orelse C >= $A]),
    if
        Hex -> #{digit => "0123456789", lower => "abcdef", upper => "ABCDEF"};
        B58 -> #{digit => "123456789", lower => "abcdefghijkmnopqrstuvwxyz", upper => "ABCDEFGHJKLMNPQRSTUVWXYZ"};
        true -> #{digit => "0123456789", lower => "abcdefghijklmnopqrstuvwxyz", upper => "ABCDEFGHIJKLMNOPQRSTUVWXYZ"}
    end.

%% 够长的伪随机字节流（每个可替换字符用一个字节）
stream(Key, Kind, Value, Round, N) ->
    stream(Key, Kind, Value, Round, N, 0, <<>>).

stream(_Key, _Kind, _Value, _Round, N, _I, Acc) when byte_size(Acc) >= N -> Acc;
stream(Key, Kind, Value, Round, N, I, Acc) ->
    Block = crypto:mac(hmac, sha256, Key, [<<"shape">>, 0, Kind, 0, Value, 0, <<Round:8, I:32>>]),
    stream(Key, Kind, Value, Round, N, I + 1, <<Acc/binary, Block/binary>>).

%% 逐字节替换：ASCII 的数字 / 小写 / 大写换成同类字符；其余（分隔符、UTF-8 字节）原样；
%% JWT 每段开头的 eyJ 原样
replace(Kind, Body, Alpha, Stream) ->
    KeepAt = case Kind of
                 <<"JWT">> -> jwt_heads(Body);
                 _ -> #{}
             end,
    replace(Body, 0, Alpha, Stream, KeepAt, <<>>).

replace(<<>>, _I, _Alpha, _Stream, _KeepAt, Acc) -> Acc;
replace(<<C, Rest/binary>>, I, Alpha, Stream, KeepAt, Acc) ->
    R = binary:at(Stream, I),
    Out = case maps:is_key(I, KeepAt) of
              true -> C;
              false ->
                  if
                      C >= $0, C =< $9 -> pick(maps:get(digit, Alpha), R);
                      C >= $a, C =< $z -> pick(maps:get(lower, Alpha), R);
                      C >= $A, C =< $Z -> pick(maps:get(upper, Alpha), R);
                      true -> C
                  end
          end,
    replace(Rest, I + 1, Alpha, Stream, KeepAt, <<Acc/binary, Out>>).

pick(Chars, R) -> lists:nth(R rem length(Chars) + 1, Chars).

%% JWT：每段开头的「eyJ」三个字节的下标
jwt_heads(Body) ->
    Starts = [0 | [P + 1 || {P, 1} <- binary:matches(Body, <<".">>)]],
    maps:from_keys([S + D || S <- Starts, D <- [0, 1, 2], S + 3 =< byte_size(Body),
                             binary:part(Body, S, 3) =:= <<"eyJ">>], true).

%% 有校验的格式：保证替身校验不通过
break_check(<<"BANK_CARD">>, V) -> until_false(V, fun beamai_privacy_checks:luhn/1, 10);
break_check(<<"ID_NUMBER">>, V) -> until_false(V, fun beamai_privacy_checks:cn_id/1, 10);
break_check(<<"IBAN">>, V) -> until_false(V, fun beamai_privacy_checks:iban/1, 10);
break_check(_Kind, V) -> V.

%% 校验通过就把最后一个数字加 1（模 10），直到不通过（至多试 10 次：改一位数字
%% Luhn / mod-97 / 身份证校验位都会变，第一次就不通过）
until_false(V, _Check, 0) -> V;
until_false(V, Check, Left) ->
    case Check(V) of
        false -> V;
        true ->
            case last_digit(V) of
                none -> V;
                Pos ->
                    <<A:Pos/binary, D, B/binary>> = V,
                    until_false(<<A/binary, ($0 + (D - $0 + 1) rem 10), B/binary>>, Check, Left - 1)
            end
    end.

last_digit(V) ->
    case [P || {P, 1} <- binary:matches(V, [<<D>> || D <- lists:seq($0, $9)])] of
        [] -> none;
        Ps -> lists:max(Ps)
    end.
