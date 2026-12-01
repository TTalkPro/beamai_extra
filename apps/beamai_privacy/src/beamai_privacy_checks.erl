%%%-------------------------------------------------------------------
%%% @doc 规则的值校验：校验位对不上的不算（口径照 yetone/magpie redact.go，MIT）。
%%% 全是纯函数，参数是命中的原文。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_privacy_checks).

-export([digits/1, luhn/1, valid_date/3, cn_id/1, iban/1]).

-define(ID_WEIGHTS, [7, 9, 10, 5, 8, 4, 2, 1, 6, 3, 7, 9, 10, 5, 8, 4, 2]).
-define(ID_CHECKS, <<"10X98765432">>).

%% @doc 只留数字
-spec digits(binary()) -> binary().
digits(Bin) -> << <<C>> || <<C>> <= Bin, C >= $0, C =< $9 >>.

%% @doc Luhn 校验（银行卡）。全同一个数字的不算（`0000…' 也能过 Luhn）
-spec luhn(binary()) -> boolean().
luhn(Bin) ->
    case digits(Bin) of
        <<>> -> false;
        <<D, Rest/binary>> = Ds ->
            case binary:matches(Rest, <<D>>) of
                L when length(L) =:= byte_size(Rest) -> false;
                _ ->
                    Rev = lists:reverse(binary_to_list(Ds)),
                    {Sum, _} = lists:foldl(fun(C, {Acc, I}) ->
                        X = C - $0,
                        V = case I rem 2 of
                                1 -> case 2 * X of Y when Y > 9 -> Y - 9; Y -> Y end;
                                0 -> X
                            end,
                        {Acc + V, I + 1}
                    end, {0, 0}, Rev),
                    Sum rem 10 =:= 0
            end
    end.

%% @doc 公历日期合法（年 1900–2100）
-spec valid_date(integer(), integer(), integer()) -> boolean().
valid_date(Y, M, D) when is_integer(Y), is_integer(M), is_integer(D) ->
    Y >= 1900 andalso Y =< 2100 andalso calendar:valid_date(Y, M, D);
valid_date(_, _, _) -> false.

%% @doc 中国 18 位身份证：出生日期合法 + 校验位（加权和 mod 11 查 10X98765432）
-spec cn_id(binary()) -> boolean().
cn_id(Bin) ->
    S = string:uppercase(Bin),
    case re:run(S, <<"^[1-9]\\d{16}[\\dX]$">>) of
        nomatch -> false;
        _ ->
            <<_:6/binary, Y:4/binary, M:2/binary, D:2/binary, _:3/binary, Check>> = S,
            valid_date(binary_to_integer(Y), binary_to_integer(M), binary_to_integer(D))
                andalso begin
                    <<Body:17/binary, _/binary>> = S,
                    Sum = lists:sum(lists:zipwith(fun(W, C) -> W * (C - $0) end,
                                                  ?ID_WEIGHTS, binary_to_list(Body))),
                    binary:at(?ID_CHECKS, Sum rem 11) =:= Check
                end
    end.

%% @doc IBAN：国家长度对 + mod-97 = 1。空格忽略
-spec iban(binary()) -> boolean().
iban(Bin) ->
    S = string:uppercase(binary:replace(Bin, <<" ">>, <<>>, [global])),
    case re:run(S, <<"^[A-Z]{2}\\d{2}[A-Z0-9]+$">>) of
        nomatch -> false;
        _ ->
            <<Country:2/binary, Head:2/binary, Rest/binary>> = S,
            case maps:get(Country, iban_lengths(), undefined) of
                Len when Len =:= byte_size(S) ->
                    Num = << <<(iban_digit(C))/binary>> || <<C>> <= <<Rest/binary, Country/binary, Head/binary>> >>,
                    binary_to_integer(Num) rem 97 =:= 1;
                _ ->
                    false
            end
    end.

iban_digit(C) when C >= $0, C =< $9 -> <<C>>;
iban_digit(C) -> integer_to_binary(C - 55).

%% 各国 IBAN 总长（常见的；不在表里的国家不认）
iban_lengths() ->
    #{<<"AD">> => 24, <<"AE">> => 23, <<"AT">> => 20, <<"BE">> => 16, <<"BG">> => 22,
      <<"BH">> => 22, <<"BR">> => 29, <<"CH">> => 21, <<"CY">> => 28, <<"CZ">> => 24,
      <<"DE">> => 22, <<"DK">> => 18, <<"EE">> => 20, <<"ES">> => 24, <<"FI">> => 18,
      <<"FR">> => 27, <<"GB">> => 22, <<"GI">> => 23, <<"GR">> => 27, <<"HR">> => 21,
      <<"HU">> => 28, <<"IE">> => 22, <<"IL">> => 23, <<"IS">> => 26, <<"IT">> => 27,
      <<"KW">> => 30, <<"KZ">> => 20, <<"LB">> => 28, <<"LI">> => 21, <<"LT">> => 20,
      <<"LU">> => 20, <<"LV">> => 21, <<"MC">> => 27, <<"MT">> => 31, <<"NL">> => 18,
      <<"NO">> => 15, <<"PK">> => 24, <<"PL">> => 28, <<"PT">> => 25, <<"QA">> => 29,
      <<"RO">> => 24, <<"RS">> => 22, <<"SA">> => 24, <<"SE">> => 24, <<"SI">> => 19,
      <<"SK">> => 24, <<"SM">> => 27, <<"TR">> => 26, <<"UA">> => 29}.
