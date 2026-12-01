%%%-------------------------------------------------------------------
%%% @doc git 风格的 glob（deny 条目用）。
%%%
%%% `*' / `?' 不跨 `/'；整段的 `**' 跨目录（`a/**/b' 含 `a/b'）；`[...]' 字符类
%%% （`!' / `^' 取反，没闭合的 `[' 当字面）；`{a,b}' 选一；`\x' 转义。整串匹配。
%%% 只做 POSIX（大小写敏感）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_sandbox_glob).

-export([compile/1, matches/2]).

%% @doc glob ⇒ 编好的正则；编不出来 ⇒ undefined（调用方失败即拒）
-spec compile(binary()) -> re:mp() | undefined.
compile(Pattern) ->
    try
        Body = translate(Pattern, 0, byte_size(Pattern)),
        case re:compile(iolist_to_binary(["^", Body, "$"]), [dotall, unicode]) of
            {ok, MP} -> MP;
            {error, _} -> undefined
        end
    catch
        _:_ -> undefined
    end.

%% @doc 整串匹配
-spec matches(re:mp(), binary()) -> boolean().
matches(MP, Path) -> re:run(Path, MP) =/= nomatch.

%%====================================================================
%% 内部
%%====================================================================

at(P, I) -> binary:at(P, I).

translate(P, Start, End) -> translate(P, Start, Start, End, []).

translate(_P, I, _Start, End, Acc) when I >= End -> lists:reverse(Acc);
translate(P, I, Start, End, Acc) ->
    case at(P, I) of
        $* ->
            Dbl = I + 1 < End andalso at(P, I + 1) =:= $*,
            AtStart = I =:= Start orelse at(P, I - 1) =:= $/,
            J = I + 2,
            AtEnd = J =:= End orelse (J < End andalso at(P, J) =:= $/),
            case Dbl andalso AtStart andalso AtEnd of
                true when J =:= End -> translate(P, J, Start, End, [<<".*">> | Acc]);
                true -> translate(P, J + 1, Start, End, [<<"(?:.*/)?">> | Acc]);
                false -> translate(P, I + 1, Start, End, [<<"[^/]*">> | Acc])
            end;
        $? ->
            translate(P, I + 1, Start, End, [<<"[^/]">> | Acc]);
        $[ ->
            case try_class(P, I, End) of
                {Cls, Next} -> translate(P, Next, Start, End, [Cls | Acc]);
                undefined -> translate(P, I + 1, Start, End, [<<"\\[">> | Acc])
            end;
        ${ ->
            case try_alternation(P, I, End) of
                {Alt, Next} -> translate(P, Next, Start, End, [Alt | Acc]);
                undefined -> translate(P, I + 1, Start, End, [<<"\\{">> | Acc])
            end;
        $\\ when I + 1 < End ->
            translate(P, I + 2, Start, End, [escape(at(P, I + 1)) | Acc]);
        C ->
            translate(P, I + 1, Start, End, [escape(C) | Acc])
    end.

%% [...] ⇒ {正则, 下一位置}；没闭合 ⇒ undefined
try_class(P, Open, End) ->
    I0 = Open + 1,
    Negate = I0 < End andalso (at(P, I0) =:= $! orelse at(P, I0) =:= $^),
    Head = case Negate of true -> <<"[^/">>; false -> <<"[">> end,
    class_loop(P, case Negate of true -> I0 + 1; false -> I0 end, End, true, [Head]).

class_loop(_P, I, End, _First, _Acc) when I >= End -> undefined;
class_loop(P, I, End, First, Acc) ->
    case at(P, I) of
        $] when not First ->
            {iolist_to_binary(lists:reverse([<<"]">> | Acc])), I + 1};
        $\\ when I + 1 < End ->
            class_loop(P, I + 2, End, false, [<<$\\, (at(P, I + 1))>> | Acc]);
        $- when not First, I + 1 < End ->
            case at(P, I + 1) of
                $] -> class_loop(P, I + 1, End, false, [<<"\\-">> | Acc]);
                _ -> class_loop(P, I + 1, End, First, [<<"-">> | Acc])
            end;
        C when C =:= $\\; C =:= $[; C =:= $]; C =:= $^; C =:= $- ->
            class_loop(P, I + 1, End, false, [<<$\\, C>> | Acc]);
        C ->
            class_loop(P, I + 1, End, false, [<<C>> | Acc])
    end.

%% {a,b} ⇒ {正则, 下一位置}；没闭合 ⇒ undefined
try_alternation(P, Open, End) ->
    alt_loop(P, Open + 1, End, 0, [], Open + 1).

alt_loop(_P, I, End, _Depth, _Parts, _PartStart) when I >= End -> undefined;
alt_loop(P, I, End, Depth, Parts, PartStart) ->
    case at(P, I) of
        $\\ -> alt_loop(P, I + 2, End, Depth, Parts, PartStart);
        ${ -> alt_loop(P, I + 1, End, Depth + 1, Parts, PartStart);
        $} when Depth =:= 0 ->
            All = lists:reverse([{PartStart, I} | Parts]),
            Alts = [translate(P, A, B) || {A, B} <- All],
            {iolist_to_binary(["(?:", lists:join("|", Alts), ")"]), I + 1};
        $} -> alt_loop(P, I + 1, End, Depth - 1, Parts, PartStart);
        $, when Depth =:= 0 -> alt_loop(P, I + 1, End, Depth, [{PartStart, I} | Parts], I + 1);
        _ -> alt_loop(P, I + 1, End, Depth, Parts, PartStart)
    end.

escape(C) ->
    case lists:member(C, "\\*+?|{}[]()^$.#") of
        true -> <<$\\, C>>;
        false ->
            case C of
                $\s -> <<"\\ ">>;
                $\t -> <<"\\t">>;
                $\n -> <<"\\n">>;
                $\r -> <<"\\r">>;
                $\f -> <<"\\f">>;
                _ -> <<C>>
            end
    end.
