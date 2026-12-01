%%%-------------------------------------------------------------------
%%% @doc 还原（照 magpie redact.go 的
%%% `restore' 与 writer.go 的流式扣留）。
%%%
%%% ═══ 容错 ═══ 模型回来的占位符可能被改过：括号少 / 多（0–3 个）、`{{ X }}' 带
%%% 空格、大小写变了、括号被写成 `%7B' `&#123;' `&#x7B;' `&lbrace;' `\{'。认出来后
%%% 按**规范形**查映射；查不到的原样留着。
%%%
%%% ═══ 转义 ═══ 还原的值按出现的位置转义：括号是 `%7B' ⇒ URL 编码；`&…;' ⇒ HTML
%%% 转义；调用方说在 JSON 字符串里（`#{json => true}'）⇒ JSON 转义。
%%%
%%% ═══ 流式 ═══ `stream/2' ⇒ 还原器状态；`push/2' 喂一段 ⇒ `{能放出去的（已还原）,
%%% 新状态}'：末尾**可能是占位符的开头**就扣住，下一段来拼上再看；`finish/1' 放出
%%% 剩下的。⭐ 任意切分点逐段喂 ≡ 一次性 `restore'（判据随机钉着）。
%%% Erlang 的 re 没有部分匹配（Java 的 hitEnd），「还能不能长成占位符」由
%%% `partial/1' 这个小状态机按同一文法判定。
%%% 裸写（没有括号）的形式只认大写开头的类型名，免得每段末尾的普通单词都被扣住。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_privacy_restore).

-export([restore/2, restore/3, stream/1, stream/2, push/2, finish/1]).

-ifdef(TEST).
-export([partial/1, hold_from/1]).
-endif.

-export_type([stream/0]).

-define(OPEN, "\\{|%7[Bb]|&#123;|&#[xX]7[Bb];|&lbrace;|\\\\\\{").
-define(CLOSE, "\\}|%7[Dd]|&#125;|&#[xX]7[Dd];|&rbrace;|\\\\\\}").
-define(PH_RE,
        "(?:((?:" ?OPEN "){1,3})\\s*|(?<![A-Za-z0-9_]))([A-Za-z][A-Za-z0-9_]*?)_([A-Za-z2-7]{8})"
        "(?![A-Za-z0-9])(?:\\s*((?:" ?CLOSE "){1,3}))?").
-define(MAX_HOLD, 160).

-define(OPEN_TOKENS, [<<"{">>, <<"%7B">>, <<"%7b">>, <<"&#123;">>, <<"&#x7B;">>, <<"&#x7b;">>,
                      <<"&#X7B;">>, <<"&#X7b;">>, <<"&lbrace;">>, <<"\\{">>]).
-define(CLOSE_TOKENS, [<<"}">>, <<"%7D">>, <<"%7d">>, <<"&#125;">>, <<"&#x7D;">>, <<"&#x7d;">>,
                       <<"&#X7D;">>, <<"&#X7d;">>, <<"&rbrace;">>, <<"\\}">>]).

-opaque stream() :: #{store := beamai_privacy_store:store(), opts := map(), buf := binary()}.

%%====================================================================
%% 一次性
%%====================================================================

%% @doc 正文里认得出的占位符换回原值；认不出的原样留
-spec restore(beamai_privacy_store:store(), term()) -> term().
restore(Store, Text) -> restore(Store, Text, #{}).

%% @doc 同 restore/2；Opts `#{json => true}' ⇒ 值按 JSON 字符串内转义
-spec restore(beamai_privacy_store:store(), term(), map()) -> term().
restore(Store, Text, Opts) when is_binary(Text) ->
    case re:run(Text, <<"[A-Za-z2-7]{8}">>) of
        nomatch -> Text;
        _ -> replace(Store, Text, maps:get(json, Opts, false))
    end;
restore(_Store, Other, _Opts) ->
    Other.

replace(Store, Text, Json) ->
    MP = beamai_privacy_text:rx(restore_ph, ?PH_RE),
    case re:run(Text, MP, [global, {capture, all, index}]) of
        nomatch -> Text;
        {match, Ms} ->
            {Parts, Pos} =
                lists:foldl(fun([{S, L}, Open, {KS, KL}, {SS, SL} | _], {Acc, P}) ->
                                Kind = string:uppercase(binary:part(Text, KS, KL)),
                                Suf = string:lowercase(binary:part(Text, SS, SL)),
                                Canon = <<"{{", Kind/binary, "_", Suf/binary, "}}">>,
                                Out = case beamai_privacy_store:lookup(Store, Canon) of
                                          undefined -> binary:part(Text, S, L);
                                          V -> escaped(V, open_token(Text, Open), Json)
                                      end,
                                {[Out, binary:part(Text, P, S - P) | Acc], S + L}
                            end, {[], 0}, Ms),
            iolist_to_binary(lists:reverse([binary:part(Text, Pos, byte_size(Text) - Pos) | Parts]))
    end.

open_token(_Text, {-1, 0}) -> none;
open_token(Text, {S, L}) when L > 0 -> binary:at(Text, S);
open_token(_Text, _) -> none.

escaped(V, $%, _Json) -> url_escape(V);
escaped(V, $&, _Json) -> html_escape(V);
escaped(V, _, true) -> json_escape(V);
escaped(V, _, false) -> V.

json_escape(V) ->
    << <<(json_char(C))/binary>> || <<C/utf8>> <= V >>.

json_char($") -> <<"\\\"">>;
json_char($\\) -> <<"\\\\">>;
json_char($\n) -> <<"\\n">>;
json_char($\r) -> <<"\\r">>;
json_char($\t) -> <<"\\t">>;
json_char(C) when C < 16#20 -> iolist_to_binary(io_lib:format("\\u~4.16.0b", [C]));
json_char(C) -> <<C/utf8>>.

html_escape(V) ->
    << <<(html_char(C))/binary>> || <<C>> <= V >>.

html_char($&) -> <<"&amp;">>;
html_char($<) -> <<"&lt;">>;
html_char($>) -> <<"&gt;">>;
html_char($") -> <<"&quot;">>;
html_char($') -> <<"&#39;">>;
html_char(C) -> <<C>>.

%% 同 Java URLEncoder（空格写 %20）：A–Z a–z 0–9 - . _ * 原样，其余逐字节 %XX
url_escape(V) ->
    << <<(url_byte(B))/binary>> || <<B>> <= V >>.

url_byte(B) when (B >= $a andalso B =< $z); (B >= $A andalso B =< $Z); (B >= $0 andalso B =< $9);
                 B =:= $-; B =:= $.; B =:= $_; B =:= $* -> <<B>>;
url_byte(B) -> iolist_to_binary(io_lib:format("%~2.16.0B", [B])).

%%====================================================================
%% 流式
%%====================================================================

%% @doc 流式还原器（作用域 = 一次流）
-spec stream(beamai_privacy_store:store()) -> stream().
stream(Store) -> stream(Store, #{}).

-spec stream(beamai_privacy_store:store(), map()) -> stream().
stream(Store, Opts) -> #{store => Store, opts => Opts, buf => <<>>}.

%% @doc 喂一段 ⇒ {现在能放出去的（已还原）, 新状态}
-spec push(stream(), binary()) -> {binary(), stream()}.
push(#{store := Store, opts := Opts, buf := Buf} = St, Chunk) ->
    Text = <<Buf/binary, Chunk/binary>>,
    H = hold_from(Text),
    {restore(Store, binary:part(Text, 0, H), Opts),
     St#{buf => binary:part(Text, H, byte_size(Text) - H)}}.

%% @doc 流结束 ⇒ 放出扣住的（已还原）
-spec finish(stream()) -> binary().
finish(#{store := Store, opts := Opts, buf := Buf}) ->
    restore(Store, Buf, Opts).

%% 扣留起点（没有 ⇒ 串长）。候选都是 ASCII 字节，切点因此总在字符边界上
hold_from(Text) ->
    N = byte_size(Text),
    hold_from(Text, max(0, N - ?MAX_HOLD), N).

hold_from(_Text, I, N) when I >= N -> N;
hold_from(Text, I, N) ->
    case candidate(Text, I) andalso partial(binary:part(Text, I, N - I)) of
        true -> I;
        false -> hold_from(Text, I + 1, N)
    end.

candidate(Text, I) ->
    case binary:at(Text, I) of
        C when C =:= ${; C =:= $%; C =:= $&; C =:= $\\ -> true;
        C when C >= $A, C =< $Z -> I =:= 0 orelse not ascii_word(binary:at(Text, I - 1));
        _ -> false
    end.

ascii_word(B) ->
    (B >= $a andalso B =< $z) orelse (B >= $A andalso B =< $Z)
        orelse (B >= $0 andalso B =< $9) orelse B =:= $_.

%% @private 从这里起的尾巴**可能**还没收完一个占位符：再来几个字符匹配结果
%% 可能会变（还没匹配上但还能长；或已匹配上但还能多吃空白 / 收尾括号）
partial(T) ->
    case opens(T, 0) of
        partial -> true;
        {Rest, 0} -> word(Rest);
        {Rest, _N} ->
            case skip_ws(Rest) of
                <<>> -> true;
                Rest1 -> word(Rest1)
            end
    end.

opens(T, 3) -> {T, 3};
opens(T, N) ->
    case token(T, ?OPEN_TOKENS) of
        {full, Rest} -> opens(Rest, N + 1);
        prefix -> partial;
        none -> {T, N}
    end.

closes(<<>>, N) when N < 3 -> true;
closes(_T, 3) -> false;
closes(T, N) ->
    case token(T, ?CLOSE_TOKENS) of
        {full, Rest} -> closes(Rest, N + 1);
        prefix -> true;
        none -> false
    end.

%% T 以哪个记号开头：{full, 余下} | prefix（T 本身是某个记号的真前缀）| none
token(<<>>, _Tokens) -> none;
token(T, Tokens) ->
    case [Rest || Tok <- Tokens, Rest <- [strip_prefix(T, Tok)], Rest =/= nomatch] of
        [Rest | _] -> {full, Rest};
        [] ->
            case lists:any(fun(Tok) -> byte_size(T) < byte_size(Tok)
                                           andalso binary:part(Tok, 0, byte_size(T)) =:= T end, Tokens) of
                true -> prefix;
                false -> none
            end
    end.

strip_prefix(T, Tok) ->
    case T of
        <<Tok:(byte_size(Tok))/binary, Rest/binary>> -> Rest;
        _ -> nomatch
    end.

skip_ws(<<C, Rest/binary>>) when C =:= $\s; C =:= $\t; C =:= $\n; C =:= $\r; C =:= $\f; C =:= $\v ->
    skip_ws(Rest);
skip_ws(T) -> T.

%% 类型名_后缀 那一段（及其后的收尾括号）
word(T) ->
    {W, Rest} = take_word(T, 0),
    case {W, Rest} of
        {<<>>, _} -> false;
        {<<C, _/binary>>, _} when not ((C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z)) -> false;
        {_, <<>>} -> true;                                   % 还在词里 ⇒ 还能长
        {_, <<Next, _/binary>>} ->
            MP = beamai_privacy_text:rx(restore_word,
                                        "^[A-Za-z][A-Za-z0-9_]*?_[A-Za-z2-7]{8}(?![A-Za-z0-9])"),
            case re:run(<<W/binary, Next>>, MP, [{capture, first, index}]) of
                {match, [{0, L}]} when L =:= byte_size(W) ->
                    case skip_ws(Rest) of
                        <<>> -> true;
                        Rest1 -> closes(Rest1, 0)
                    end;
                _ ->
                    false
            end
    end.

take_word(T, I) when I < byte_size(T) ->
    case ascii_word(binary:at(T, I)) of
        true -> take_word(T, I + 1);
        false -> {binary:part(T, 0, I), binary:part(T, I, byte_size(T) - I)}
    end;
take_word(T, _I) ->
    {T, <<>>}.
