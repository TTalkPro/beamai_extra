%%%-------------------------------------------------------------------
%%% @doc 本包共用的正文小工具。
%%%
%%% 整个包的下标一律是 **UTF-8 字节偏移**（`re' 带 unicode 选项、
%%% `binary:matches' 回的都是它）；只有「前后看几个字」这类上下文判断按字符数，
%%% 在这里换算。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_privacy_text).

-export([rx/2, before/3, 'after'/3, prev_char/2, next_char/2, char_count/1,
         slice/3, is_word_char/1, is_cjk/1, find_all/3]).

%% @doc 编好的正则（按 Key 缓存在 persistent_term；模式是字符串或 UTF-8 二进制）
-spec rx(term(), iodata() | unicode:chardata()) -> re:mp().
rx(Key, Pattern) ->
    PtKey = {?MODULE, Key},
    case persistent_term:get(PtKey, undefined) of
        undefined ->
            Bin = unicode:characters_to_binary(Pattern),
            {ok, MP} = re:compile(Bin, [unicode]),
            persistent_term:put(PtKey, MP),
            MP;
        MP ->
            MP
    end.

%% @doc 字节区间 [S, E) 的子串
-spec slice(binary(), non_neg_integer(), non_neg_integer()) -> binary().
slice(Text, S, E) -> binary:part(Text, S, E - S).

%% @doc Pos 之前至多 N 个字符
-spec before(binary(), non_neg_integer(), pos_integer()) -> binary().
before(Text, Pos, N) ->
    From = max(0, Pos - 4 * N),
    Chunk = skip_continuation(binary:part(Text, From, Pos - From)),
    Chars = unicode:characters_to_list(Chunk),
    unicode:characters_to_binary(lists:nthtail(max(0, length(Chars) - N), Chars)).

%% @doc Pos 起至多 N 个字符
-spec 'after'(binary(), non_neg_integer(), pos_integer()) -> binary().
'after'(Text, Pos, N) ->
    Len = min(byte_size(Text) - Pos, 4 * N),
    Chunk = trim_partial_tail(binary:part(Text, Pos, Len)),
    Chars = unicode:characters_to_list(Chunk),
    unicode:characters_to_binary(lists:sublist(Chars, N)).

%% @doc Pos 之前那个字符（码点）；在开头 ⇒ none
-spec prev_char(binary(), non_neg_integer()) -> char() | none.
prev_char(_Text, 0) -> none;
prev_char(Text, Pos) ->
    Start = char_start(Text, Pos - 1),
    <<_:Start/binary, C/utf8, _/binary>> = Text,
    C.

%% @doc Pos 处的字符（码点）；在末尾 ⇒ none
-spec next_char(binary(), non_neg_integer()) -> char() | none.
next_char(Text, Pos) when Pos >= byte_size(Text) -> none;
next_char(Text, Pos) ->
    <<_:Pos/binary, C/utf8, _/binary>> = Text,
    C.

%% @doc 字符数
-spec char_count(binary()) -> non_neg_integer().
char_count(Bin) -> string:length(Bin).

%% @doc 汉字 / 假名
-spec is_cjk(char()) -> boolean().
is_cjk(C) ->
    re:run(<<C/utf8>>, rx(cjk, <<"^[\\p{Han}\\p{Hiragana}\\p{Katakana}]$">>)) =/= nomatch.

%% @doc 「词内字符」：字母 / 数字 / 下划线，但汉字与假名不算（中文里没有空格，
%% 汉字词照样要能整词认）
-spec is_word_char(char() | none) -> boolean().
is_word_char(none) -> false;
is_word_char(C) when C < 128 ->
    (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z)
        orelse (C >= $0 andalso C =< $9) orelse C =:= $_;
is_word_char(C) ->
    re:run(<<C/utf8>>, rx(word_char, <<"^[\\p{L}\\p{N}]$">>)) =/= nomatch
        andalso not is_cjk(C).

%% @doc 全部匹配 ⇒ [[{Start, Len}] 各组]（global + index）
-spec find_all(binary(), re:mp(), [non_neg_integer()]) -> [[{integer(), integer()}]].
find_all(Text, MP, Groups) ->
    case re:run(Text, MP, [global, {capture, Groups, index}]) of
        {match, Ms} -> Ms;
        nomatch -> []
    end.

%%====================================================================
%% 内部
%%====================================================================

%% 去掉开头的 UTF-8 续字节（10xxxxxx）
skip_continuation(<<2#10:2, _:6, Rest/binary>>) -> skip_continuation(Rest);
skip_continuation(Bin) -> Bin.

%% 去掉末尾不完整的 UTF-8 字符
trim_partial_tail(Bin) ->
    case unicode:characters_to_binary(Bin) of
        {incomplete, Good, _} -> Good;
        {error, Good, _} -> Good;
        Good when is_binary(Good) -> Good
    end.

%% 包含字节 I 的那个字符的起点
char_start(Text, I) ->
    case binary:at(Text, I) of
        B when B band 2#11000000 =:= 2#10000000, I > 0 -> char_start(Text, I - 1);
        _ -> I
    end.
