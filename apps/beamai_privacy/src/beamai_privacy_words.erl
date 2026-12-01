%%%-------------------------------------------------------------------
%%% @doc 用户自己的词 / 规则 / 从不脱敏（照 magpie）。宿主在这里接自己的「词典」：
%%% 人物名、客户名、项目代号……
%%%
%%% ═══ 配置 ═══
%%% ```
%%% #{words => [#{text => <<"张三">>, kind => <<"PERSON">>,
%%%              ignore_case => false, whole_word => false}],
%%%   rules => [#{prefix => <<"ACME-">>, kind => <<"CUSTOM">>},
%%%             #{regex => <<"...">>, group => 1, kind => <<"CUSTOM">>},
%%%             #{cues => [<<"工号">>, <<"Employee ID">>], value => alnum,
%%%               min => 4, max => 12, kind => <<"EMPLOYEE_ID">>}],   %% 缺省 ≤ 32 条，见 compile/2
%%%   never => [<<"hi@corp.cn">>, <<"build-*-public">>]}
%%% '''
%%% - 提示词规则（2.5.0）：提示词（不分大小写；拉丁字母开头的提示词要求左边是词界）+
%%%   分隔（空白、可选的「是 / 为」、可选的 `:` `：` `=` `#`）+ 值，**只遮值**。值的形状：
%%%   `digits'（数字，中间可有空格与 `-'）· `alnum'（字母数字与 `_ . / -'，至少一个数字）·
%%%   `word'（连续的非空白、非标点）· `until_punct'（到下一个标点或换行）· `{regex, P}'；
%%%   值的字符数要在 `min..max'（缺省 2..64）内。正则规则可用 `group' 指定只遮第几组。
%%% - 整词：左右不能贴着字母 / 数字 / 下划线；⭐ 汉字 / 假名算词界（中文里没有
%%%   空格，汉字词照样能整词认）。
%%% - 从不脱敏：整串比（不分大小写）或带 `*' 通配（至少 4 个字面字符）；
%%%   ⛔ 放行厂商 key（beamai_privacy_rules:vendor_key/1）。
%%% - 优先级：用户词 / 用户规则胜过从不脱敏；从不脱敏胜过别的一切（在
%%%   beamai_privacy_mask 里落实）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_privacy_words).

-export([max_rules/0, compile/1, compile/2, find/2, never/2]).

-export_type([compiled/0]).

-define(MAX_RULES, 32).
-define(MAX_RULES_LIMIT, 2048).

-opaque compiled() :: #{words := [{re:mp(), binary(), boolean()}],
                        rules := [{re:mp(), binary(), non_neg_integer(),
                                   none | {cue, atom(), pos_integer(), pos_integer()}}],
                        never_exact := #{binary() => true},
                        never_wild := [re:mp()]}.

%% @doc 自定义规则上限
-spec max_rules() -> pos_integer().
max_rules() -> ?MAX_RULES.

%% @doc 配置 ⇒ 编好的用户部分（规则至多 32 条）
-spec compile(map()) -> {ok, compiled()} | {error, term()}.
compile(Cfg) ->
    compile(Cfg, #{}).

%% @doc 同 compile/1；Opts `#{max_rules => N}'（N ≤ 2048）放宽规则条数上限
-spec compile(map(), map()) -> {ok, compiled()} | {error, term()}.
compile(Cfg, Opts) ->
    Max = min(?MAX_RULES_LIMIT, maps:get(max_rules, Opts, ?MAX_RULES)),
    Rules = maps:get(rules, Cfg, []),
    case length(Rules) > Max of
        true -> {error, {too_many_rules, Max, length(Rules)}};
        false ->
            try
                Words = [compile_word(W) || W <- maps:get(words, Cfg, []),
                                            byte_size(maps:get(text, W, <<>>)) > 0],
                Compiled = [compile_rule(I, R) || {I, R} <- lists:enumerate(0, Rules)],
                Never = maps:get(never, Cfg, []),
                {ok, #{words => Words,
                       rules => Compiled,
                       never_exact => maps:from_keys([string:casefold(N) || N <- Never,
                                                      binary:match(N, <<"*">>) =:= nomatch], true),
                       never_wild => [MP || N <- Never, binary:match(N, <<"*">>) =/= nomatch,
                                            MP <- [wildcard_re(N)], MP =/= undefined]}}
            catch
                throw:{bad_rule, _, _} = E -> {error, E}
            end
    end.

%% @doc 用户词与用户规则的命中
-spec find(compiled() | undefined, binary()) -> [beamai_privacy_mask:span()].
find(undefined, _Text) -> [];
find(_C, <<>>) -> [];
find(#{words := Words, rules := Rules}, Text) ->
    WordHits = [#{start => S, 'end' => S + L, kind => Kind, finder => user}
                || {MP, Kind, Whole} <- Words,
                   [{S, L}] <- beamai_privacy_text:find_all(Text, MP, [0]),
                   L > 0,
                   (not Whole) orelse whole_word(Text, S, S + L)],
    RuleHits = [#{start => S, 'end' => E, kind => Kind, finder => user}
                || {MP, Kind, Group, Post} <- Rules,
                   [{S0, L}] <- beamai_privacy_text:find_all(Text, MP, [Group]),
                   S0 >= 0, L > 0,
                   {S, E} <- post(Text, S0, S0 + L, Post)],
    WordHits ++ RuleHits.

%% @doc 这个值在从不脱敏名单里吗（厂商 key 永远不算）
-spec never(compiled() | undefined, binary()) -> boolean().
never(undefined, _Value) -> false;
never(#{never_exact := Exact, never_wild := Wild}, Value) ->
    not beamai_privacy_rules:vendor_key(Value)
        andalso (maps:is_key(string:casefold(Value), Exact)
                 orelse lists:any(fun(MP) -> re:run(Value, MP) =/= nomatch end, Wild)).

%%====================================================================
%% 内部
%%====================================================================

compile_word(#{text := Text} = W) ->
    Opts = [unicode | case maps:get(ignore_case, W, false) of
                          true -> [caseless, ucp];
                          false -> []
                      end],
    {ok, MP} = re:compile(quote(Text), Opts),
    {MP, maps:get(kind, W, <<"CUSTOM">>), maps:get(whole_word, W, false)}.

compile_rule(_I, #{prefix := Prefix} = R) when byte_size(Prefix) > 0 ->
    {ok, MP} = re:compile(<<(quote(Prefix))/binary, "[A-Za-z0-9_\\-]+">>, [unicode]),
    {MP, maps:get(kind, R, <<"CUSTOM">>), 0, none};
compile_rule(I, #{regex := Regex} = R) when byte_size(Regex) > 0 ->
    case re:compile(Regex, [unicode]) of
        {ok, MP} ->
            Group = maps:get(group, R, 0),
            N = capture_count(Regex),
            (is_integer(Group) andalso Group >= 0 andalso Group =< N) orelse throw({bad_rule, I, {bad_group, Group}}),
            {MP, maps:get(kind, R, <<"CUSTOM">>), Group, none};
        {error, Why} -> throw({bad_rule, I, Why})
    end;
compile_rule(I, #{cues := Cues} = R) when is_list(Cues) ->
    Cs = [string:trim(C) || C <- Cues, is_binary(C), string:trim(C) =/= <<>>],
    Cs =/= [] orelse throw({bad_rule, I, cues_required}),
    Min = maps:get(min, R, 2),
    Max = maps:get(max, R, 64),
    (is_integer(Min) andalso is_integer(Max) andalso 1 =< Min andalso Min =< Max)
        orelse throw({bad_rule, I, {bad_length, Min, Max}}),
    Shape = maps:get(value, R, word),
    Value = case Shape of
                digits -> <<"(\\d(?:[\\d -]*\\d)?)">>;
                alnum -> <<"([A-Za-z0-9](?:[A-Za-z0-9_./\\-]*[A-Za-z0-9])?)">>;
                word -> <<"([^\\s\\p{P}]+)">>;
                until_punct -> <<"([^，。；,;！？!?\\r\\n]+)"/utf8>>;
                {regex, P} when is_binary(P), P =/= <<>> -> <<"(", P/binary, ")">>;
                _ -> throw({bad_rule, I, {bad_value, Shape}})
            end,
    Alt = lists:join(<<"|">>, [cue_re(C) || C <- lists:usort(Cs)]),
    Sep = <<"[ \\t]*(?:(?:是|为)[ \\t]*)?(?:[:：=#][ \\t]*)?"/utf8>>,
    case re:compile(iolist_to_binary(["(?:", Alt, ")", Sep, Value]), [unicode, caseless]) of
        {ok, MP} ->
            Tag = case Shape of {regex, _} -> regex; A -> A end,
            {MP, maps:get(kind, R, <<"CUSTOM">>), 1, {cue, Tag, Min, Max}};
        {error, Why} -> throw({bad_rule, I, Why})
    end;
compile_rule(I, _R) ->
    throw({bad_rule, I, prefix_regex_or_cues_required}).

%% 正则里的捕获组个数（re 没有直接给，按语法扫：跳过转义、字符类，`(?…' 里只有
%% 命名组 `(?<名>' `(?P<名>' `(?'名'' 算捕获组）
capture_count(Re) -> capture_count(Re, out, 0).

capture_count(<<>>, _St, N) -> N;
capture_count(<<"\\", _, Rest/binary>>, St, N) -> capture_count(Rest, St, N);
capture_count(<<"]", Rest/binary>>, class, N) -> capture_count(Rest, out, N);
capture_count(<<_, Rest/binary>>, class, N) -> capture_count(Rest, class, N);
capture_count(<<"[^]", Rest/binary>>, out, N) -> capture_count(Rest, class, N);
capture_count(<<"[]", Rest/binary>>, out, N) -> capture_count(Rest, class, N);
capture_count(<<"[", Rest/binary>>, out, N) -> capture_count(Rest, class, N);
capture_count(<<"(?<=", Rest/binary>>, out, N) -> capture_count(Rest, out, N);
capture_count(<<"(?<!", Rest/binary>>, out, N) -> capture_count(Rest, out, N);
capture_count(<<"(?<", Rest/binary>>, out, N) -> capture_count(Rest, out, N + 1);
capture_count(<<"(?P<", Rest/binary>>, out, N) -> capture_count(Rest, out, N + 1);
capture_count(<<"(?'", Rest/binary>>, out, N) -> capture_count(Rest, out, N + 1);
capture_count(<<"(?", Rest/binary>>, out, N) -> capture_count(Rest, out, N);
capture_count(<<"(*", Rest/binary>>, out, N) -> capture_count(Rest, out, N);
capture_count(<<"(", Rest/binary>>, out, N) -> capture_count(Rest, out, N + 1);
capture_count(<<_, Rest/binary>>, out, N) -> capture_count(Rest, out, N).

%% 拉丁字母开头的提示词要求左边是词界（「SN」不该认「DSN」里的）；汉字提示词不要求
cue_re(<<C, _/binary>> = Cue) when (C >= $A andalso C =< $Z); (C >= $a andalso C =< $z) ->
    <<"(?<![A-Za-z0-9_])", (quote(Cue))/binary>>;
cue_re(Cue) ->
    quote(Cue).

%% 命中后处理：提示词规则去掉值首尾的空白、按字符数与形状筛（alnum 要至少一个数字）
post(_Text, S, E, none) -> [{S, E}];
post(Text, S0, E0, {cue, Shape, Min, Max}) ->
    V0 = binary:part(Text, S0, E0 - S0),
    Lead = byte_size(V0) - byte_size(string:trim(V0, leading)),
    V = string:trim(V0),
    N = string:length(V),
    case N >= Min andalso N =< Max andalso (Shape =/= alnum orelse re:run(V, <<"[0-9]">>) =/= nomatch) of
        true -> [{S0 + Lead, S0 + Lead + byte_size(V)}];
        false -> []
    end.

%% 带 `*' 的从不脱敏项 ⇒ 整串匹配的正则（字面字符少于 4 个 ⇒ 不收，太宽）
wildcard_re(Pat) ->
    Parts = binary:split(Pat, <<"*">>, [global]),
    case byte_size(iolist_to_binary(Parts)) >= 4 of
        false -> undefined;
        true ->
            Body = lists:join(<<".*">>, [quote(P) || P <- Parts]),
            {ok, MP} = re:compile(iolist_to_binary(["^", Body, "$"]), [unicode, caseless, ucp, dotall]),
            MP
    end.

%% 正则字面量（\Q…\E，里面的 \E 拆开）
quote(Text) ->
    Escaped = binary:replace(Text, <<"\\E">>, <<"\\E\\\\E\\Q">>, [global]),
    <<"\\Q", Escaped/binary, "\\E">>.

whole_word(Text, S, E) ->
    not beamai_privacy_text:is_word_char(beamai_privacy_text:prev_char(Text, S))
        andalso not beamai_privacy_text:is_word_char(beamai_privacy_text:next_char(Text, E)).
