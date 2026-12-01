%%%-------------------------------------------------------------------
%%% @doc 用户自己的词 / 规则 / 从不脱敏（照 magpie）。宿主在这里接自己的「词典」：
%%% 人物名、客户名、项目代号……
%%%
%%% ═══ 配置 ═══
%%% ```
%%% #{words => [#{text => <<"张三">>, kind => <<"PERSON">>,
%%%              ignore_case => false, whole_word => false}],
%%%   rules => [#{prefix => <<"ACME-">>, kind => <<"CUSTOM">>},
%%%             #{regex => <<"...">>, kind => <<"CUSTOM">>}],     %% ≤ 32 条
%%%   never => [<<"hi@corp.cn">>, <<"build-*-public">>]}
%%% '''
%%% - 整词：左右不能贴着字母 / 数字 / 下划线；⭐ 汉字 / 假名算词界（中文里没有
%%%   空格，汉字词照样能整词认）。
%%% - 从不脱敏：整串比（不分大小写）或带 `*' 通配（至少 4 个字面字符）；
%%%   ⛔ 放行厂商 key（beamai_privacy_rules:vendor_key/1）。
%%% - 优先级：用户词 / 用户规则胜过从不脱敏；从不脱敏胜过别的一切（在
%%%   beamai_privacy_mask 里落实）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_privacy_words).

-export([max_rules/0, compile/1, find/2, never/2]).

-export_type([compiled/0]).

-define(MAX_RULES, 32).

-opaque compiled() :: #{words := [{re:mp(), binary(), boolean()}],
                        rules := [{re:mp(), binary()}],
                        never_exact := #{binary() => true},
                        never_wild := [re:mp()]}.

%% @doc 自定义规则上限
-spec max_rules() -> pos_integer().
max_rules() -> ?MAX_RULES.

%% @doc 配置 ⇒ 编好的用户部分
-spec compile(map()) -> {ok, compiled()} | {error, term()}.
compile(Cfg) ->
    Rules = maps:get(rules, Cfg, []),
    case length(Rules) > ?MAX_RULES of
        true -> {error, {too_many_rules, ?MAX_RULES, length(Rules)}};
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
    RuleHits = [#{start => S, 'end' => S + L, kind => Kind, finder => user}
                || {MP, Kind} <- Rules,
                   [{S, L}] <- beamai_privacy_text:find_all(Text, MP, [0]),
                   L > 0],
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
    {MP, maps:get(kind, R, <<"CUSTOM">>)};
compile_rule(I, #{regex := Regex} = R) when byte_size(Regex) > 0 ->
    case re:compile(Regex, [unicode]) of
        {ok, MP} -> {MP, maps:get(kind, R, <<"CUSTOM">>)};
        {error, Why} -> throw({bad_rule, I, Why})
    end;
compile_rule(I, _R) ->
    throw({bad_rule, I, prefix_or_regex_required}).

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
