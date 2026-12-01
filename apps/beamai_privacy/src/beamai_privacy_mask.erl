%%%-------------------------------------------------------------------
%%% @doc 脱敏引擎（照 magpie `redact.apply'）：
%%% 识别 → 合并去重叠 → 按动作替换 → 记映射。
%%%
%%% ═══ 脱敏器 ═══ `new(Opts)'，Opts：
%%% - `key'：32 字节 HMAC 密钥（必填；来处见 beamai_privacy_key）
%%% - `store'：映射表（缺省新建，见 beamai_privacy_store）
%%% - `enabled'：`#{secret => bool, pii => bool, <<"KIND">> => bool}'（缺省规则自己的开关）
%%% - `zhname'：中文人名启发式（缺省 true）
%%% - `actions'：`#{<<"KIND">> => mask | warn | block, default => mask}'
%%% - `user'：用户词 / 规则 / 从不脱敏（见 beamai_privacy_words）
%%% - `max_rules'：用户规则条数上限（缺省 32，至多 2048；见 beamai_privacy_words:compile/2）
%%% - `detectors'：模型识别器列表，每个是 `fun([binary()]) -> [[span()]]'（与入参
%%%   同序；span 的 start/end 是**字节偏移**；finder 记为 model）。llama.cpp 的
%%%   现成实现见 beamai_privacy_llama:detector/1。
%%%
%%% ═══ 合并 ═══ 起点最早 → 最长 → 来源优先级（user > builtin > zhname > model >
%%% known）；已有占位符里面不再遮；从不脱敏名单里的值丢掉（user 命中除外）。
%%%
%%% ═══ 动作 ═══ mask 换成占位符 · warn 原样留、只记 · block 换成占位符并标
%%% blocked（调用方据此拦下，beamai_privacy_filter 抛 `{privacy_blocked, Kinds}'）。
%%%
%%% ═══ 失败 ═══ 识别器出错 / 回的形状不对 ⇒ `{error, {detector_failed, _}}' /
%%% `{error, {detector_shape, _, _}}'（⛔ 吞掉：开着却跑不了就拦下，绝不原样发出）。
%%%
%%% 结果 = `#{text, found => [#{placeholder, kind, finder, action, head, length}],
%%% blocked}'——found 里**没有原值**，只有形状（开头 1–4 个字符 + 字符数）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_privacy_mask).

-export([new/1, mask_texts/2, head_of/2]).

-export_type([masker/0, span/0, result/0, found/0]).

-type span() :: #{start := non_neg_integer(), 'end' := non_neg_integer(), kind := binary(),
                  finder => user | builtin | zhname | model | known, score => number()}.
-type found() :: #{placeholder := binary(), kind := binary(), finder := atom(),
                   action := mask | warn | block, head := binary(), length := non_neg_integer()}.
-type result() :: #{text := term(), found := [found()], blocked := boolean()}.
-type masker() :: #{key := binary(), store := beamai_privacy_store:store(),
                    enabled := map(), zhname := boolean(), actions := map(),
                    user := beamai_privacy_words:compiled() | undefined,
                    detectors := [fun(([binary()]) -> [[span()]])]}.

-define(MIN_MODEL_CHARS, 3).

%%====================================================================
%% API
%%====================================================================

%% @doc Opts（见模块头）⇒ 脱敏器
-spec new(map()) -> {ok, masker()} | {error, term()}.
new(Opts) ->
    case beamai_privacy_placeholder:check_key(maps:get(key, Opts, undefined)) of
        {error, _} = E -> E;
        {ok, Key} ->
            case compile_user(maps:get(user, Opts, undefined), maps:get(max_rules, Opts, 32)) of
                {error, _} = E -> E;
                {ok, User} ->
                    {ok, #{key => Key,
                           store => case maps:find(store, Opts) of
                                        {ok, S} -> S;
                                        error -> beamai_privacy_store:new()
                                    end,
                           enabled => maps:get(enabled, Opts, #{}),
                           zhname => maps:get(zhname, Opts, true),
                           actions => maps:get(actions, Opts, #{default => mask}),
                           user => User,
                           detectors => maps:get(detectors, Opts, [])}}
            end
    end.

%% @doc 一批正文 ⇒ 结果表（同序；非二进制原样回 `#{text => 它}'）。识别器对这一批只调一次
-spec mask_texts(masker(), [term()]) -> {ok, [result()]} | {error, term()}.
mask_texts(M, Texts) ->
    case model_spans(M, Texts) of
        {error, _} = E -> E;
        {ok, ByText} ->
            {ok, [case is_binary(T) of
                      true -> apply_spans(M, T, detect(M, T, maps:get(T, ByText, [])));
                      false -> #{text => T, found => [], blocked => false}
                  end || T <- Texts]}
    end.

%% @doc 记录里留的开头：厂商 key 留前缀（至多 4 字符），别的只留第 1 个字符
-spec head_of(binary(), binary()) -> binary().
head_of(<<"API_KEY">> = _Kind, Value) ->
    case beamai_privacy_rules:vendor_key(Value) of
        true -> string:slice(Value, 0, 4);
        false -> string:slice(Value, 0, 1)
    end;
head_of(_Kind, Value) ->
    string:slice(Value, 0, 1).

%%====================================================================
%% 内部 - 识别
%%====================================================================

compile_user(undefined, _Max) -> {ok, undefined};
compile_user(Cfg, Max) -> beamai_privacy_words:compile(Cfg, #{max_rules => Max}).

detect(M, Text, ModelSpans) ->
    Taken = beamai_privacy_placeholder:ranges(Text),
    #{user := User, enabled := Enabled, store := Store} = M,
    Spans = beamai_privacy_words:find(User, Text)
        ++ beamai_privacy_rules:find_all(Text, Enabled)
        ++ case maps:get(zhname, M) of
               true -> beamai_privacy_zhname:find(Text);
               false -> []
           end
        ++ [Sp#{finder => model} || Sp <- ModelSpans]
        ++ beamai_privacy_store:known_hits(Store, Text),
    resolve_overlaps([Sp || Sp <- Spans, keep_span(User, Text, Sp), not in_ranges(Taken, Sp)]).

keep_span(User, Text, #{start := S, 'end' := E} = Sp)
  when is_integer(S), is_integer(E), S >= 0, S < E ->
    E =< byte_size(Text)
        andalso valid_boundaries(Text, S, E)
        andalso begin
                    V = binary:part(Text, S, E - S),
                    string:trim(V) =/= <<>>
                        andalso (maps:get(finder, Sp, undefined) =:= user
                                 orelse not beamai_privacy_words:never(User, V))
                end;
keep_span(_User, _Text, _Sp) ->
    false.

%% 识别器回的偏移必须落在字符边界上（切在 UTF-8 多字节字符中间的丢掉）
valid_boundaries(Text, S, E) ->
    not continuation(Text, S) andalso not continuation(Text, E).

continuation(Text, I) when I >= byte_size(Text) -> false;
continuation(Text, I) -> binary:at(Text, I) band 2#11000000 =:= 2#10000000.

in_ranges(Ranges, #{start := S, 'end' := E}) ->
    lists:any(fun({A, B}) -> S < B andalso E > A end, Ranges).

%% 起点最早 → 最长 → 来源优先级，贪心取不重叠的
resolve_overlaps(Spans) ->
    Sorted = lists:sort(fun(A, B) -> sort_key(A) =< sort_key(B) end, Spans),
    {Acc, _} = lists:foldl(fun(#{start := S, 'end' := E} = Sp, {Acc0, End}) when S >= End ->
                                   {[Sp | Acc0], E};
                              (_Sp, AccEnd) ->
                                   AccEnd
                           end, {[], 0}, Sorted),
    lists:reverse(Acc).

sort_key(#{start := S, 'end' := E} = Sp) ->
    {S, -E, priority(maps:get(finder, Sp, undefined))}.

priority(user) -> 0;
priority(builtin) -> 1;
priority(zhname) -> 2;
priority(model) -> 3;
priority(known) -> 4;
priority(_) -> 9.

%%====================================================================
%% 内部 - 模型识别器
%%====================================================================

%% 全部识别器跑一遍 ⇒ #{正文 => [span]}（同一批内去重，短正文不送）
model_spans(#{detectors := []}, _Texts) ->
    {ok, #{}};
model_spans(#{detectors := Detectors}, Texts) ->
    Uniq = lists:usort([T || T <- Texts, is_binary(T),
                             beamai_privacy_text:char_count(T) >= ?MIN_MODEL_CHARS]),
    case Uniq of
        [] -> {ok, #{}};
        _ -> run_detectors(Detectors, Uniq, #{})
    end.

run_detectors([], _Uniq, Acc) ->
    {ok, Acc};
run_detectors([D | Rest], Uniq, Acc) ->
    case run_detector(D, Uniq) of
        {ok, PerText} ->
            Acc1 = lists:foldl(fun({T, Spans}, A) ->
                                   maps:update_with(T, fun(Old) -> Old ++ Spans end, Spans, A)
                               end, Acc, lists:zip(Uniq, PerText)),
            run_detectors(Rest, Uniq, Acc1);
        {error, _} = E ->
            E
    end.

run_detector(D, Texts) ->
    try D(Texts) of
        R when is_list(R), length(R) =:= length(Texts) ->
            case lists:all(fun is_list/1, R) of
                true -> {ok, R};
                false -> {error, {detector_shape, length(Texts), not_lists}}
            end;
        R when is_list(R) ->
            {error, {detector_shape, length(Texts), length(R)}};
        {error, Reason} ->
            {error, {detector_failed, Reason}};
        Other ->
            {error, {detector_shape, length(Texts), Other}}
    catch
        Class:Reason ->
            {error, {detector_failed, {Class, Reason}}}
    end.

%%====================================================================
%% 内部 - 替换
%%====================================================================

action_of(#{actions := Actions}, Kind) ->
    maps:get(Kind, Actions, maps:get(default, Actions, mask)).

apply_spans(M, Text, Spans) ->
    #{key := Key, store := Store} = M,
    {Parts, Pos, Found} =
        lists:foldl(fun(#{start := S, 'end' := E, kind := Kind} = Sp, {Acc, P, F}) ->
                        V = binary:part(Text, S, E - S),
                        Act = action_of(M, Kind),
                        Ph = beamai_privacy_placeholder:placeholder(Key, Kind, V),
                        Out = case Act of
                                  warn -> V;
                                  _ -> beamai_privacy_store:remember(Store, Ph, Kind, V), Ph
                              end,
                        Rec = #{placeholder => Ph, kind => Kind,
                                finder => maps:get(finder, Sp, model), action => Act,
                                head => head_of(Kind, V),
                                length => beamai_privacy_text:char_count(V)},
                        {[Out, binary:part(Text, P, S - P) | Acc], E, [Rec | F]}
                    end, {[], 0, []}, Spans),
    Tail = binary:part(Text, Pos, byte_size(Text) - Pos),
    FoundL = lists:reverse(Found),
    #{text => iolist_to_binary(lists:reverse([Tail | Parts])),
      found => FoundL,
      blocked => lists:any(fun(#{action := A}) -> A =:= block end, FoundL)}.
