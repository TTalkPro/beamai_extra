%%%-------------------------------------------------------------------
%%% @doc 隐私脱敏的门面（参考 yetone/magpie，MIT。
%%% 设计见 designs/privacy_sandbox.md）。
%%%
%%% ```
%%% {ok, Key} = beamai_privacy_key:load_or_create(beamai_privacy_key:file("/var/lib/app/privacy.key")),
%%% {ok, M} = beamai_privacy:new(#{key => Key,
%%%                                user => #{words => [#{text => <<"张三"/utf8>>, kind => <<"PERSON">>}]}}),
%%% {ok, #{text := Masked}} = beamai_privacy:mask_text(M, <<"张三的手机 13812345678"/utf8>>),
%%% %% Masked = <<"{{PERSON_…}}的手机 {{PHONE_…}}">>
%%% beamai_privacy:restore(M, <<"给 {{PHONE_…}} 打电话"/utf8>>),   %% ⇒ 原值
%%% S0 = beamai_privacy:stream(M),
%%% {A, S1} = beamai_privacy:push(S0, <<"给 {{PHO">>), ...
%%% '''
%%%
%%% 要点：规则为主（密钥 / 邮箱 / 身份证 / 手机 / 银行卡 …），用户词接宿主自己的
%%% 词典，模型识别器经 `detectors' 注入（llama.cpp 见 beamai_privacy_llama）；
%%% 占位符确定性（HMAC）；映射只在内存；识别器坏了返回错误（调用方拦下，
%%% ⛔ 原样发出）。接 Agent 用 beamai_privacy_filter。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_privacy).

-export([new/1, close/1, mask_text/2, mask_texts/2,
         restore/2, restore/3, stream/1, stream/2, push/2, finish/1,
         summarize/1, preview/2]).

%% @doc Opts ⇒ 脱敏器（见 beamai_privacy_mask）
-spec new(map()) -> {ok, beamai_privacy_mask:masker()} | {error, term()}.
new(Opts) -> beamai_privacy_mask:new(Opts).

%% @doc 关掉脱敏器自己建的映射表（宿主传进来的 store 由宿主自己关）
-spec close(beamai_privacy_mask:masker()) -> ok.
close(#{store := Store}) -> beamai_privacy_store:close(Store).

%% @doc 一段正文 ⇒ 结果
-spec mask_text(beamai_privacy_mask:masker(), binary()) ->
    {ok, beamai_privacy_mask:result()} | {error, term()}.
mask_text(M, Text) ->
    case beamai_privacy_mask:mask_texts(M, [Text]) of
        {ok, [R]} -> {ok, R};
        {error, _} = E -> E
    end.

%% @doc 一批正文 ⇒ 结果表（识别器只调一次）
-spec mask_texts(beamai_privacy_mask:masker(), [term()]) ->
    {ok, [beamai_privacy_mask:result()]} | {error, term()}.
mask_texts(M, Texts) -> beamai_privacy_mask:mask_texts(M, Texts).

%% @doc 认得出的占位符换回原值
-spec restore(beamai_privacy_mask:masker(), term()) -> term().
restore(#{store := Store}, Text) -> beamai_privacy_restore:restore(Store, Text).

%% @doc 同 restore/2；Opts `#{json => true}' 表示在 JSON 字符串里
-spec restore(beamai_privacy_mask:masker(), term(), map()) -> term().
restore(#{store := Store}, Text, Opts) -> beamai_privacy_restore:restore(Store, Text, Opts).

%% @doc 流式还原器（一次流一个）
-spec stream(beamai_privacy_mask:masker()) -> beamai_privacy_restore:stream().
stream(#{store := Store}) -> beamai_privacy_restore:stream(Store).

-spec stream(beamai_privacy_mask:masker(), map()) -> beamai_privacy_restore:stream().
stream(#{store := Store}, Opts) -> beamai_privacy_restore:stream(Store, Opts).

%% @doc 喂一段 ⇒ {能放出去的, 新状态}
-spec push(beamai_privacy_restore:stream(), binary()) -> {binary(), beamai_privacy_restore:stream()}.
push(S, Chunk) -> beamai_privacy_restore:push(S, Chunk).

%% @doc 流结束 ⇒ 扣住的
-spec finish(beamai_privacy_restore:stream()) -> binary().
finish(S) -> beamai_privacy_restore:finish(S).

%% @doc 一批结果的 found ⇒ 只有形状的记录（同一占位符合并计数，按首次出现排序）
%%
%% 记录里⛔ 原值：占位符 / 类型 / 来源 / 开头 1–4 个字符 / 长度 / 次数 / 动作。
%% 存哪由宿主定（界面计数、日志、审计）。
-spec summarize([beamai_privacy_mask:found()]) -> [map()].
summarize(Found) ->
    {Order, Counts, First} =
        lists:foldl(fun(#{placeholder := P} = F, {O, C, Fi}) ->
                        case maps:is_key(P, C) of
                            true -> {O, C#{P => maps:get(P, C) + 1}, Fi};
                            false -> {[P | O], C#{P => 1}, Fi#{P => F}}
                        end
                    end, {[], #{}, #{}}, Found),
    [(maps:get(P, First))#{count => maps:get(P, Counts)} || P <- lists:reverse(Order)].

%% @doc 这段文字会变成什么（设置页「试一试」用）：一次性映射，⛔ 进脱敏器的
%% 映射表，也不跑模型识别器以外的任何副作用
-spec preview(beamai_privacy_mask:masker(), binary()) ->
    {ok, beamai_privacy_mask:result()} | {error, term()}.
preview(M, Text) ->
    Tmp = beamai_privacy_store:new(#{max => 10000}),
    try
        mask_text(M#{store => Tmp}, Text)
    after
        beamai_privacy_store:close(Tmp)
    end.
