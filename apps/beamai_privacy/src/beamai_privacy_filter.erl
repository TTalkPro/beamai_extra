%%%-------------------------------------------------------------------
%%% @doc beamai 的脱敏 filter。⛔ 改 beamai：
%%% 全在 beamai_filter 现有的两个扩展点上做。
%%%
%%% ```
%%% {ok, M} = beamai_privacy:new(#{key => Key, detectors => [...]}),
%%% Filters = [MemoryFilter, ..., beamai_privacy_filter:new(M)],   %% ⭐ 放在最后
%%% '''
%%%
%%% ═══ `around_chat'（包住**每一次**模型调用）═══
%%% 请求侧：遮每条消息的文本（二进制 content、`#{type := text}' 部件）、工具调用参数
%%% 里的每个字符串值、工具结果、助手回合 content_blocks 里的 text 块与 tool_use 输入；
%%% 一次调用里的全部字符串一起交给脱敏器（模型识别器只调一次）。
%%% 响应侧：还原 content、tool_calls 参数（arguments 与 raw_arguments）、content_blocks
%%% 的 text / tool_use 块、`metadata.reasoning_content' ⇒ 工具在本地执行时拿到原值；
%%% 下一次调用时这些又被遮成同样的占位符（HMAC 确定性，prompt cache 照样命中）。
%%%
%%% ═══ 不碰的（按位置，⛔ 按键名；magpie 的教训）═══ 消息 / 调用 id、工具名、
%%% tool_call_id、图片 / 音频 / 文档部件、**thinking / redacted_thinking / reasoning 块**
%%% （签过名的不透明载荷：模型回的本来就是占位符版本，原样回放既不泄露也不坏签名）。
%%% 工具定义第一版不遮。
%%%
%%% ═══ `token_transform' ═══ 交付给界面的 token 逐段还原（扣住半个占位符，完流放出）。
%%%
%%% ═══ 失败即拦 ═══ 脱敏器出错（识别器坏了）⇒ throw `{privacy_failed, Reason}'，
%%% 请求没发出；命中「拦截」动作 ⇒ throw `{privacy_blocked, Kinds}'。chat 链统一收成
%%% `{error, _}'。
%%%
%%% ═══ 顺序 ═══ ⭐ 注册在 filters **最后**（离模型最近）：外层（memory 等）存的是原文，
%%% 只有真正发出去的那份是遮过的。⚠ `invoke_chat' 的 `system_prompts' 选项由
%%% beamai_chat_client 作为临时最内层 filter 注入，在本 filter 之内 ⇒ **不经脱敏**；
%%% 要遮的系统提示请作为 system 消息放进 messages。子 agent 有自己的 ChatClient，宿主
%%% 要给它也挂上。
%%%
%%% Opts：`enabled'（`boolean() | fun(() -> boolean())'，缺省 true；关着时请求原样发，
%%% 回复照样过还原——厂商侧状态可能带回占位符）· `on_masked'（`fun(Summary) -> any()'，
%%% 每次调用遮了什么，只有形状，见 beamai_privacy:summarize/1）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_privacy_filter).

-export([new/1, new/2, mask_messages/2, restore_response/2]).

%% @doc 脱敏 filter（缺省选项）
-spec new(beamai_privacy_mask:masker()) -> beamai_filter:filter().
new(Masker) -> new(Masker, #{}).

%% @doc 脱敏 filter（见模块头）
-spec new(beamai_privacy_mask:masker(), map()) -> beamai_filter:filter().
new(Masker, Opts) ->
    beamai_filter:new(<<"privacy">>, #{
        around_chat => fun(#{messages := Msgs} = Req, _FCtx, Next) ->
            Req1 = case enabled(maps:get(enabled, Opts, true)) of
                       true ->
                           {Masked, Summary} = mask_or_throw(Masker, Msgs),
                           notify(maps:get(on_masked, Opts, undefined), Summary),
                           Req#{messages => Masked};
                       false ->
                           Req
                   end,
            case Next(Req1) of
                #{response := R} = Resp -> Resp#{response => restore_response(Masker, R)};
                Other -> Other
            end
        end,
        token_transform => token_transform(Masker)
    }).

%% @doc 消息表 ⇒ {ok, 遮过的消息表, 汇总} | {error, Reason}
-spec mask_messages(beamai_privacy_mask:masker(), [map()]) ->
    {ok, [map()], [map()]} | {error, term()}.
mask_messages(Masker, Msgs) ->
    {_, Texts} = map_messages(Msgs, fun(S, Acc) -> {S, [S | Acc]} end, []),
    case beamai_privacy:mask_texts(Masker, lists:reverse(Texts)) of
        {error, _} = E -> E;
        {ok, Results} ->
            Found = lists:append([F || #{found := F} <- Results]),
            case [K || #{action := block, kind := K} <- Found] of
                [] ->
                    {Masked, []} = map_messages(Msgs, fun(_S, [#{text := T} | Rest]) -> {T, Rest} end,
                                                Results),
                    {ok, Masked, beamai_privacy:summarize(Found)};
                Blocked ->
                    {error, {privacy_blocked, lists:usort(Blocked)}}
            end
    end.

%% @doc ChatResponse 里的占位符还原
-spec restore_response(beamai_privacy_mask:masker(), map()) -> map().
restore_response(Masker, Resp) when is_map(Resp) ->
    R = fun(T) -> beamai_privacy:restore(Masker, T) end,
    Resp1 = case maps:find(content, Resp) of
                {ok, C} when is_binary(C) -> Resp#{content => R(C)};
                _ -> Resp
            end,
    Resp2 = case maps:find(tool_calls, Resp1) of
                {ok, TCs} when is_list(TCs) -> Resp1#{tool_calls => [restore_tool_call(Masker, TC) || TC <- TCs]};
                _ -> Resp1
            end,
    Resp3 = case maps:find(content_blocks, Resp2) of
                {ok, Bs} when is_list(Bs) ->
                    {Bs1, _} = map_blocks(Bs, fun(S, A) -> {R(S), A} end, ok),
                    Resp2#{content_blocks => Bs1};
                _ -> Resp2
            end,
    case Resp3 of
        #{metadata := #{reasoning_content := RC} = Meta} when is_binary(RC) ->
            Resp3#{metadata => Meta#{reasoning_content => R(RC)}};
        _ -> Resp3
    end;
restore_response(_Masker, Other) ->
    Other.

%%====================================================================
%% 内部 - 请求侧
%%====================================================================

mask_or_throw(Masker, Msgs) ->
    case mask_messages(Masker, Msgs) of
        {ok, Masked, Summary} -> {Masked, Summary};
        {error, {privacy_blocked, _} = B} -> throw(B);
        {error, Reason} -> throw({privacy_failed, Reason})
    end.

enabled(F) when is_function(F, 0) -> F() =:= true;
enabled(B) -> B =/= false.

notify(undefined, _Summary) -> ok;
notify(_F, []) -> ok;
notify(F, Summary) ->
    try F(Summary) catch _:_ -> ok end,
    ok.

%% 按固定顺序把消息里要遮的字符串过 F（收集 / 放回两遍走同一个遍历）
map_messages(Msgs, F, Acc0) ->
    lists:mapfoldl(fun(M, Acc) -> map_message(M, F, Acc) end, Acc0, Msgs).

map_message(M, F, Acc0) when is_map(M) ->
    {M1, Acc1} = case maps:find(content, M) of
                     {ok, C} -> {C1, A} = map_content(C, F, Acc0), {M#{content => C1}, A};
                     error -> {M, Acc0}
                 end,
    {M2, Acc2} = case maps:find(tool_calls, M1) of
                     {ok, TCs} when is_list(TCs) ->
                         {TCs1, A2} = lists:mapfoldl(fun(TC, A) -> map_msg_tool_call(TC, F, A) end, Acc1, TCs),
                         {M1#{tool_calls => TCs1}, A2};
                     _ -> {M1, Acc1}
                 end,
    case maps:find(content_blocks, M2) of
        {ok, Bs} when is_list(Bs) ->
            {Bs1, A3} = map_blocks(Bs, F, Acc2),
            {M2#{content_blocks => Bs1}, A3};
        _ -> {M2, Acc2}
    end;
map_message(M, _F, Acc) ->
    {M, Acc}.

map_content(C, F, Acc) when is_binary(C) -> F(C, Acc);
map_content(Parts, F, Acc) when is_list(Parts) ->
    lists:mapfoldl(fun(#{type := text, text := T} = P, A) when is_binary(T) ->
                           {T1, A1} = F(T, A), {P#{text => T1}, A1};
                      (P, A) -> {P, A}
                   end, Acc, Parts);
map_content(C, _F, Acc) -> {C, Acc}.

%% 消息里的工具调用（OpenAI 形：function.arguments 是 JSON 文本或 map）
map_msg_tool_call(#{function := #{arguments := Args} = Fn} = TC, F, Acc) ->
    {Args1, Acc1} = map_arguments(Args, F, Acc),
    {TC#{function => Fn#{arguments => Args1}}, Acc1};
map_msg_tool_call(#{arguments := Args} = TC, F, Acc) ->
    {Args1, Acc1} = map_arguments(Args, F, Acc),
    {TC#{arguments => Args1}, Acc1};
map_msg_tool_call(TC, _F, Acc) ->
    {TC, Acc}.

%% 参数是 JSON 文本 ⇒ 解开走字符串值，没变就原样留（字节不动，cache 友好）
map_arguments(Args, F, Acc) when is_binary(Args) ->
    try json:decode(Args) of
        Decoded when is_map(Decoded); is_list(Decoded) ->
            {New, Acc1} = walk_strings(Decoded, F, Acc),
            case New =:= Decoded of
                true -> {Args, Acc1};
                false -> {iolist_to_binary(json:encode(New)), Acc1}
            end;
        _ -> F(Args, Acc)
    catch _:_ -> F(Args, Acc)
    end;
map_arguments(Args, F, Acc) ->
    walk_strings(Args, F, Acc).

%% 任意嵌套的 map / list 里每个字符串值过 F；键不动
walk_strings(B, F, Acc) when is_binary(B) -> F(B, Acc);
walk_strings(M, F, Acc) when is_map(M) ->
    {KVs, Acc1} = lists:mapfoldl(fun({K, V}, A) -> {V1, A1} = walk_strings(V, F, A), {{K, V1}, A1} end,
                                 Acc, lists:sort(maps:to_list(M))),
    {maps:from_list(KVs), Acc1};
walk_strings(L, F, Acc) when is_list(L) ->
    lists:mapfoldl(fun(X, A) -> walk_strings(X, F, A) end, Acc, L);
walk_strings(X, _F, Acc) ->
    {X, Acc}.

%% content_blocks：text 块与 tool_use 输入过 F；thinking / redacted_thinking / reasoning 不动
map_blocks(Bs, F, Acc) ->
    lists:mapfoldl(fun(#{type := text, text := T} = B, A) when is_binary(T) ->
                           {T1, A1} = F(T, A), {B#{text => T1}, A1};
                      (#{type := tool_use, input := In} = B, A) ->
                           {In1, A1} = walk_strings(In, F, A), {B#{input => In1}, A1};
                      (B, A) -> {B, A}
                   end, Acc, Bs).

%%====================================================================
%% 内部 - 响应侧
%%====================================================================

%% 响应里的工具调用：arguments 是 map，raw_arguments 是 JSON 文本
restore_tool_call(Masker, TC) when is_map(TC) ->
    R = fun(S, A) -> {beamai_privacy:restore(Masker, S), A} end,
    TC1 = case maps:find(arguments, TC) of
              {ok, Args} -> {Args1, _} = walk_strings(Args, R, ok), TC#{arguments => Args1};
              error -> TC
          end,
    TC2 = case maps:find(raw_arguments, TC1) of
              {ok, Raw} when is_binary(Raw) ->
                  TC1#{raw_arguments => beamai_privacy:restore(Masker, Raw, #{json => true})};
              _ -> TC1
          end,
    case maps:find(function, TC2) of
        {ok, #{arguments := FA} = Fn} ->
            FA1 = case is_binary(FA) of
                      true -> beamai_privacy:restore(Masker, FA, #{json => true});
                      false -> element(1, walk_strings(FA, R, ok))
                  end,
            TC2#{function => Fn#{arguments => FA1}};
        _ -> TC2
    end;
restore_tool_call(_Masker, TC) ->
    TC.

%%====================================================================
%% 内部 - token 流
%%====================================================================

%% 状态 = {流式还原器, 最近一个 token 的 meta}；完流放出扣住的（带最近的 meta）
token_transform(Masker) ->
    #{init => {beamai_privacy:stream(Masker), #{}},
      step => fun(#{token := T, meta := Meta}, {S, _}) ->
                  {Out, S1} = beamai_privacy:push(S, T),
                  {[#{token => Out, meta => Meta} || Out =/= <<>>], {S1, Meta}}
              end,
      flush => fun({S, Meta}) ->
                   case beamai_privacy:finish(S) of
                       <<>> -> [];
                       Out -> [#{token => Out, meta => Meta}]
                   end
               end}.
