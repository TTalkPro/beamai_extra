%%%-------------------------------------------------------------------
%%% @doc token 粗估（零依赖）——上下文压缩、工具结果截断共用一份口径
%%% （对照 clj-agent `im.ttalk.agent.tokens`）。
%%%
%%% 口径（宁高勿低：低估会让压缩来不及触发，高估只是早压一点）：
%%% - ASCII 每 4 个字符 1 token（英文 / 代码的经验值）；
%%% - 非 ASCII 每个码点 1 token（CJK 实测约 0.6–1.2，取保守端）；
%%% - 每条消息 +4（角色 / 分隔开销）；
%%% - 工具调用 = 名字 + 参数 JSON；
%%% - 图片 / 文件部件按固定值（1844 / 3000，同 Keelson / Codex：⛔ 按 base64 长度算——
%%%   那会把一张图算成几万 token）。
%%%
%%% ```
%%% 3 = beamai_policy_tokens:estimate_text(<<"hello world">>),
%%% N = beamai_policy_tokens:estimate_message(#{role => user, content => <<"你好"/utf8>>}),
%%% T = beamai_policy_tokens:estimate_messages(Msgs),
%%% R = beamai_policy_tokens:estimate_request(Msgs, #{system_prompts => SP, tools => Tools}).
%%% '''
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_policy_tokens).

-export([estimate_text/1, estimate_message/1, estimate_messages/1, estimate_request/2]).

-define(IMAGE_TOKENS, 1844).
-define(DOCUMENT_TOKENS, 3000).
-define(MESSAGE_OVERHEAD, 4).

%% @doc 一段文本的近似 token 数（非 binary 先转文本；undefined / null → 0）。
-spec estimate_text(term()) -> non_neg_integer().
estimate_text(undefined) -> 0;
estimate_text(null) -> 0;
estimate_text(B) when is_binary(B) ->
    {Ascii, Other} = scan(B, 0, 0),
    Other + (Ascii + 3) div 4;
estimate_text(L) when is_list(L) ->
    try unicode:characters_to_binary(L) of
        B when is_binary(B) -> estimate_text(B);
        _ -> estimate_text(term_text(L))
    catch
        _:_ -> estimate_text(term_text(L))
    end;
estimate_text(A) when is_atom(A) -> estimate_text(atom_to_binary(A, utf8));
estimate_text(T) -> estimate_text(term_text(T)).

%% @doc 一条消息的近似 token 数（内容 + 工具调用 + 固定开销）。
-spec estimate_message(map()) -> non_neg_integer().
estimate_message(M) when is_map(M) ->
    ?MESSAGE_OVERHEAD
        + estimate_content(maps:get(content, M, null))
        + lists:sum([call_tokens(TC) || TC <- tool_calls_of(M)]);
estimate_message(_) ->
    ?MESSAGE_OVERHEAD.

%% @doc 消息序列的近似 token 总数。
-spec estimate_messages([map()]) -> non_neg_integer().
estimate_messages(Msgs) ->
    lists:sum([estimate_message(M) || M <- Msgs]).

%% @doc 整包估算：消息 + 系统提示（`system_prompts' 消息列表或 `system_prompt'
%% 文本）+ 工具定义（`tools'），都占窗口。
-spec estimate_request([map()], map()) -> non_neg_integer().
estimate_request(Msgs, Opts) ->
    estimate_messages(Msgs)
        + estimate_messages(listify(maps:get(system_prompts, Opts, [])))
        + estimate_text(maps:get(system_prompt, Opts, undefined))
        + lists:sum([estimate_text(term_text(T)) || T <- listify(maps:get(tools, Opts, []))]).

%%====================================================================
%% 内部
%%====================================================================

%% ASCII 字节数 / 非 ASCII 码点数（UTF-8 首字节计一个码点；续字节 10xxxxxx 不计）
scan(<<C, Rest/binary>>, A, O) when C < 128 -> scan(Rest, A + 1, O);
scan(<<C, Rest/binary>>, A, O) when C >= 16#C0 -> scan(Rest, A, O + 1);
scan(<<_, Rest/binary>>, A, O) -> scan(Rest, A, O);
scan(<<>>, A, O) -> {A, O}.

estimate_content(null) -> 0;
estimate_content(undefined) -> 0;
estimate_content(B) when is_binary(B) -> estimate_text(B);
estimate_content(Parts) when is_list(Parts) -> lists:sum([part_tokens(P) || P <- Parts]);
estimate_content(Other) -> estimate_text(term_text(Other)).

part_tokens(B) when is_binary(B) -> estimate_text(B);
part_tokens(#{text := T}) -> estimate_text(T);
part_tokens(#{<<"text">> := T}) -> estimate_text(T);
part_tokens(#{type := T} = P) -> typed_part(norm(T), P);
part_tokens(#{<<"type">> := T} = P) -> typed_part(norm(T), P);
part_tokens(P) -> estimate_text(term_text(P)).

typed_part(<<"image">>, _) -> ?IMAGE_TOKENS;
typed_part(<<"image_url">>, _) -> ?IMAGE_TOKENS;
typed_part(<<"media">>, P) ->
    case media_type(P) of
        <<"image/", _/binary>> -> ?IMAGE_TOKENS;
        _ -> ?DOCUMENT_TOKENS
    end;
typed_part(<<"file">>, P) -> typed_part(<<"media">>, P);
typed_part(<<"document">>, _) -> ?DOCUMENT_TOKENS;
typed_part(<<"audio">>, _) -> ?DOCUMENT_TOKENS;
typed_part(_, P) -> estimate_text(term_text(P)).

media_type(P) ->
    Inner = maps:get(part, P, P),
    case maps:get(media_type, Inner, maps:get(mime_type, Inner, undefined)) of
        B when is_binary(B) -> B;
        _ -> <<>>
    end.

norm(A) when is_atom(A) -> atom_to_binary(A, utf8);
norm(B) when is_binary(B) -> B;
norm(_) -> <<>>.

tool_calls_of(#{tool_calls := TCs}) when is_list(TCs) -> TCs;
tool_calls_of(_) -> [].

call_tokens(TC) ->
    try beamai_tool:parse_tool_call(TC) of
        {_Id, Name, Args} -> estimate_text(Name) + estimate_text(term_text(Args))
    catch
        _:_ -> estimate_text(term_text(TC))
    end.

listify(L) when is_list(L) -> L;
listify(undefined) -> [];
listify(X) -> [X].

%% 任意 term → 文本（map / list 走 JSON，失败退回 ~p）
term_text(B) when is_binary(B) -> B;
term_text(T) ->
    try beamai_tool:encode_result(T)
    catch _:_ -> iolist_to_binary(io_lib:format("~p", [T]))
    end.
