%%%-------------------------------------------------------------------
%%% @doc A2A 1.0 JSON 编解码
%%%
%%% 内部的 Message / Part / Artifact 就是线上 JSON map（binary key）；
%%% 本模块负责：
%%%
%%% 1. 入口校验：`decode_message/1'、`decode_part/1'、`decode_artifact/1'、
%%%    `decode_send_request/1'、`decode_push_config/1' 把客户端传来的 JSON
%%%    校验并收窄成只含规范字段的 map，出错返回
%%%    `{error, {invalid_params, Detail}}'；
%%% 2. 出口编码：`encode_task/2'、`status_update/1'、`artifact_update/1'、
%%%    `stream_response/2'、`send_message_response/2' 等；
%%% 3. 便捷构造：`text_part/1'、`data_part/1'、`text_message/2'、
%%%    `message_text/1' 等，供执行器与客户端使用。
%%%
%%% 内部任务快照（`beamai_a2a_task:get/1' 的返回）形如：
%%% ```
%%% #{id, context_id, state, status_message, status_timestamp,
%%%   history => [Message], artifacts => [Artifact], metadata,
%%%   owner, tenant, created_at}
%%% '''
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_convert).

-export([
    %% 入口校验
    decode_message/1,
    decode_part/1,
    decode_parts/1,
    decode_artifact/1,
    decode_send_request/1,
    decode_push_config/1,
    decode_int/1,
    decode_bool/1,

    %% 出口编码
    encode_task/1,
    encode_task/2,
    encode_status/3,
    status_update/1,
    artifact_update/1,
    stream_response/2,
    send_message_response/2,
    encode_push_config/1,
    trim_history/2,

    %% 便捷构造
    text_part/1,
    data_part/1,
    raw_part/2,
    url_part/2,
    text_message/2,
    new_message/2,
    to_parts/1,
    message_text/1,
    new_artifact/2,
    generate_message_id/0
]).

-type json() :: beamai_a2a_types:json().
-type decode_error() :: {error, {invalid_params, binary()}}.

-export_type([decode_error/0]).

%%====================================================================
%% 入口校验
%%====================================================================

%% @doc 校验并收窄一条 Message
-spec decode_message(term()) -> {ok, json()} | decode_error().
decode_message(M) when is_map(M) ->
    try
        MessageId = req_string(M, <<"messageId">>, <<"message.messageId">>),
        Role = case beamai_a2a_types:binary_to_role(maps:get(<<"role">>, M, undefined)) of
            undefined -> throw(<<"message.role must be ROLE_USER or ROLE_AGENT">>);
            _ -> maps:get(<<"role">>, M)
        end,
        Parts = case decode_parts(maps:get(<<"parts">>, M, undefined)) of
            {ok, []} -> throw(<<"message.parts must not be empty">>);
            {ok, Ps} -> Ps;
            {error, {invalid_params, D}} -> throw(D)
        end,
        Base = #{<<"messageId">> => MessageId, <<"role">> => Role, <<"parts">> => Parts},
        Msg = lists:foldl(fun(F, Acc) -> F(M, Acc) end, Base, [
            opt_string(<<"contextId">>),
            opt_string(<<"taskId">>),
            opt_object(<<"metadata">>),
            opt_string_list(<<"extensions">>),
            opt_string_list(<<"referenceTaskIds">>)
        ]),
        {ok, Msg}
    catch
        throw:Detail when is_binary(Detail) -> {error, {invalid_params, Detail}}
    end;
decode_message(_) ->
    {error, {invalid_params, <<"message must be an object">>}}.

%% @doc 校验 Part 列表
-spec decode_parts(term()) -> {ok, [json()]} | decode_error().
decode_parts(Parts) when is_list(Parts) ->
    decode_parts(Parts, []);
decode_parts(_) ->
    {error, {invalid_params, <<"parts must be an array">>}}.

decode_parts([], Acc) ->
    {ok, lists:reverse(Acc)};
decode_parts([P | Rest], Acc) ->
    case decode_part(P) of
        {ok, Part} -> decode_parts(Rest, [Part | Acc]);
        Error -> Error
    end.

%% @doc 校验单个 Part（text / raw / url / data 恰好一个）
-spec decode_part(term()) -> {ok, json()} | decode_error().
decode_part(P) when is_map(P) ->
    Present = [K || K <- [<<"text">>, <<"raw">>, <<"url">>, <<"data">>], maps:is_key(K, P)],
    try
        Content = case Present of
            [<<"text">>] -> #{<<"text">> => string_value(P, <<"text">>)};
            [<<"url">>] -> #{<<"url">> => string_value(P, <<"url">>)};
            [<<"raw">>] ->
                Raw = string_value(P, <<"raw">>),
                _ = try base64:decode(Raw)
                    catch _:_ -> throw(<<"part.raw must be base64">>)
                    end,
                #{<<"raw">> => Raw};
            [<<"data">>] -> #{<<"data">> => maps:get(<<"data">>, P)};
            [] -> throw(<<"part must contain one of text, raw, url, data">>);
            _ -> throw(<<"part must contain exactly one of text, raw, url, data">>)
        end,
        Part = lists:foldl(fun(F, Acc) -> F(P, Acc) end, Content, [
            opt_object(<<"metadata">>),
            opt_string(<<"filename">>),
            opt_string(<<"mediaType">>)
        ]),
        {ok, Part}
    catch
        throw:Detail when is_binary(Detail) -> {error, {invalid_params, Detail}}
    end;
decode_part(_) ->
    {error, {invalid_params, <<"part must be an object">>}}.

%% @doc 校验 Artifact
-spec decode_artifact(term()) -> {ok, json()} | decode_error().
decode_artifact(A) when is_map(A) ->
    try
        Id = req_string(A, <<"artifactId">>, <<"artifact.artifactId">>),
        Parts = case decode_parts(maps:get(<<"parts">>, A, undefined)) of
            {ok, []} -> throw(<<"artifact.parts must not be empty">>);
            {ok, Ps} -> Ps;
            {error, {invalid_params, D}} -> throw(D)
        end,
        Art = lists:foldl(fun(F, Acc) -> F(A, Acc) end,
                          #{<<"artifactId">> => Id, <<"parts">> => Parts}, [
            opt_string(<<"name">>),
            opt_string(<<"description">>),
            opt_object(<<"metadata">>),
            opt_string_list(<<"extensions">>)
        ]),
        {ok, Art}
    catch
        throw:Detail when is_binary(Detail) -> {error, {invalid_params, Detail}}
    end;
decode_artifact(_) ->
    {error, {invalid_params, <<"artifact must be an object">>}}.

%% @doc 校验 SendMessageRequest
%%
%% 返回：
%% ```
%% #{message => Message, tenant => binary() | undefined, metadata => map(),
%%   accepted_output_modes => [binary()], history_length => integer() | undefined,
%%   return_immediately => boolean(), push_config => json() | undefined}
%% '''
-spec decode_send_request(term()) -> {ok, map()} | decode_error().
decode_send_request(Params) when is_map(Params) ->
    case decode_message(maps:get(<<"message">>, Params, undefined)) of
        {ok, Msg} ->
            Conf = maps:get(<<"configuration">>, Params, #{}),
            try
                is_map(Conf) orelse throw(<<"configuration must be an object">>),
                Modes = string_list(Conf, <<"acceptedOutputModes">>),
                HistLen = opt_int(Conf, <<"historyLength">>),
                RetImm = case decode_bool(maps:get(<<"returnImmediately">>, Conf, false)) of
                    {ok, B} -> B;
                    error -> throw(<<"configuration.returnImmediately must be a boolean">>)
                end,
                Push = case maps:get(<<"taskPushNotificationConfig">>, Conf, undefined) of
                    undefined -> undefined;
                    null -> undefined;
                    PC ->
                        case decode_push_config(PC) of
                            {ok, Cfg} -> Cfg;
                            {error, {invalid_params, D}} -> throw(D)
                        end
                end,
                Metadata = case maps:get(<<"metadata">>, Params, #{}) of
                    MD when is_map(MD) -> MD;
                    null -> #{};
                    _ -> throw(<<"metadata must be an object">>)
                end,
                {ok, #{
                    message => Msg,
                    tenant => opt_tenant(Params),
                    metadata => Metadata,
                    accepted_output_modes => Modes,
                    history_length => HistLen,
                    return_immediately => RetImm,
                    push_config => Push
                }}
            catch
                throw:Detail when is_binary(Detail) -> {error, {invalid_params, Detail}}
            end;
        Error ->
            Error
    end;
decode_send_request(_) ->
    {error, {invalid_params, <<"params must be an object">>}}.

%% @doc 校验 TaskPushNotificationConfig
-spec decode_push_config(term()) -> {ok, json()} | decode_error().
decode_push_config(C) when is_map(C) ->
    try
        Url = req_string(C, <<"url">>, <<"pushNotificationConfig.url">>),
        Base = #{<<"url">> => Url},
        Cfg0 = lists:foldl(fun(F, Acc) -> F(C, Acc) end, Base, [
            opt_string(<<"id">>),
            opt_string(<<"taskId">>),
            opt_string(<<"token">>),
            opt_string(<<"tenant">>)
        ]),
        Cfg = case maps:get(<<"authentication">>, C, undefined) of
            undefined -> Cfg0;
            null -> Cfg0;
            Auth when is_map(Auth) ->
                Scheme = req_string(Auth, <<"scheme">>, <<"authentication.scheme">>),
                AuthOut = case maps:get(<<"credentials">>, Auth, undefined) of
                    Cred when is_binary(Cred) -> #{<<"scheme">> => Scheme, <<"credentials">> => Cred};
                    undefined -> #{<<"scheme">> => Scheme};
                    _ -> throw(<<"authentication.credentials must be a string">>)
                end,
                Cfg0#{<<"authentication">> => AuthOut};
            _ -> throw(<<"authentication must be an object">>)
        end,
        {ok, Cfg}
    catch
        throw:Detail when is_binary(Detail) -> {error, {invalid_params, Detail}}
    end;
decode_push_config(_) ->
    {error, {invalid_params, <<"push notification config must be an object">>}}.

%% @doc 解析 int32 字段（JSON 数字或查询串里的十进制串）
-spec decode_int(term()) -> {ok, integer()} | error.
decode_int(N) when is_integer(N) -> {ok, N};
decode_int(B) when is_binary(B) ->
    try {ok, binary_to_integer(B)}
    catch _:_ -> error
    end;
decode_int(_) -> error.

%% @doc 解析布尔字段（JSON 布尔或查询串里的 true / false）
-spec decode_bool(term()) -> {ok, boolean()} | error.
decode_bool(B) when is_boolean(B) -> {ok, B};
decode_bool(<<"true">>) -> {ok, true};
decode_bool(<<"false">>) -> {ok, false};
decode_bool(_) -> error.

%%====================================================================
%% 出口编码
%%====================================================================

%% @doc 编码任务快照（全部历史、带产物）
-spec encode_task(map()) -> json().
encode_task(Task) ->
    encode_task(Task, #{}).

%% @doc 编码任务快照
%%
%% Opts：
%% - `history_length'：undefined = 全部，0 = 不出 history，N = 最近 N 条
%% - `include_artifacts'：缺省 true；false 时完全不出 artifacts 字段
-spec encode_task(map(), map()) -> json().
encode_task(Task, Opts) ->
    #{id := Id, state := State} = Task,
    Base = #{
        <<"id">> => Id,
        <<"status">> => encode_status(State,
                                      maps:get(status_message, Task, undefined),
                                      maps:get(status_timestamp, Task, undefined))
    },
    WithCtx = put_if(<<"contextId">>, maps:get(context_id, Task, undefined), Base),
    WithArtifacts = case maps:get(include_artifacts, Opts, true) of
        true ->
            case maps:get(artifacts, Task, []) of
                [] -> WithCtx;
                Arts -> WithCtx#{<<"artifacts">> => Arts}
            end;
        false ->
            WithCtx
    end,
    WithHistory = case trim_history(maps:get(history, Task, []),
                                    maps:get(history_length, Opts, undefined)) of
        [] -> WithArtifacts;
        Hist -> WithArtifacts#{<<"history">> => Hist}
    end,
    case maps:get(metadata, Task, #{}) of
        M when is_map(M), map_size(M) > 0 -> WithHistory#{<<"metadata">> => M};
        _ -> WithHistory
    end.

%% @doc 按 historyLength 截取最近 N 条
-spec trim_history([json()], integer() | undefined) -> [json()].
trim_history(History, undefined) -> History;
trim_history(_History, N) when is_integer(N), N =< 0 -> [];
trim_history(History, N) when is_integer(N) ->
    Len = length(History),
    case Len =< N of
        true -> History;
        false -> lists:nthtail(Len - N, History)
    end.

%% @doc 编码 TaskStatus
-spec encode_status(beamai_a2a_types:task_state(), json() | undefined,
                    integer() | undefined) -> json().
encode_status(State, Message, Ts) ->
    S0 = #{<<"state">> => beamai_a2a_types:task_state_to_binary(State)},
    S1 = case Message of
        M when is_map(M) -> S0#{<<"message">> => M};
        _ -> S0
    end,
    case Ts of
        T when is_integer(T) -> S1#{<<"timestamp">> => beamai_a2a_types:timestamp_to_iso8601(T)};
        _ -> S1
    end.

%% @doc 编码 TaskStatusUpdateEvent
%%
%% 入参：`#{task_id, context_id, state, message, timestamp, metadata}'。
-spec status_update(map()) -> json().
status_update(#{task_id := TaskId, context_id := CtxId, state := State} = E) ->
    Ev = #{
        <<"taskId">> => TaskId,
        <<"contextId">> => CtxId,
        <<"status">> => encode_status(State, maps:get(message, E, undefined),
                                      maps:get(timestamp, E, undefined))
    },
    put_metadata(maps:get(metadata, E, undefined), Ev).

%% @doc 编码 TaskArtifactUpdateEvent
%%
%% 入参：`#{task_id, context_id, artifact, append, last_chunk, metadata}'。
-spec artifact_update(map()) -> json().
artifact_update(#{task_id := TaskId, context_id := CtxId, artifact := Art} = E) ->
    Ev0 = #{
        <<"taskId">> => TaskId,
        <<"contextId">> => CtxId,
        <<"artifact">> => Art
    },
    Ev1 = case maps:get(append, E, false) of
        true -> Ev0#{<<"append">> => true};
        _ -> Ev0
    end,
    Ev2 = case maps:get(last_chunk, E, false) of
        true -> Ev1#{<<"lastChunk">> => true};
        _ -> Ev1
    end,
    put_metadata(maps:get(metadata, E, undefined), Ev2).

%% @doc 包装 StreamResponse（task / message / statusUpdate / artifactUpdate）
-spec stream_response(task | message | status_update | artifact_update, json()) -> json().
stream_response(task, J) -> #{<<"task">> => J};
stream_response(message, J) -> #{<<"message">> => J};
stream_response(status_update, J) -> #{<<"statusUpdate">> => J};
stream_response(artifact_update, J) -> #{<<"artifactUpdate">> => J}.

%% @doc 包装 SendMessageResponse（task / message）
-spec send_message_response(task | message, json()) -> json().
send_message_response(task, J) -> #{<<"task">> => J};
send_message_response(message, J) -> #{<<"message">> => J}.

%% @doc 编码推送配置（credentials 打码）
-spec encode_push_config(json()) -> json().
encode_push_config(Cfg) ->
    case maps:get(<<"authentication">>, Cfg, undefined) of
        #{<<"credentials">> := _} = Auth ->
            Cfg#{<<"authentication">> => Auth#{<<"credentials">> => <<"***">>}};
        _ ->
            Cfg
    end.

%%====================================================================
%% 便捷构造
%%====================================================================

%% @doc 文本 Part
-spec text_part(iodata()) -> json().
text_part(Text) ->
    #{<<"text">> => iolist_to_binary(Text)}.

%% @doc 结构化数据 Part
-spec data_part(term()) -> json().
data_part(Data) ->
    #{<<"data">> => Data, <<"mediaType">> => <<"application/json">>}.

%% @doc 原始字节 Part（自动 base64）
-spec raw_part(binary(), binary()) -> json().
raw_part(Bytes, MediaType) ->
    #{<<"raw">> => base64:encode(Bytes), <<"mediaType">> => MediaType}.

%% @doc URL 引用 Part
-spec url_part(binary(), binary()) -> json().
url_part(Url, MediaType) ->
    #{<<"url">> => Url, <<"mediaType">> => MediaType}.

%% @doc 构造一条文本消息（自动生成 messageId）
-spec text_message(user | agent, iodata()) -> json().
text_message(Role, Text) ->
    new_message(Role, [text_part(Text)]).

%% @doc 构造一条消息（自动生成 messageId）
-spec new_message(user | agent, [json()]) -> json().
new_message(Role, Parts) ->
    #{
        <<"messageId">> => generate_message_id(),
        <<"role">> => beamai_a2a_types:role_to_binary(Role),
        <<"parts">> => Parts
    }.

%% @doc 文本 / Part / Part 列表 → Part 列表
-spec to_parts(iodata() | json() | [json()]) -> [json()].
to_parts(Bin) when is_binary(Bin) -> [text_part(Bin)];
to_parts(Part) when is_map(Part) -> [Part];
to_parts([First | _] = Parts) when is_map(First) -> Parts;
to_parts([]) -> [];
to_parts(IoList) when is_list(IoList) -> [text_part(IoList)].

%% @doc 拼出消息里所有 text Part 的文本（换行分隔）
-spec message_text(json() | undefined) -> binary().
message_text(#{<<"parts">> := Parts}) ->
    Texts = [T || #{<<"text">> := T} <- Parts, is_binary(T)],
    iolist_to_binary(lists:join(<<"\n">>, Texts));
message_text(_) ->
    <<>>.

%% @doc 构造 Artifact（自动生成 artifactId）
-spec new_artifact(iodata() | json() | [json()], map()) -> json().
new_artifact(Content, Opts) ->
    Base = #{
        <<"artifactId">> => maps:get(artifact_id, Opts, beamai_id:gen_id(<<"artifact">>)),
        <<"parts">> => to_parts(Content)
    },
    B1 = put_if(<<"name">>, maps:get(name, Opts, undefined), Base),
    B2 = put_if(<<"description">>, maps:get(description, Opts, undefined), B1),
    put_metadata(maps:get(metadata, Opts, undefined), B2).

%% @doc 生成消息 ID
-spec generate_message_id() -> binary().
generate_message_id() ->
    beamai_id:gen_id(<<"msg">>).

%%====================================================================
%% 内部
%%====================================================================

req_string(M, Key, Label) ->
    case maps:get(Key, M, undefined) of
        V when is_binary(V), V =/= <<>> -> V;
        _ -> throw(<<Label/binary, " is required and must be a non-empty string">>)
    end.

string_value(M, Key) ->
    case maps:get(Key, M) of
        V when is_binary(V) -> V;
        _ -> throw(<<"part.", Key/binary, " must be a string">>)
    end.

opt_string(Key) ->
    fun(Src, Acc) ->
        case maps:get(Key, Src, undefined) of
            undefined -> Acc;
            null -> Acc;
            <<>> -> Acc;
            V when is_binary(V) -> Acc#{Key => V};
            _ -> throw(<<Key/binary, " must be a string">>)
        end
    end.

opt_object(Key) ->
    fun(Src, Acc) ->
        case maps:get(Key, Src, undefined) of
            undefined -> Acc;
            null -> Acc;
            V when is_map(V) -> Acc#{Key => V};
            _ -> throw(<<Key/binary, " must be an object">>)
        end
    end.

opt_string_list(Key) ->
    fun(Src, Acc) ->
        case string_list(Src, Key) of
            [] -> Acc;
            L -> Acc#{Key => L}
        end
    end.

string_list(Src, Key) ->
    case maps:get(Key, Src, undefined) of
        undefined -> [];
        null -> [];
        L when is_list(L) ->
            case lists:all(fun is_binary/1, L) of
                true -> L;
                false -> throw(<<Key/binary, " must be an array of strings">>)
            end;
        _ -> throw(<<Key/binary, " must be an array of strings">>)
    end.

opt_int(Src, Key) ->
    case maps:get(Key, Src, undefined) of
        undefined -> undefined;
        null -> undefined;
        V ->
            case decode_int(V) of
                {ok, N} when N >= 0 -> N;
                _ -> throw(<<Key/binary, " must be a non-negative integer">>)
            end
    end.

opt_tenant(Params) ->
    case maps:get(<<"tenant">>, Params, undefined) of
        T when is_binary(T), T =/= <<>> -> T;
        _ -> undefined
    end.

put_if(_Key, undefined, M) -> M;
put_if(_Key, <<>>, M) -> M;
put_if(Key, V, M) -> M#{Key => V}.

put_metadata(MD, M) when is_map(MD), map_size(MD) > 0 -> M#{<<"metadata">> => MD};
put_metadata(_, M) -> M.
