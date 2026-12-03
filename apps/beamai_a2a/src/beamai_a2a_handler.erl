%%%-------------------------------------------------------------------
%%% @doc A2A 1.0 操作层（与绑定无关）
%%%
%%% 实现规范 §3 的 11 个抽象操作。入参是线上 JSON（binary key）的请求消息，
%%% 出参是线上 JSON 结果；JSON-RPC 与 HTTP+JSON 两个绑定都落到这里。
%%%
%%% 操作在**调用者进程**里执行：阻塞的 SendMessage 在这里订阅任务事件等待，
%%% 流式操作返回一个 stream，由调用者用 {@link stream_next/2} 逐个取事件。
%%%
%%% 返回：
%%% - `{ok, Result}'：结果 JSON；
%%% - `{stream, Stream}'：SendStreamingMessage / SubscribeToTask；
%%% - `{error, beamai_a2a_errors:error()}'。
%%%
%%% 请求上下文 ReqCtx（由 HTTP 层填）：
%%% ```
%%% #{owner => binary(),            %% 认证主体（缺省 anonymous）
%%%   authenticated => boolean(),   %% 是否经过认证（扩展名片要求）
%%%   extensions => [binary()],     %% 客户端声明启用的扩展
%%%   version => binary()}          %% 协商后的协议版本
%%% '''
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_handler).

-export([
    handle/4,
    call/3,
    stream_next/2,
    stream_close/1
]).

-type operation() :: send_message
                   | send_streaming_message
                   | get_task
                   | list_tasks
                   | cancel_task
                   | subscribe_to_task
                   | create_push_config
                   | get_push_config
                   | list_push_configs
                   | delete_push_config
                   | get_extended_agent_card.

-opaque stream() :: #{
    task := pid(),
    task_id := binary(),
    mode := send | subscribe,
    queue := [map()],
    closing := boolean(),
    monitor := reference()
}.

-type result() :: {ok, map()} | {stream, stream()} | {error, beamai_a2a_errors:error()}.

-export_type([operation/0, stream/0, result/0]).

-define(DEFAULT_PAGE_SIZE, 50).
-define(MAX_PAGE_SIZE, 100).

%%====================================================================
%% API
%%====================================================================

%% @doc 执行一个操作
-spec handle(beamai_a2a_server:server(), operation(), map(), map()) -> result().
handle(Server, Op, Params, ReqCtx) when is_map(Params) ->
    Config = beamai_a2a_server:config(Server),
    Ctx = ReqCtx#{server => Server, config => Config},
    try
        dispatch(Op, Params, Ctx)
    catch
        throw:{a2a_error, _, _, _} = Err -> {error, Err}
    end;
handle(_Server, _Op, _Params, _ReqCtx) ->
    {error, beamai_a2a_errors:new(invalid_params, <<"params must be an object">>)}.

%% @doc 进程内直接调用（匿名主体，适合测试与嵌入）
-spec call(beamai_a2a_server:server(), operation(), map()) -> result().
call(Server, Op, Params) ->
    handle(Server, Op, Params, #{owner => <<"anonymous">>, authenticated => false,
                                 extensions => [], version => beamai_a2a_types:protocol_version()}).

%% @doc 取流里的下一个 StreamResponse
%%
%% 返回 `{event, StreamResponse, Stream}'、`done'（流结束，已退订）或
%% `{timeout, Stream}'（Timeout 内没有事件，调用者可发保活后继续）。
-spec stream_next(stream(), timeout()) -> {event, map(), stream()} | done | {timeout, stream()}.
stream_next(#{queue := [E | Q]} = S, _Timeout) ->
    {event, E, S#{queue := Q}};
stream_next(#{closing := true} = S, _Timeout) ->
    stream_close(S),
    done;
stream_next(#{task_id := Id, mode := Mode, monitor := Ref} = S, Timeout) ->
    receive
        {a2a_task_event, Id, Kind, Event, State} ->
            Closing = Kind =:= status_update andalso ends_stream(Mode, State),
            {event, beamai_a2a_convert:stream_response(Kind, Event), S#{closing := Closing}};
        {'DOWN', Ref, process, _, _} ->
            flush_events(Id),
            done
    after Timeout ->
        {timeout, S}
    end.

%% @doc 提前关闭流（退订并清掉邮箱里残留的事件）
-spec stream_close(stream()) -> ok.
stream_close(#{task := Pid, task_id := Id, monitor := Ref}) ->
    beamai_a2a_task:unsubscribe(Pid),
    erlang:demonitor(Ref, [flush]),
    flush_events(Id).

%%====================================================================
%% 分派
%%====================================================================

dispatch(send_message, P, Ctx) -> send_message(P, Ctx, blocking);
dispatch(send_streaming_message, P, Ctx) ->
    require_capability(streaming, Ctx),
    send_message(P, Ctx, streaming);
dispatch(get_task, P, Ctx) -> get_task(P, Ctx);
dispatch(list_tasks, P, Ctx) -> list_tasks(P, Ctx);
dispatch(cancel_task, P, Ctx) -> cancel_task(P, Ctx);
dispatch(subscribe_to_task, P, Ctx) ->
    require_capability(streaming, Ctx),
    subscribe_to_task(P, Ctx);
dispatch(create_push_config, P, Ctx) -> create_push_config(P, Ctx);
dispatch(get_push_config, P, Ctx) -> get_push_config(P, Ctx);
dispatch(list_push_configs, P, Ctx) -> list_push_configs(P, Ctx);
dispatch(delete_push_config, P, Ctx) -> delete_push_config(P, Ctx);
dispatch(get_extended_agent_card, _P, Ctx) -> get_extended_agent_card(Ctx);
dispatch(Op, _P, _Ctx) ->
    throw(beamai_a2a_errors:new(method_not_found, <<"unknown operation">>, #{operation => Op})).

%%====================================================================
%% SendMessage / SendStreamingMessage
%%====================================================================

send_message(Params, #{server := Server, config := Config} = Ctx, Mode) ->
    Req = case beamai_a2a_convert:decode_send_request(Params) of
        {ok, R} -> R;
        {error, {invalid_params, D}} -> throw(beamai_a2a_errors:new(invalid_params, D))
    end,
    check_content_types(Req, Config),
    Msg = maps:get(message, Req),
    Scope = scope(Ctx, maps:get(tenant, Req)),
    {TaskPid, TaskId, ContextId, History} =
        case maps:get(<<"taskId">>, Msg, undefined) of
            undefined -> new_task(Server, Msg, Req, Scope);
            Tid -> continue_task(Server, Tid, Msg, Scope)
        end,
    case maps:get(push_config, Req) of
        undefined -> ok;
        PushCfg -> do_create_push(TaskId, PushCfg, Ctx)
    end,
    Waiting = Mode =:= streaming orelse not maps:get(return_immediately, Req),
    Snapshot = case Waiting of
        true -> subscribe(TaskPid);
        false -> undefined
    end,
    ExecCtx = #{
        task_id => TaskId,
        context_id => ContextId,
        message => Msg,
        history => History,
        extensions => maps:get(extensions, Ctx, []),
        tenant => maps:get(tenant, Scope),
        owner => maps:get(owner, Scope),
        metadata => maps:get(metadata, Req),
        accepted_output_modes => maps:get(accepted_output_modes, Req),
        agent_config => maps:get(agent_config, Config)
    },
    case beamai_a2a_executor:start(TaskPid, maps:get(executor, Config), ExecCtx) of
        ok -> ok;
        {error, Reason} ->
            Waiting andalso beamai_a2a_task:unsubscribe(TaskPid),
            flush_events(TaskId),
            throw(beamai_a2a_errors:new(unsupported_operation,
                                        <<"task cannot accept a message now">>,
                                        #{taskId => TaskId, reason => Reason}))
    end,
    HistLen = maps:get(history_length, Req),
    case Mode of
        streaming ->
            First = beamai_a2a_convert:stream_response(
                      task, beamai_a2a_convert:encode_task(Snapshot, #{history_length => HistLen})),
            {stream, new_stream(TaskPid, TaskId, send, [First])};
        blocking when Waiting ->
            Timeout = maps:get(blocking_timeout, Config),
            wait_settled(TaskPid, TaskId, Timeout),
            task_result(TaskPid, HistLen);
        blocking ->
            task_result(TaskPid, HistLen)
    end.

new_task(Server, Msg, Req, Scope) ->
    ContextId = case maps:get(<<"contextId">>, Msg, undefined) of
        undefined -> beamai_id:gen_id(<<"ctx">>);
        C -> C
    end,
    Opts = #{
        context_id => ContextId,
        owner => maps:get(owner, Scope),
        tenant => maps:get(tenant, Scope),
        metadata => maps:get(metadata, Req),
        message => Msg
    },
    case beamai_a2a_server:create_task(Server, Opts) of
        {ok, TaskId, Pid} ->
            {Pid, TaskId, ContextId, [Msg#{<<"taskId">> => TaskId, <<"contextId">> => ContextId}]};
        {error, Reason} ->
            throw(beamai_a2a_errors:new(internal_error, <<"failed to create task">>,
                                        #{reason => Reason}))
    end.

continue_task(Server, TaskId, Msg, Scope) ->
    Pid = lookup(Server, TaskId, Scope),
    Snap = snapshot(Pid, TaskId),
    #{context_id := Ctx, state := State} = Snap,
    case maps:get(<<"contextId">>, Msg, Ctx) of
        Ctx -> ok;
        _ -> throw(beamai_a2a_errors:new(invalid_params,
                                         <<"message.contextId does not match the task's contextId">>))
    end,
    beamai_a2a_types:is_terminal_state(State) andalso
        throw(beamai_a2a_errors:new(unsupported_operation,
                                    <<"task is in a terminal state">>,
                                    #{taskId => TaskId,
                                      state => beamai_a2a_types:task_state_to_binary(State)})),
    case beamai_a2a_task:add_message(Pid, Msg) of
        ok -> ok;
        {error, _} -> throw(task_not_found(TaskId))
    end,
    Stamped = Msg#{<<"taskId">> => TaskId, <<"contextId">> => Ctx},
    {Pid, TaskId, Ctx, maps:get(history, Snap) ++ [Stamped]}.

check_content_types(Req, Config) ->
    OutModes = maps:get(output_modes, Config),
    case maps:get(accepted_output_modes, Req) of
        [] -> ok;
        Accepted ->
            Compatible = lists:member(<<"*/*">>, Accepted) orelse
                         lists:member(<<"*/*">>, OutModes) orelse
                         lists:any(fun(M) -> lists:member(M, OutModes) end, Accepted),
            Compatible orelse
                throw(beamai_a2a_errors:new(content_type_not_supported,
                                            <<"none of acceptedOutputModes is supported">>,
                                            #{supported => OutModes}))
    end,
    InModes = maps:get(input_modes, Config),
    Parts = maps:get(<<"parts">>, maps:get(message, Req)),
    Bad = [MT || #{<<"mediaType">> := MT} <- Parts,
                 not media_type_accepted(MT, InModes)],
    case Bad of
        [] -> ok;
        [MT | _] ->
            throw(beamai_a2a_errors:new(content_type_not_supported,
                                        <<"unsupported input media type: ", MT/binary>>,
                                        #{supported => InModes}))
    end.

media_type_accepted(MT, Modes) ->
    lists:member(<<"*/*">>, Modes) orelse lists:member(MT, Modes) orelse
        case binary:split(MT, <<"/">>) of
            [Type, _] -> lists:member(<<Type/binary, "/*">>, Modes);
            _ -> false
        end.

wait_settled(Pid, TaskId, Timeout) ->
    Ref = erlang:monitor(process, Pid),
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    wait_loop(TaskId, Ref, Deadline),
    erlang:demonitor(Ref, [flush]),
    beamai_a2a_task:unsubscribe(Pid),
    flush_events(TaskId).

wait_loop(TaskId, Ref, Deadline) ->
    Left = max(0, Deadline - erlang:monotonic_time(millisecond)),
    receive
        {a2a_task_event, TaskId, status_update, _Ev, State} ->
            case beamai_a2a_types:is_terminal_state(State) orelse
                 beamai_a2a_types:is_interrupted_state(State) of
                true -> ok;
                false -> wait_loop(TaskId, Ref, Deadline)
            end;
        {a2a_task_event, TaskId, _, _, _} ->
            wait_loop(TaskId, Ref, Deadline);
        {'DOWN', Ref, process, _, _} ->
            ok
    after Left ->
        ok
    end.

task_result(Pid, HistLen) ->
    case beamai_a2a_task:get(Pid) of
        {ok, Snap} ->
            Task = beamai_a2a_convert:encode_task(Snap, #{history_length => HistLen}),
            {ok, beamai_a2a_convert:send_message_response(task, Task)};
        {error, _} ->
            throw(beamai_a2a_errors:new(internal_error, <<"task disappeared">>))
    end.

%%====================================================================
%% GetTask / ListTasks / CancelTask / SubscribeToTask
%%====================================================================

get_task(P, #{server := Server} = Ctx) ->
    TaskId = req_string(P, <<"id">>),
    HistLen = opt_nonneg_int(P, <<"historyLength">>),
    Pid = lookup(Server, TaskId, scope(Ctx, tenant(P))),
    {ok, beamai_a2a_convert:encode_task(snapshot(Pid, TaskId), #{history_length => HistLen})}.

list_tasks(P, #{server := Server} = Ctx) ->
    PageSize = case opt_int(P, <<"pageSize">>) of
        undefined -> ?DEFAULT_PAGE_SIZE;
        N when N >= 1, N =< ?MAX_PAGE_SIZE -> N;
        _ -> throw(beamai_a2a_errors:new(invalid_params, <<"pageSize must be between 1 and 100">>))
    end,
    StatusFilter = case maps:get(<<"status">>, P, undefined) of
        undefined -> any;
        <<"TASK_STATE_UNSPECIFIED">> -> any;
        <<>> -> any;
        S ->
            case beamai_a2a_types:binary_to_task_state(S) of
                undefined -> throw(beamai_a2a_errors:new(invalid_params, <<"invalid status">>));
                St -> St
            end
    end,
    After = case maps:get(<<"statusTimestampAfter">>, P, undefined) of
        undefined -> undefined;
        TsBin ->
            case beamai_a2a_types:iso8601_to_timestamp(TsBin) of
                {ok, Ms} -> Ms;
                {error, _} ->
                    throw(beamai_a2a_errors:new(invalid_params,
                                                <<"statusTimestampAfter must be an ISO 8601 timestamp">>))
            end
    end,
    CtxFilter = case maps:get(<<"contextId">>, P, undefined) of
        C when is_binary(C), C =/= <<>> -> C;
        _ -> any
    end,
    HistLen = opt_nonneg_int(P, <<"historyLength">>),
    IncludeArtifacts = case beamai_a2a_convert:decode_bool(maps:get(<<"includeArtifacts">>, P, false)) of
        {ok, B} -> B;
        error -> throw(beamai_a2a_errors:new(invalid_params, <<"includeArtifacts must be a boolean">>))
    end,
    Offset = case decode_page_token(maps:get(<<"pageToken">>, P, undefined)) of
        {ok, O} -> O;
        error -> throw(beamai_a2a_errors:new(invalid_params, <<"invalid pageToken">>))
    end,
    Snaps = [Snap || {_Id, Pid} <- beamai_a2a_server:list(Server, scope(Ctx, tenant(P))),
                     {ok, Snap} <- [beamai_a2a_task:get(Pid)],
                     matches(Snap, CtxFilter, StatusFilter, After)],
    Sorted = lists:sort(fun(A, B) ->
        {maps:get(status_timestamp, A), maps:get(id, A)} >=
            {maps:get(status_timestamp, B), maps:get(id, B)}
    end, Snaps),
    Total = length(Sorted),
    Page = lists:sublist(Sorted, Offset + 1, PageSize),
    Next = case Offset + PageSize < Total of
        true -> encode_page_token(Offset + PageSize);
        false -> <<>>
    end,
    Opts = #{history_length => HistLen, include_artifacts => IncludeArtifacts},
    {ok, #{
        <<"tasks">> => [beamai_a2a_convert:encode_task(S, Opts) || S <- Page],
        <<"nextPageToken">> => Next,
        <<"pageSize">> => PageSize,
        <<"totalSize">> => Total
    }}.

matches(Snap, CtxFilter, StatusFilter, After) ->
    (CtxFilter =:= any orelse maps:get(context_id, Snap) =:= CtxFilter) andalso
    (StatusFilter =:= any orelse maps:get(state, Snap) =:= StatusFilter) andalso
    (After =:= undefined orelse maps:get(status_timestamp, Snap) >= After).

cancel_task(P, #{server := Server} = Ctx) ->
    TaskId = req_string(P, <<"id">>),
    Pid = lookup(Server, TaskId, scope(Ctx, tenant(P))),
    case beamai_a2a_task:cancel(Pid) of
        ok ->
            {ok, beamai_a2a_convert:encode_task(snapshot(Pid, TaskId))};
        {error, not_cancelable} ->
            #{state := State} = snapshot(Pid, TaskId),
            throw(beamai_a2a_errors:new(task_not_cancelable, <<"task cannot be canceled">>,
                                        #{taskId => TaskId,
                                          state => beamai_a2a_types:task_state_to_binary(State)}));
        {error, task_not_found} ->
            throw(task_not_found(TaskId))
    end.

subscribe_to_task(P, #{server := Server} = Ctx) ->
    TaskId = req_string(P, <<"id">>),
    Pid = lookup(Server, TaskId, scope(Ctx, tenant(P))),
    Snap = subscribe(Pid),
    case beamai_a2a_types:is_terminal_state(maps:get(state, Snap)) of
        true ->
            beamai_a2a_task:unsubscribe(Pid),
            flush_events(TaskId),
            throw(beamai_a2a_errors:new(unsupported_operation,
                                        <<"cannot subscribe to a task in a terminal state">>,
                                        #{taskId => TaskId}));
        false ->
            First = beamai_a2a_convert:stream_response(task, beamai_a2a_convert:encode_task(Snap)),
            {stream, new_stream(Pid, TaskId, subscribe, [First])}
    end.

%%====================================================================
%% 推送配置
%%====================================================================

create_push_config(P, #{server := Server} = Ctx) ->
    require_capability(push_notifications, Ctx),
    TaskId = req_string(P, <<"taskId">>),
    _ = lookup(Server, TaskId, scope(Ctx, tenant(P))),
    Cfg = case beamai_a2a_convert:decode_push_config(P) of
        {ok, C} -> C;
        {error, {invalid_params, D}} -> throw(beamai_a2a_errors:new(invalid_params, D))
    end,
    {ok, beamai_a2a_convert:encode_push_config(do_create_push(TaskId, Cfg, Ctx))}.

do_create_push(TaskId, Cfg, #{config := Config} = Ctx) ->
    require_capability(push_notifications, Ctx),
    Opts = #{max_configs => maps:get(max_push_configs, Config),
             allow_private => maps:get(allow_private_webhooks, Config)},
    case beamai_a2a_push:create(TaskId, Cfg, Opts) of
        {ok, Created} ->
            Created;
        {error, {invalid_webhook_url, Why}} ->
            throw(beamai_a2a_errors:new(invalid_params, <<"invalid webhook url: ", Why/binary>>));
        {error, too_many_configs} ->
            throw(beamai_a2a_errors:new(invalid_params,
                                        <<"too many push notification configs for this task">>));
        {error, Reason} ->
            throw(beamai_a2a_errors:new(internal_error, <<"failed to store push config">>,
                                        #{reason => Reason}))
    end.

get_push_config(P, #{server := Server} = Ctx) ->
    require_capability(push_notifications, Ctx),
    TaskId = req_string(P, <<"taskId">>),
    Id = req_string(P, <<"id">>),
    _ = lookup(Server, TaskId, scope(Ctx, tenant(P))),
    case beamai_a2a_push:get(TaskId, Id) of
        {ok, Cfg} -> {ok, beamai_a2a_convert:encode_push_config(Cfg)};
        {error, not_found} ->
            throw(beamai_a2a_errors:new(task_not_found, <<"push notification config not found">>,
                                        #{taskId => TaskId, id => Id}))
    end.

list_push_configs(P, #{server := Server} = Ctx) ->
    require_capability(push_notifications, Ctx),
    TaskId = req_string(P, <<"taskId">>),
    _ = lookup(Server, TaskId, scope(Ctx, tenant(P))),
    case beamai_a2a_push:list(TaskId, opt_int(P, <<"pageSize">>),
                              maps:get(<<"pageToken">>, P, undefined)) of
        {ok, Cfgs, Next} ->
            {ok, #{<<"configs">> => [beamai_a2a_convert:encode_push_config(C) || C <- Cfgs],
                   <<"nextPageToken">> => Next}};
        {error, invalid_page_token} ->
            throw(beamai_a2a_errors:new(invalid_params, <<"invalid pageToken">>))
    end.

delete_push_config(P, #{server := Server} = Ctx) ->
    require_capability(push_notifications, Ctx),
    TaskId = req_string(P, <<"taskId">>),
    Id = req_string(P, <<"id">>),
    _ = lookup(Server, TaskId, scope(Ctx, tenant(P))),
    ok = beamai_a2a_push:delete(TaskId, Id),
    {ok, #{}}.

%%====================================================================
%% GetExtendedAgentCard
%%====================================================================

get_extended_agent_card(#{config := Config} = Ctx) ->
    case maps:get(extended_agent_card, maps:get(capabilities, Config), false) of
        false ->
            throw(beamai_a2a_errors:new(unsupported_operation,
                                        <<"extended agent card is not supported">>));
        true ->
            maps:get(authenticated, Ctx, false) orelse
                throw(beamai_a2a_errors:new(unauthenticated,
                                            <<"extended agent card requires authentication">>)),
            case maps:get(extended_card, Config, undefined) of
                undefined ->
                    throw(beamai_a2a_errors:new(extended_agent_card_not_configured,
                                                <<"extended agent card is not configured">>));
                Card ->
                    {ok, Card}
            end
    end.

%%====================================================================
%% 内部
%%====================================================================

require_capability(Cap, #{config := Config}) ->
    case maps:get(Cap, maps:get(capabilities, Config), false) of
        true -> ok;
        false when Cap =:= push_notifications ->
            throw(beamai_a2a_errors:new(push_notification_not_supported,
                                        <<"push notifications are not supported">>));
        false ->
            throw(beamai_a2a_errors:new(unsupported_operation,
                                        <<"streaming is not supported">>))
    end.

scope(Ctx, Tenant) ->
    #{owner => maps:get(owner, Ctx, <<"anonymous">>), tenant => Tenant}.

tenant(P) ->
    case maps:get(<<"tenant">>, P, undefined) of
        T when is_binary(T), T =/= <<>> -> T;
        _ -> undefined
    end.

lookup(Server, TaskId, Scope) ->
    case beamai_a2a_server:lookup(Server, TaskId, Scope) of
        {ok, Pid} -> Pid;
        {error, not_found} -> throw(task_not_found(TaskId))
    end.

snapshot(Pid, TaskId) ->
    case beamai_a2a_task:get(Pid) of
        {ok, Snap} -> Snap;
        {error, _} -> throw(task_not_found(TaskId))
    end.

subscribe(Pid) ->
    case beamai_a2a_task:subscribe(Pid) of
        {ok, Snap} -> Snap;
        {error, _} -> throw(beamai_a2a_errors:new(task_not_found, <<"Task not found">>))
    end.

task_not_found(TaskId) ->
    beamai_a2a_errors:new(task_not_found, <<"Task not found">>, #{taskId => TaskId}).

new_stream(Pid, TaskId, Mode, Queue) ->
    #{task => Pid, task_id => TaskId, mode => Mode, queue => Queue,
      closing => false, monitor => erlang:monitor(process, Pid)}.

ends_stream(send, State) ->
    beamai_a2a_types:is_terminal_state(State) orelse beamai_a2a_types:is_interrupted_state(State);
ends_stream(subscribe, State) ->
    beamai_a2a_types:is_terminal_state(State).

flush_events(TaskId) ->
    receive
        {a2a_task_event, TaskId, _, _, _} -> flush_events(TaskId)
    after 0 ->
        ok
    end.

req_string(P, Key) ->
    case maps:get(Key, P, undefined) of
        V when is_binary(V), V =/= <<>> -> V;
        _ -> throw(beamai_a2a_errors:new(invalid_params,
                                         <<Key/binary, " is required and must be a non-empty string">>))
    end.

opt_int(P, Key) ->
    case maps:get(Key, P, undefined) of
        undefined -> undefined;
        null -> undefined;
        V ->
            case beamai_a2a_convert:decode_int(V) of
                {ok, N} -> N;
                error -> throw(beamai_a2a_errors:new(invalid_params, <<Key/binary, " must be an integer">>))
            end
    end.

opt_nonneg_int(P, Key) ->
    case opt_int(P, Key) of
        N when is_integer(N), N < 0 ->
            throw(beamai_a2a_errors:new(invalid_params, <<Key/binary, " must not be negative">>));
        Other -> Other
    end.

encode_page_token(N) ->
    base64:encode(<<"o:", (integer_to_binary(N))/binary>>, #{mode => urlsafe, padding => false}).

decode_page_token(undefined) -> {ok, 0};
decode_page_token(<<>>) -> {ok, 0};
decode_page_token(Token) when is_binary(Token) ->
    try base64:decode(Token, #{mode => urlsafe, padding => false}) of
        <<"o:", N/binary>> ->
            case binary_to_integer(N) of
                I when I >= 0 -> {ok, I};
                _ -> error
            end;
        _ -> error
    catch _:_ -> error
    end;
decode_page_token(_) -> error.
