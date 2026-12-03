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
%%% 读操作（GetTask / ListTasks / 推送配置读）走存储；推进操作（续接、取消、
%%% 订阅）需要任务进程，进程已退休的按存储记录重建。
%%%
%%% == SendMessage 的三种结局 ==
%%%
%%% 新任务在阻塞 / 流式下以临时任务起跑（见 {@link beamai_a2a_task}）：
%%% - 执行器只回 Message → 结果是 `{"message": ...}'（流式：单个 message 事件后关流），
%%%   不留任务；
%%% - 任务被提交（执行器发了对外可见的事件，或阻塞等待超时）→ 结果是 `{"task": ...}'；
%%% - `returnImmediately'、带推送配置、续接已有任务 → 任务一开始就已提交。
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
    monitor := reference(),
    history_length := non_neg_integer() | undefined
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
stream_next(#{task_id := Id, mode := Mode, monitor := Ref, history_length := HL} = S, Timeout) ->
    receive
        {a2a_task_event, Id, task, Snap, _State} ->
            Task = beamai_a2a_convert:encode_task(Snap, #{history_length => HL}),
            {event, beamai_a2a_convert:stream_response(task, Task), S};
        {a2a_task_event, Id, message, Msg, _State} ->
            {event, beamai_a2a_convert:stream_response(message, Msg), S#{closing := true}};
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
    PushCfg = maps:get(push_config, Req),
    PushCfg =/= undefined andalso require_capability(push_notifications, Ctx),
    Waiting = Mode =:= streaming orelse not maps:get(return_immediately, Req),
    %% 只有等待方在场、且不需要立刻有任务 ID 时，新任务才以临时身份起跑
    Provisional = Waiting andalso PushCfg =:= undefined,
    {TaskPid, TaskId, ContextId, History} =
        case maps:get(<<"taskId">>, Msg, undefined) of
            undefined -> new_task(Server, Msg, Req, Scope, Provisional);
            Tid -> continue_task(Server, Tid, Msg, Scope)
        end,
    IsProvisional = Provisional andalso maps:get(<<"taskId">>, Msg, undefined) =:= undefined,
    case PushCfg of
        undefined -> ok;
        _ -> do_create_push(TaskId, TaskPid, PushCfg, Ctx)
    end,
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
            %% 临时任务的首个事件要等提交（task）或作答（message）；已提交的先发快照
            Queue = case IsProvisional of
                true -> [];
                false -> [beamai_a2a_convert:stream_response(
                            task, beamai_a2a_convert:encode_task(Snapshot, #{history_length => HistLen}))]
            end,
            {stream, new_stream(TaskPid, TaskId, send, Queue, HistLen)};
        blocking when Waiting ->
            case wait_settled(TaskPid, TaskId, maps:get(blocking_timeout, Config)) of
                {message, Reply} ->
                    {ok, beamai_a2a_convert:send_message_response(message, Reply)};
                settled ->
                    task_result(TaskPid, TaskId, HistLen, Config)
            end;
        blocking ->
            task_result(TaskPid, TaskId, HistLen, Config)
    end.

new_task(Server, Msg, Req, Scope, Provisional) ->
    ContextId = case maps:get(<<"contextId">>, Msg, undefined) of
        undefined -> beamai_id:gen_id(<<"ctx">>);
        C -> C
    end,
    Opts = #{
        context_id => ContextId,
        owner => maps:get(owner, Scope),
        tenant => maps:get(tenant, Scope),
        metadata => maps:get(metadata, Req),
        message => Msg,
        provisional => Provisional,
        waiter => self()
    },
    case beamai_a2a_server:new_task(Server, Opts) of
        {ok, TaskId, Pid} ->
            {Pid, TaskId, ContextId, [Msg#{<<"taskId">> => TaskId, <<"contextId">> => ContextId}]};
        {error, Reason} ->
            throw(beamai_a2a_errors:new(internal_error, <<"failed to create task">>,
                                        #{reason => Reason}))
    end.

continue_task(Server, TaskId, Msg, Scope) ->
    Pid = case beamai_a2a_server:activate(Server, TaskId, Scope) of
        {ok, P} -> P;
        {terminal, #{state := TermState}} -> throw(terminal_error(TaskId, TermState));
        {error, not_found} -> throw(task_not_found(TaskId))
    end,
    Snap = snapshot(Pid, TaskId),
    #{context_id := Ctx, state := State} = Snap,
    case maps:get(<<"contextId">>, Msg, Ctx) of
        Ctx -> ok;
        _ -> throw(beamai_a2a_errors:new(invalid_params,
                                         <<"message.contextId does not match the task's contextId">>))
    end,
    beamai_a2a_types:is_terminal_state(State) andalso throw(terminal_error(TaskId, State)),
    case beamai_a2a_task:add_message(Pid, Msg) of
        ok -> ok;
        {error, _} -> throw(task_not_found(TaskId))
    end,
    Stamped = Msg#{<<"taskId">> => TaskId, <<"contextId">> => Ctx},
    {Pid, TaskId, Ctx, maps:get(history, Snap) ++ [Stamped]}.

terminal_error(TaskId, State) ->
    beamai_a2a_errors:new(unsupported_operation, <<"task is in a terminal state">>,
                          #{taskId => TaskId, state => beamai_a2a_types:task_state_to_binary(State)}).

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
    Bad = [MT || #{<<"mediaType">> := MT} <- Parts, not media_type_accepted(MT, InModes)],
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

%% 等到终态 / 中断态 / 只回 Message；超时则把临时任务提交，返回当时的任务
wait_settled(Pid, TaskId, Timeout) ->
    Ref = erlang:monitor(process, Pid),
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    Result = wait_loop(TaskId, Ref, Deadline),
    erlang:demonitor(Ref, [flush]),
    case Result of
        timeout -> _ = beamai_a2a_task:commit(Pid);
        _ -> ok
    end,
    beamai_a2a_task:unsubscribe(Pid),
    flush_events(TaskId),
    case Result of
        {message, _} = M -> M;
        _ -> settled
    end.

wait_loop(TaskId, Ref, Deadline) ->
    Left = max(0, Deadline - erlang:monotonic_time(millisecond)),
    receive
        {a2a_task_event, TaskId, message, Msg, _} ->
            {message, Msg};
        {a2a_task_event, TaskId, status_update, _Ev, State} ->
            case beamai_a2a_types:is_terminal_state(State) orelse
                 beamai_a2a_types:is_interrupted_state(State) of
                true -> settled;
                false -> wait_loop(TaskId, Ref, Deadline)
            end;
        {a2a_task_event, TaskId, _, _, _} ->
            wait_loop(TaskId, Ref, Deadline);
        {'DOWN', Ref, process, _, _} ->
            settled
    after Left ->
        timeout
    end.

task_result(Pid, TaskId, HistLen, Config) ->
    Snap = case beamai_a2a_task:get(Pid) of
        {ok, S} -> S;
        {error, _} ->
            %% 进程刚退休：退回存储里的记录
            case beamai_a2a_store:get_task(maps:get(store, Config), TaskId) of
                {ok, Rec} -> Rec;
                {error, _} -> throw(beamai_a2a_errors:new(internal_error, <<"task disappeared">>))
            end
    end,
    Task = beamai_a2a_convert:encode_task(Snap, #{history_length => HistLen}),
    {ok, beamai_a2a_convert:send_message_response(task, Task)}.

%%====================================================================
%% GetTask / ListTasks / CancelTask / SubscribeToTask
%%====================================================================

get_task(P, #{server := Server} = Ctx) ->
    TaskId = req_string(P, <<"id">>),
    HistLen = opt_nonneg_int(P, <<"historyLength">>),
    Rec = case beamai_a2a_server:lookup(Server, TaskId, scope(Ctx, tenant(P))) of
        {live, Pid} ->
            case beamai_a2a_task:get(Pid) of
                {ok, Snap} -> Snap;
                {error, _} -> stored(Server, TaskId, Ctx, P)
            end;
        {stored, #{state := S} = R} when S =:= submitted; S =:= working ->
            %% 执行器已随旧进程丢失：重建一次，让它落到 FAILED
            case beamai_a2a_server:activate(Server, TaskId, scope(Ctx, tenant(P))) of
                {ok, Pid} -> snapshot(Pid, TaskId);
                _ -> R
            end;
        {stored, R} -> R;
        {error, not_found} -> throw(task_not_found(TaskId))
    end,
    {ok, beamai_a2a_convert:encode_task(Rec, #{history_length => HistLen})}.

stored(Server, TaskId, Ctx, P) ->
    case beamai_a2a_server:lookup(Server, TaskId, scope(Ctx, tenant(P))) of
        {stored, R} -> R;
        {live, Pid} -> snapshot(Pid, TaskId);
        {error, not_found} -> throw(task_not_found(TaskId))
    end.

list_tasks(P, #{config := Config} = Ctx) ->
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
    #{owner := Owner, tenant := Tenant} = scope(Ctx, tenant(P)),
    Query = #{owner => Owner, tenant => Tenant, context_id => CtxFilter, state => StatusFilter,
              since => After, offset => Offset, limit => PageSize},
    {ok, Page, Total} = beamai_a2a_store:list_tasks(maps:get(store, Config), Query),
    Next = case Offset + PageSize < Total of
        true -> encode_page_token(Offset + PageSize);
        false -> <<>>
    end,
    Opts = #{history_length => HistLen, include_artifacts => IncludeArtifacts},
    {ok, #{
        <<"tasks">> => [beamai_a2a_convert:encode_task(R, Opts) || R <- Page],
        <<"nextPageToken">> => Next,
        <<"pageSize">> => PageSize,
        <<"totalSize">> => Total
    }}.

cancel_task(P, #{server := Server} = Ctx) ->
    TaskId = req_string(P, <<"id">>),
    case beamai_a2a_server:activate(Server, TaskId, scope(Ctx, tenant(P))) of
        {ok, Pid} ->
            case beamai_a2a_task:cancel(Pid) of
                ok ->
                    {ok, beamai_a2a_convert:encode_task(snapshot(Pid, TaskId))};
                {error, not_cancelable} ->
                    #{state := State} = snapshot(Pid, TaskId),
                    throw(not_cancelable(TaskId, State));
                {error, task_not_found} ->
                    throw(task_not_found(TaskId))
            end;
        {terminal, #{state := State}} ->
            throw(not_cancelable(TaskId, State));
        {error, not_found} ->
            throw(task_not_found(TaskId))
    end.

not_cancelable(TaskId, State) ->
    beamai_a2a_errors:new(task_not_cancelable, <<"task cannot be canceled">>,
                          #{taskId => TaskId, state => beamai_a2a_types:task_state_to_binary(State)}).

subscribe_to_task(P, #{server := Server} = Ctx) ->
    TaskId = req_string(P, <<"id">>),
    NoTerminal = fun() ->
        throw(beamai_a2a_errors:new(unsupported_operation,
                                    <<"cannot subscribe to a task in a terminal state">>,
                                    #{taskId => TaskId}))
    end,
    Pid = case beamai_a2a_server:activate(Server, TaskId, scope(Ctx, tenant(P))) of
        {ok, Pd} -> Pd;
        {terminal, _} -> NoTerminal();
        {error, not_found} -> throw(task_not_found(TaskId))
    end,
    Snap = subscribe(Pid),
    case beamai_a2a_types:is_terminal_state(maps:get(state, Snap)) of
        true ->
            beamai_a2a_task:unsubscribe(Pid),
            flush_events(TaskId),
            NoTerminal();
        false ->
            First = beamai_a2a_convert:stream_response(task, beamai_a2a_convert:encode_task(Snap)),
            {stream, new_stream(Pid, TaskId, subscribe, [First], undefined)}
    end.

%%====================================================================
%% 推送配置（存在任务存储里）
%%====================================================================

create_push_config(P, #{server := Server} = Ctx) ->
    require_capability(push_notifications, Ctx),
    TaskId = req_string(P, <<"taskId">>),
    _ = lookup_any(Server, TaskId, Ctx, P),
    Cfg = case beamai_a2a_convert:decode_push_config(P) of
        {ok, C} -> C;
        {error, {invalid_params, D}} -> throw(beamai_a2a_errors:new(invalid_params, D))
    end,
    Live = case beamai_a2a_server:live_pid(Server, TaskId) of
        {ok, Pid} -> Pid;
        error -> undefined
    end,
    {ok, beamai_a2a_convert:encode_push_config(do_create_push(TaskId, Live, Cfg, Ctx))}.

do_create_push(TaskId, LivePid, Cfg0, #{config := Config}) ->
    Store = maps:get(store, Config),
    case beamai_a2a_push:check_url(maps:get(<<"url">>, Cfg0), maps:get(allow_private_webhooks, Config)) of
        ok -> ok;
        {error, {invalid_webhook_url, Why}} ->
            throw(beamai_a2a_errors:new(invalid_params, <<"invalid webhook url: ", Why/binary>>))
    end,
    Id = case maps:get(<<"id">>, Cfg0, undefined) of
        undefined -> beamai_id:gen_id(<<"push">>);
        Given -> Given
    end,
    {ok, Existing} = beamai_a2a_store:list_push_configs(Store, TaskId),
    Replacing = lists:any(fun(#{<<"id">> := I}) -> I =:= Id end, Existing),
    (Replacing orelse length(Existing) < maps:get(max_push_configs, Config)) orelse
        throw(beamai_a2a_errors:new(invalid_params,
                                    <<"too many push notification configs for this task">>)),
    Cfg = (maps:remove(<<"tenant">>, Cfg0))#{<<"id">> => Id, <<"taskId">> => TaskId},
    case beamai_a2a_store:put_push_config(Store, TaskId, Cfg) of
        ok -> ok;
        {error, Reason} ->
            throw(beamai_a2a_errors:new(internal_error, <<"failed to store push config">>,
                                        #{reason => Reason}))
    end,
    is_pid(LivePid) andalso beamai_a2a_task:refresh_push_configs(LivePid),
    Cfg.

get_push_config(P, #{server := Server, config := Config} = Ctx) ->
    require_capability(push_notifications, Ctx),
    TaskId = req_string(P, <<"taskId">>),
    Id = req_string(P, <<"id">>),
    _ = lookup_any(Server, TaskId, Ctx, P),
    case beamai_a2a_store:get_push_config(maps:get(store, Config), TaskId, Id) of
        {ok, Cfg} -> {ok, beamai_a2a_convert:encode_push_config(Cfg)};
        {error, not_found} ->
            throw(beamai_a2a_errors:new(task_not_found, <<"push notification config not found">>,
                                        #{taskId => TaskId, id => Id}))
    end.

list_push_configs(P, #{server := Server, config := Config} = Ctx) ->
    require_capability(push_notifications, Ctx),
    TaskId = req_string(P, <<"taskId">>),
    _ = lookup_any(Server, TaskId, Ctx, P),
    PageSize = case opt_int(P, <<"pageSize">>) of
        N when is_integer(N), N > 0 -> min(N, ?MAX_PAGE_SIZE);
        _ -> ?MAX_PAGE_SIZE
    end,
    Offset = case decode_page_token(maps:get(<<"pageToken">>, P, undefined)) of
        {ok, O} -> O;
        error -> throw(beamai_a2a_errors:new(invalid_params, <<"invalid pageToken">>))
    end,
    {ok, All} = beamai_a2a_store:list_push_configs(maps:get(store, Config), TaskId),
    Page = lists:sublist(All, Offset + 1, PageSize),
    Next = case Offset + PageSize < length(All) of
        true -> encode_page_token(Offset + PageSize);
        false -> <<>>
    end,
    {ok, #{<<"configs">> => [beamai_a2a_convert:encode_push_config(C) || C <- Page],
           <<"nextPageToken">> => Next}}.

delete_push_config(P, #{server := Server, config := Config} = Ctx) ->
    require_capability(push_notifications, Ctx),
    TaskId = req_string(P, <<"taskId">>),
    Id = req_string(P, <<"id">>),
    _ = lookup_any(Server, TaskId, Ctx, P),
    ok = beamai_a2a_store:delete_push_config(maps:get(store, Config), TaskId, Id),
    case beamai_a2a_server:live_pid(Server, TaskId) of
        {ok, Pid} -> beamai_a2a_task:refresh_push_configs(Pid);
        error -> ok
    end,
    {ok, #{}}.

lookup_any(Server, TaskId, Ctx, P) ->
    case beamai_a2a_server:lookup(Server, TaskId, scope(Ctx, tenant(P))) of
        {error, not_found} -> throw(task_not_found(TaskId));
        Found -> Found
    end.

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

new_stream(Pid, TaskId, Mode, Queue, HistLen) ->
    #{task => Pid, task_id => TaskId, mode => Mode, queue => Queue, closing => false,
      monitor => erlang:monitor(process, Pid), history_length => HistLen}.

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
