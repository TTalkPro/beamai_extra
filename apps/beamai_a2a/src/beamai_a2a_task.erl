%%%-------------------------------------------------------------------
%%% @doc A2A 1.0 任务进程
%%%
%%% 每个任务一个 gen_server，持有：
%%% - 状态（atom）、状态消息、状态时间；
%%% - history：Message 列表（用户消息 + 带消息的状态更新），按时间序输出；
%%% - artifacts：按 artifactId 归并，支持 append / lastChunk 分块；
%%% - 订阅者：每次状态 / 产物变化都按发生顺序发给订阅者，并交给推送模块；
%%% - 执行器进程：由 {@link run/2} 起，任务进程监控它；取消时杀掉，
%%%   崩溃且任务未到终态时置 FAILED。
%%%
%%% == 状态机 ==
%%%
%%% ```
%%% SUBMITTED ─┬─> WORKING ─┬─> COMPLETED / FAILED / CANCELED / REJECTED（终态）
%%%            │            ├─> INPUT_REQUIRED / AUTH_REQUIRED（中断态）─> WORKING …
%%%            └────────────┴─> 任何非 SUBMITTED 状态
%%% '''
%%% 终态之后不再接受任何变化；WORKING → WORKING 允许（进度消息）。
%%%
%%% == 订阅事件 ==
%%%
%%% 订阅者收到：
%%% ```
%%% {a2a_task_event, TaskId, status_update | artifact_update,
%%%  EventJson, CurrentState}
%%% '''
%%% EventJson 是 TaskStatusUpdateEvent / TaskArtifactUpdateEvent（未包 StreamResponse）。
%%%
%%% == 执行器辅助 ==
%%%
%%% 执行器里直接调用：`working/1,2'、`complete/2'、`fail/2'、`request_input/2'、
%%% `request_auth/2'、`reject/2'、`add_artifact/2'、`append_artifact/4'。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_task).

-behaviour(gen_server).

-compile({no_auto_import, [get/1]}).

-export([
    start_link/1,
    start/1,
    stop/1,

    %% 查询
    get/1,
    get_id/1,

    %% 订阅
    subscribe/1,
    unsubscribe/1,

    %% 状态与内容
    set_status/3,
    add_message/2,
    add_artifact/2,
    append_artifact/4,
    cancel/1,
    run/2,

    %% 执行器辅助
    working/1,
    working/2,
    complete/2,
    fail/2,
    request_input/2,
    request_auth/2,
    reject/2
]).

-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2, code_change/3]).

-define(CALL_TIMEOUT, 10000).

-record(st, {
    id :: binary(),
    context_id :: binary(),
    owner :: binary(),
    tenant :: binary() | undefined,
    state = submitted :: beamai_a2a_types:task_state(),
    status_message :: map() | undefined,
    status_ts :: integer(),
    history = [] :: [map()],                       %% newest-first
    artifacts = [] :: [{binary(), map()}],         %% newest-first，按 id 归并
    metadata = #{} :: map(),
    subscribers = #{} :: #{pid() => reference()},
    executor :: {pid(), reference()} | undefined,
    retention :: non_neg_integer() | infinity,
    created_at :: integer()
}).

%%====================================================================
%% 生命周期
%%====================================================================

%% @doc 启动任务进程
%%
%% Opts：
%% - `context_id'（必需）、`task_id'（缺省生成）、`owner'（缺省 anonymous）、
%%   `tenant'、`metadata'；
%% - `message'：首条用户消息（已校验的 JSON）；
%% - `retention'：到终态后保留多久（毫秒，缺省 infinity）。
-spec start_link(map()) -> {ok, pid()} | {error, term()}.
start_link(Opts) ->
    gen_server:start_link(?MODULE, Opts, []).

%% @doc 启动任务进程（不链接）
-spec start(map()) -> {ok, pid()} | {error, term()}.
start(Opts) ->
    gen_server:start(?MODULE, Opts, []).

%% @doc 停止任务进程
-spec stop(pid()) -> ok.
stop(Task) ->
    try gen_server:stop(Task, normal, ?CALL_TIMEOUT)
    catch exit:_ -> ok
    end.

%%====================================================================
%% 查询
%%====================================================================

%% @doc 任务快照（字段见 {@link beamai_a2a_convert}）
-spec get(pid()) -> {ok, map()} | {error, task_not_found}.
get(Task) ->
    call(Task, get).

%% @doc 任务 ID
-spec get_id(pid()) -> {ok, binary()} | {error, task_not_found}.
get_id(Task) ->
    call(Task, get_id).

%%====================================================================
%% 订阅
%%====================================================================

%% @doc 订阅调用者，原子地返回当前快照（订阅之后的变化一个不漏）
-spec subscribe(pid()) -> {ok, map()} | {error, task_not_found}.
subscribe(Task) ->
    call(Task, {subscribe, self()}).

%% @doc 退订调用者
-spec unsubscribe(pid()) -> ok.
unsubscribe(Task) ->
    _ = call(Task, {unsubscribe, self()}),
    ok.

%%====================================================================
%% 状态与内容
%%====================================================================

%% @doc 设置状态，可带一条 agent 消息（会进 history）
-spec set_status(pid(), beamai_a2a_types:task_state(), map() | iodata() | undefined) ->
    ok | {error, term()}.
set_status(Task, State, Message) ->
    call(Task, {set_status, State, Message}).

%% @doc 追加一条用户消息到 history
-spec add_message(pid(), map()) -> ok | {error, term()}.
add_message(Task, Message) ->
    call(Task, {add_message, Message}).

%% @doc 添加（或整体替换同 id 的）产物
%%
%% Artifact 可以是完整的 Artifact JSON，也可以是文本 / Part / Part 列表
%% （自动生成 artifactId）。
-spec add_artifact(pid(), term()) -> ok | {error, term()}.
add_artifact(Task, Artifact) ->
    append_artifact(Task, Artifact, false, true).

%% @doc 产物分块：Append = true 时把 parts 接到同 id 产物之后
-spec append_artifact(pid(), term(), boolean(), boolean()) -> ok | {error, term()}.
append_artifact(Task, Artifact, Append, LastChunk) ->
    call(Task, {artifact, normalize_artifact(Artifact), Append, LastChunk}).

%% @doc 取消任务（终态返回 {error, not_cancelable}）
-spec cancel(pid()) -> ok | {error, not_cancelable | task_not_found}.
cancel(Task) ->
    call(Task, cancel).

%% @doc 在独立进程里跑执行器函数（任务进程监控它）
-spec run(pid(), fun(() -> term())) -> ok | {error, term()}.
run(Task, Fun) when is_function(Fun, 0) ->
    call(Task, {run, Fun}).

%%====================================================================
%% 执行器辅助
%%====================================================================

%% @doc 置 WORKING
-spec working(pid()) -> ok | {error, term()}.
working(Task) -> set_status(Task, working, undefined).

%% @doc 置 WORKING 并带一条进度消息
-spec working(pid(), map() | iodata()) -> ok | {error, term()}.
working(Task, Message) -> set_status(Task, working, Message).

%% @doc 产出结果并置 COMPLETED
%%
%% Content：文本 / Part / Part 列表 / 完整 Artifact / undefined（只改状态）。
-spec complete(pid(), term()) -> ok | {error, term()}.
complete(Task, undefined) ->
    set_status(Task, completed, undefined);
complete(Task, Content) ->
    case add_artifact(Task, Content) of
        ok -> set_status(Task, completed, undefined);
        Error -> Error
    end.

%% @doc 置 FAILED（原因写进状态消息）
-spec fail(pid(), term()) -> ok | {error, term()}.
fail(Task, Reason) ->
    set_status(Task, failed, reason_text(Reason)).

%% @doc 置 INPUT_REQUIRED（问题写进状态消息）
-spec request_input(pid(), map() | iodata()) -> ok | {error, term()}.
request_input(Task, Question) ->
    set_status(Task, input_required, Question).

%% @doc 置 AUTH_REQUIRED（说明写进状态消息）
-spec request_auth(pid(), map() | iodata()) -> ok | {error, term()}.
request_auth(Task, Explanation) ->
    set_status(Task, auth_required, Explanation).

%% @doc 置 REJECTED
-spec reject(pid(), map() | iodata()) -> ok | {error, term()}.
reject(Task, Reason) ->
    set_status(Task, rejected, Reason).

%%====================================================================
%% gen_server
%%====================================================================

init(Opts) ->
    Now = beamai_a2a_types:now_ms(),
    St0 = #st{
        id = maps:get(task_id, Opts, beamai_id:gen_id(<<"task">>)),
        context_id = maps:get(context_id, Opts),
        owner = maps:get(owner, Opts, <<"anonymous">>),
        tenant = maps:get(tenant, Opts, undefined),
        metadata = maps:get(metadata, Opts, #{}),
        retention = maps:get(retention, Opts, infinity),
        status_ts = Now,
        created_at = Now
    },
    St = case maps:get(message, Opts, undefined) of
        undefined -> St0;
        Msg -> St0#st{history = [stamp(Msg, St0)]}
    end,
    {ok, St}.

handle_call(get, _From, St) ->
    {reply, {ok, snapshot(St)}, St};
handle_call(get_id, _From, St) ->
    {reply, {ok, St#st.id}, St};

handle_call({subscribe, Pid}, _From, #st{subscribers = Subs} = St) ->
    Subs1 = case maps:is_key(Pid, Subs) of
        true -> Subs;
        false -> Subs#{Pid => erlang:monitor(process, Pid)}
    end,
    {reply, {ok, snapshot(St)}, St#st{subscribers = Subs1}};
handle_call({unsubscribe, Pid}, _From, St) ->
    {reply, ok, drop_subscriber(Pid, St)};

handle_call({set_status, State, Message}, _From, St) ->
    case transition(State, St) of
        ok ->
            {reply, ok, apply_status(State, Message, St)};
        {error, _} = Error ->
            {reply, Error, St}
    end;

handle_call({add_message, Msg}, _From, #st{state = S} = St) ->
    case beamai_a2a_types:is_terminal_state(S) of
        true -> {reply, {error, terminal_state}, St};
        false -> {reply, ok, St#st{history = [stamp(Msg, St) | St#st.history]}}
    end;

handle_call({artifact, Art, Append, LastChunk}, _From, #st{state = S} = St) ->
    case beamai_a2a_types:is_terminal_state(S) of
        true ->
            {reply, {error, terminal_state}, St};
        false ->
            St1 = merge_artifact(Art, Append, St),
            Event = beamai_a2a_convert:artifact_update(#{
                task_id => St#st.id,
                context_id => St#st.context_id,
                artifact => Art,
                append => Append,
                last_chunk => LastChunk
            }),
            {reply, ok, broadcast(artifact_update, Event, St1)}
    end;

handle_call(cancel, _From, #st{state = S} = St) ->
    case beamai_a2a_types:is_terminal_state(S) of
        true ->
            {reply, {error, not_cancelable}, St};
        false ->
            St1 = kill_executor(St),
            {reply, ok, apply_status(canceled, undefined, St1)}
    end;

handle_call({run, Fun}, _From, #st{executor = undefined, state = S} = St) ->
    case beamai_a2a_types:is_terminal_state(S) of
        true ->
            {reply, {error, terminal_state}, St};
        false ->
            {Pid, Ref} = spawn_monitor(Fun),
            {reply, ok, St#st{executor = {Pid, Ref}}}
    end;
handle_call({run, _Fun}, _From, St) ->
    {reply, {error, executor_running}, St};

handle_call(_Req, _From, St) ->
    {reply, {error, unknown_request}, St}.

handle_cast(_Msg, St) ->
    {noreply, St}.

handle_info({'DOWN', Ref, process, _Pid, Reason}, #st{executor = {_, Ref}} = St) ->
    St1 = St#st{executor = undefined},
    case {Reason, beamai_a2a_types:is_terminal_state(St#st.state)} of
        {_, true} ->
            {noreply, St1};
        {normal, false} ->
            {noreply, St1};
        {killed, false} ->
            {noreply, St1};
        {_, false} ->
            Msg = <<"executor crashed: ", (beamai_a2a_utils:format_error(crash_reason(Reason)))/binary>>,
            {noreply, apply_status(failed, Msg, St1)}
    end;
handle_info({'DOWN', _Ref, process, Pid, _Reason}, St) ->
    {noreply, drop_subscriber(Pid, St)};
handle_info(retention_expired, St) ->
    {stop, normal, St};
handle_info(_Info, St) ->
    {noreply, St}.

terminate(_Reason, St) ->
    _ = kill_executor(St),
    ok.

code_change(_OldVsn, St, _Extra) ->
    {ok, St}.

%%====================================================================
%% 内部
%%====================================================================

call(Task, Req) ->
    try gen_server:call(Task, Req, ?CALL_TIMEOUT)
    catch
        exit:{noproc, _} -> {error, task_not_found};
        exit:{normal, _} -> {error, task_not_found};
        exit:{shutdown, _} -> {error, task_not_found}
    end.

transition(_New, #st{state = Cur}) when Cur =:= completed; Cur =:= failed;
                                         Cur =:= canceled; Cur =:= rejected ->
    {error, {invalid_transition, Cur}};
transition(submitted, #st{state = Cur}) when Cur =/= submitted ->
    {error, {invalid_transition, Cur}};
transition(New, _St) ->
    case lists:member(New, beamai_a2a_types:task_states()) of
        true -> ok;
        false -> {error, {invalid_state, New}}
    end.

apply_status(State, Message0, St) ->
    Now = beamai_a2a_types:now_ms(),
    Message = case Message0 of
        undefined -> undefined;
        _ -> stamp(agent_message(Message0), St)
    end,
    History = case Message of
        undefined -> St#st.history;
        _ -> [Message | St#st.history]
    end,
    St1 = St#st{state = State, status_message = Message, status_ts = Now, history = History},
    Event = beamai_a2a_convert:status_update(#{
        task_id => St#st.id,
        context_id => St#st.context_id,
        state => State,
        message => Message,
        timestamp => Now
    }),
    St2 = broadcast(status_update, Event, St1),
    maybe_schedule_retention(St2).

maybe_schedule_retention(#st{state = S, retention = R} = St) when is_integer(R) ->
    case beamai_a2a_types:is_terminal_state(S) of
        true -> erlang:send_after(R, self(), retention_expired), St;
        false -> St
    end;
maybe_schedule_retention(St) ->
    St.

broadcast(Kind, Event, #st{id = Id, state = State, subscribers = Subs} = St) ->
    maps:foreach(fun(Pid, _) -> Pid ! {a2a_task_event, Id, Kind, Event, State} end, Subs),
    _ = beamai_a2a_push:notify(Id, beamai_a2a_convert:stream_response(Kind, Event)),
    St.

drop_subscriber(Pid, #st{subscribers = Subs} = St) ->
    case maps:take(Pid, Subs) of
        {Ref, Subs1} ->
            erlang:demonitor(Ref, [flush]),
            St#st{subscribers = Subs1};
        error ->
            St
    end.

kill_executor(#st{executor = {Pid, Ref}} = St) ->
    erlang:demonitor(Ref, [flush]),
    exit(Pid, kill),
    St#st{executor = undefined};
kill_executor(St) ->
    St.

merge_artifact(#{<<"artifactId">> := Id} = Art, Append, #st{artifacts = Arts} = St) ->
    case lists:keyfind(Id, 1, Arts) of
        {Id, Old} when Append ->
            Parts = maps:get(<<"parts">>, Old, []) ++ maps:get(<<"parts">>, Art, []),
            Merged = maps:merge(Old, maps:remove(<<"parts">>, Art)),
            St#st{artifacts = lists:keyreplace(Id, 1, Arts, {Id, Merged#{<<"parts">> => Parts}})};
        {Id, _Old} ->
            St#st{artifacts = lists:keyreplace(Id, 1, Arts, {Id, Art})};
        false ->
            St#st{artifacts = [{Id, Art} | Arts]}
    end.

normalize_artifact(#{<<"artifactId">> := _, <<"parts">> := _} = Art) ->
    Art;
normalize_artifact(Content) ->
    beamai_a2a_convert:new_artifact(Content, #{}).

agent_message(#{<<"parts">> := _} = Msg) ->
    Defaults = #{
        <<"messageId">> => beamai_a2a_convert:generate_message_id(),
        <<"role">> => <<"ROLE_AGENT">>
    },
    maps:merge(Defaults, Msg);
agent_message(Text) ->
    beamai_a2a_convert:new_message(agent, beamai_a2a_convert:to_parts(Text)).

stamp(Msg, #st{id = Id, context_id = Ctx}) ->
    Msg#{<<"taskId">> => Id, <<"contextId">> => Ctx}.

snapshot(St) ->
    #{
        id => St#st.id,
        context_id => St#st.context_id,
        owner => St#st.owner,
        tenant => St#st.tenant,
        state => St#st.state,
        status_message => St#st.status_message,
        status_timestamp => St#st.status_ts,
        history => lists:reverse(St#st.history),
        artifacts => [A || {_, A} <- lists:reverse(St#st.artifacts)],
        metadata => St#st.metadata,
        created_at => St#st.created_at
    }.

reason_text(R) when is_binary(R) -> R;
reason_text(#{<<"parts">> := _} = Msg) -> Msg;
reason_text(R) -> beamai_a2a_utils:format_error(R).

crash_reason({Reason, Stack}) when is_list(Stack) -> Reason;
crash_reason(Reason) -> Reason.
