%%%-------------------------------------------------------------------
%%% @doc A2A 1.0 任务进程
%%%
%%% 每个"活着的"任务一个 gen_server：持有状态、history、产物、订阅者与
%%% 执行器进程。任务的权威记录在存储里（{@link beamai_a2a_store}）——
%%% 每次变化都整条写穿；进程只是运行时的载体，可以退休、可以从记录重建。
%%%
%%% == 生命周期 ==
%%%
%%% ```
%%% 临时（provisional）──提交──> 已提交 ──退休──> 只在存储里 ──重建──> 已提交 …
%%%        │
%%%        └─ 执行器只回 Message ──> 进程结束，不留任何记录
%%% '''
%%%
%%% - **临时阶段**：新任务在阻塞 / 流式发送下先以临时身份运行——不登记到 server、
%%%   不写存储、不对外发事件。期间不带消息的非终态状态变化（如 WORKING）静默吸收；
%%%   任何对外可见的动作（带消息的状态、中断态 / 终态、产物、显式 {@link commit/1}、
%%%   执行器正常结束）都会先触发**提交**：登记、写存储、向订阅者发 `task' 事件，
%%%   之后照常发事件。执行器在临时阶段调用 {@link reply_message/2}，则只向订阅者发一个
%%%   `message' 事件，进程随即结束。等待方（发起请求的进程）退出时，临时任务连同执行器
%%%   一起结束（再也没人能引用它）。
%%% - **退休**：到终态后 `retention' 毫秒、或停在中断态且无订阅者无执行器
%%%   `idle_timeout' 毫秒后，进程正常退出；记录留在存储里。
%%% - **重建**：`restore' 选项从存储记录起进程。记录若停在 SUBMITTED / WORKING
%%%   （执行器随上一个进程丢了），重建时置 FAILED。
%%%
%%% == 状态机 ==
%%%
%%% 终态（COMPLETED / FAILED / CANCELED / REJECTED）之后不再接受任何变化；
%%% 任何非终态都不能回到 SUBMITTED；WORKING → WORKING 允许（进度消息）。
%%%
%%% == 订阅事件 ==
%%%
%%% ```
%%% {a2a_task_event, TaskId, Kind, Payload, CurrentState}
%%% '''
%%% | Kind | Payload |
%%% |---|---|
%%% | `task' | 任务快照（内部 map，提交时发一次） |
%%% | `message' | Message JSON（只回 Message，之后进程结束） |
%%% | `status_update' | TaskStatusUpdateEvent JSON |
%%% | `artifact_update' | TaskArtifactUpdateEvent JSON |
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
    commit/1,
    reply_message/2,
    refresh_push_configs/1,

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
    created_at :: integer(),
    subscribers = #{} :: #{pid() => reference()},
    executor :: {pid(), reference()} | undefined,
    store :: beamai_a2a_store:handle() | undefined,
    server :: pid() | atom() | undefined,
    provisional = false :: boolean(),
    waiter :: {pid(), reference()} | undefined,
    push_configs = [] :: [map()],
    retention :: non_neg_integer() | infinity,
    idle_timeout :: non_neg_integer() | infinity,
    retire_ref :: reference() | undefined
}).

%%====================================================================
%% 生命周期
%%====================================================================

%% @doc 启动任务进程
%%
%% Opts：
%% - 新任务：`context_id'（必需）、`task_id'（缺省生成）、`owner'、`tenant'、
%%   `metadata'、`message'（首条用户消息）；
%% - 重建：`restore => Record'（存储里的任务记录）；
%% - `store'：存储句柄（不给则不持久化，便于单测）；
%% - `server'：提交时向它登记；
%% - `provisional' + `waiter'：以临时身份起，waiter 是等待结果的进程；
%% - `retention'、`idle_timeout'：退休时机（毫秒，缺省 infinity）。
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

%% @doc 任务快照（字段同存储记录，另有 `provisional'）
-spec get(pid()) -> {ok, map()} | {error, task_not_found}.
get(Task) -> call(Task, get).

%% @doc 任务 ID
-spec get_id(pid()) -> {ok, binary()} | {error, task_not_found}.
get_id(Task) -> call(Task, get_id).

%%====================================================================
%% 订阅
%%====================================================================

%% @doc 订阅调用者，原子地返回当前快照（之后的变化一个不漏）
-spec subscribe(pid()) -> {ok, map()} | {error, task_not_found}.
subscribe(Task) -> call(Task, {subscribe, self()}).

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

%% @doc 添加（或整体替换同 id 的）产物；可传文本 / Part / Part 列表（自动生成 artifactId）
-spec add_artifact(pid(), term()) -> ok | {error, term()}.
add_artifact(Task, Artifact) ->
    append_artifact(Task, Artifact, false, true).

%% @doc 产物分块：Append = true 时把 parts 接到同 id 产物之后
-spec append_artifact(pid(), term(), boolean(), boolean()) -> ok | {error, term()}.
append_artifact(Task, Artifact, Append, LastChunk) ->
    call(Task, {artifact, normalize_artifact(Artifact), Append, LastChunk}).

%% @doc 取消任务（终态返回 {error, not_cancelable}）
-spec cancel(pid()) -> ok | {error, not_cancelable | task_not_found}.
cancel(Task) -> call(Task, cancel).

%% @doc 在独立进程里跑执行器函数（任务进程监控它）
-spec run(pid(), fun(() -> term())) -> ok | {error, term()}.
run(Task, Fun) when is_function(Fun, 0) ->
    call(Task, {run, Fun}).

%% @doc 提交临时任务（已提交时什么也不做），返回快照
-spec commit(pid()) -> {ok, map()} | {error, term()}.
commit(Task) -> call(Task, commit).

%% @doc 执行器以一条 Message 作答
%%
%% 临时阶段：向订阅者发 `message' 事件，任务进程结束，不留记录；
%% 已提交：等同于以该消息置 COMPLETED。
-spec reply_message(pid(), map() | iodata()) -> ok | {error, term()}.
reply_message(Task, Message) ->
    call(Task, {reply_message, Message}).

%% @doc 推送配置有变（操作层写完存储后调用），任务进程重读
-spec refresh_push_configs(pid()) -> ok.
refresh_push_configs(Task) ->
    gen_server:cast(Task, refresh_push_configs).

%%====================================================================
%% 执行器辅助
%%====================================================================

-spec working(pid()) -> ok | {error, term()}.
working(Task) -> set_status(Task, working, undefined).

-spec working(pid(), map() | iodata()) -> ok | {error, term()}.
working(Task, Message) -> set_status(Task, working, Message).

%% @doc 产出结果并置 COMPLETED（Content 为 undefined 时只改状态）
-spec complete(pid(), term()) -> ok | {error, term()}.
complete(Task, undefined) ->
    set_status(Task, completed, undefined);
complete(Task, Content) ->
    case add_artifact(Task, Content) of
        ok -> set_status(Task, completed, undefined);
        Error -> Error
    end.

-spec fail(pid(), term()) -> ok | {error, term()}.
fail(Task, Reason) -> set_status(Task, failed, reason_text(Reason)).

-spec request_input(pid(), map() | iodata()) -> ok | {error, term()}.
request_input(Task, Question) -> set_status(Task, input_required, Question).

-spec request_auth(pid(), map() | iodata()) -> ok | {error, term()}.
request_auth(Task, Explanation) -> set_status(Task, auth_required, Explanation).

-spec reject(pid(), map() | iodata()) -> ok | {error, term()}.
reject(Task, Reason) -> set_status(Task, rejected, Reason).

%%====================================================================
%% gen_server
%%====================================================================

init(#{restore := Rec} = Opts) ->
    St0 = #st{
        id = maps:get(id, Rec),
        context_id = maps:get(context_id, Rec),
        owner = maps:get(owner, Rec),
        tenant = maps:get(tenant, Rec, undefined),
        state = maps:get(state, Rec),
        status_message = maps:get(status_message, Rec, undefined),
        status_ts = maps:get(status_timestamp, Rec),
        history = lists:reverse(maps:get(history, Rec, [])),
        artifacts = [{maps:get(<<"artifactId">>, A), A} || A <- lists:reverse(maps:get(artifacts, Rec, []))],
        metadata = maps:get(metadata, Rec, #{}),
        created_at = maps:get(created_at, Rec),
        store = maps:get(store, Opts, undefined),
        server = maps:get(server, Opts, undefined),
        retention = maps:get(retention, Opts, infinity),
        idle_timeout = maps:get(idle_timeout, Opts, infinity)
    },
    St1 = load_push_configs(St0),
    St = case St1#st.state of
        S when S =:= submitted; S =:= working ->
            %% 执行器随上一个进程丢了，无法再推进
            apply_status(failed, <<"task was interrupted: the agent restarted">>, St1);
        _ ->
            schedule_retire(St1)
    end,
    {ok, St};
init(Opts) ->
    Now = beamai_a2a_types:now_ms(),
    Provisional = maps:get(provisional, Opts, false),
    Waiter = case {Provisional, maps:get(waiter, Opts, undefined)} of
        {true, Pid} when is_pid(Pid) -> {Pid, erlang:monitor(process, Pid)};
        _ -> undefined
    end,
    St0 = #st{
        id = maps:get(task_id, Opts, beamai_id:gen_id(<<"task">>)),
        context_id = maps:get(context_id, Opts),
        owner = maps:get(owner, Opts, <<"anonymous">>),
        tenant = maps:get(tenant, Opts, undefined),
        metadata = maps:get(metadata, Opts, #{}),
        status_ts = Now,
        created_at = Now,
        store = maps:get(store, Opts, undefined),
        server = maps:get(server, Opts, undefined),
        provisional = Provisional,
        waiter = Waiter,
        retention = maps:get(retention, Opts, infinity),
        idle_timeout = maps:get(idle_timeout, Opts, infinity)
    },
    St = case maps:get(message, Opts, undefined) of
        undefined -> St0;
        Msg -> St0#st{history = [stamp(Msg, St0)]}
    end,
    case Provisional of
        true -> {ok, St};
        false -> {ok, persist(St)}
    end.

handle_call(get, _From, St) ->
    {reply, {ok, snapshot(St)}, St};
handle_call(get_id, _From, St) ->
    {reply, {ok, St#st.id}, St};

handle_call({subscribe, Pid}, _From, #st{subscribers = Subs} = St) ->
    Subs1 = case maps:is_key(Pid, Subs) of
        true -> Subs;
        false -> Subs#{Pid => erlang:monitor(process, Pid)}
    end,
    {reply, {ok, snapshot(St)}, schedule_retire(St#st{subscribers = Subs1})};
handle_call({unsubscribe, Pid}, _From, St) ->
    {reply, ok, schedule_retire(drop_subscriber(Pid, St))};

handle_call({set_status, State, Message}, _From, St) ->
    case transition(State, St) of
        ok when St#st.provisional, Message =:= undefined,
                State =:= working orelse State =:= submitted ->
            %% 临时阶段静默吸收不带消息的进度
            {reply, ok, St#st{state = State, status_ts = beamai_a2a_types:now_ms()}};
        ok ->
            {reply, ok, apply_status(State, Message, ensure_committed(St))};
        {error, _} = Error ->
            {reply, Error, St}
    end;

handle_call({add_message, Msg}, _From, #st{state = S} = St) ->
    case beamai_a2a_types:is_terminal_state(S) of
        true -> {reply, {error, terminal_state}, St};
        false -> {reply, ok, persist(St#st{history = [stamp(Msg, St) | St#st.history]})}
    end;

handle_call({artifact, Art, Append, LastChunk}, _From, #st{state = S} = St0) ->
    case beamai_a2a_types:is_terminal_state(S) of
        true ->
            {reply, {error, terminal_state}, St0};
        false ->
            St = ensure_committed(St0),
            St1 = persist(merge_artifact(Art, Append, St)),
            Event = beamai_a2a_convert:artifact_update(#{
                task_id => St#st.id, context_id => St#st.context_id,
                artifact => Art, append => Append, last_chunk => LastChunk
            }),
            {reply, ok, broadcast(artifact_update, Event, St1)}
    end;

handle_call(cancel, _From, #st{state = S} = St) ->
    case beamai_a2a_types:is_terminal_state(S) of
        true ->
            {reply, {error, not_cancelable}, St};
        false ->
            St1 = kill_executor(ensure_committed(St)),
            {reply, ok, apply_status(canceled, undefined, St1)}
    end;

handle_call({run, Fun}, _From, #st{executor = undefined, state = S} = St) ->
    case beamai_a2a_types:is_terminal_state(S) of
        true ->
            {reply, {error, terminal_state}, St};
        false ->
            {Pid, Ref} = spawn_monitor(Fun),
            {reply, ok, schedule_retire(St#st{executor = {Pid, Ref}})}
    end;
handle_call({run, _Fun}, _From, St) ->
    {reply, {error, executor_running}, St};

handle_call(commit, _From, St) ->
    St1 = ensure_committed(St),
    {reply, {ok, snapshot(St1)}, St1};

handle_call({reply_message, Message0}, _From, #st{provisional = true} = St) ->
    Message = (agent_message(Message0))#{<<"contextId">> => St#st.context_id},
    maps:foreach(fun(Pid, _) -> Pid ! {a2a_task_event, St#st.id, message, Message, St#st.state} end,
                 St#st.subscribers),
    %% 执行器就是调用者：别在 terminate 里杀它
    St1 = forget_executor(St),
    {stop, normal, ok, St1};
handle_call({reply_message, Message}, _From, St) ->
    case transition(completed, St) of
        ok -> {reply, ok, apply_status(completed, Message, St)};
        {error, _} = Error -> {reply, Error, St}
    end;

handle_call(_Req, _From, St) ->
    {reply, {error, unknown_request}, St}.

handle_cast(refresh_push_configs, St) ->
    {noreply, load_push_configs(St)};
handle_cast(_Msg, St) ->
    {noreply, St}.

handle_info({'DOWN', Ref, process, _Pid, Reason}, #st{executor = {_, Ref}} = St0) ->
    St = St0#st{executor = undefined},
    Terminal = beamai_a2a_types:is_terminal_state(St#st.state),
    case Reason of
        _ when Terminal ->
            {noreply, schedule_retire(St)};
        R when R =:= normal; R =:= killed ->
            %% 执行器结束但没给结论：临时任务就此提交，让客户端能看到它
            {noreply, schedule_retire(ensure_committed(St))};
        _ ->
            Msg = <<"executor crashed: ", (beamai_a2a_utils:format_error(crash_reason(Reason)))/binary>>,
            {noreply, apply_status(failed, Msg, ensure_committed(St))}
    end;
handle_info({'DOWN', Ref, process, _Pid, _Reason}, #st{waiter = {_, Ref}, provisional = true} = St) ->
    %% 等待方走了，临时任务再也没人能引用
    {stop, normal, St};
handle_info({'DOWN', Ref, process, _Pid, _Reason}, #st{waiter = {_, Ref}} = St) ->
    {noreply, St#st{waiter = undefined}};
handle_info({'DOWN', _Ref, process, Pid, _Reason}, St) ->
    {noreply, schedule_retire(drop_subscriber(Pid, St))};
handle_info({retire, Ref}, #st{retire_ref = Ref} = St) ->
    {stop, normal, St};
handle_info(_Info, St) ->
    {noreply, St}.

terminate(_Reason, St) ->
    _ = kill_executor(St),
    ok.

code_change(_OldVsn, St, _Extra) ->
    {ok, St}.

%%====================================================================
%% 提交 / 持久化
%%====================================================================

ensure_committed(#st{provisional = false} = St) ->
    St;
ensure_committed(#st{provisional = true, server = Server} = St0) ->
    St = St0#st{provisional = false},
    case Server of
        undefined -> ok;
        _ ->
            ok = beamai_a2a_server:register_task(Server, St#st.id, self(),
                                                 #{owner => St#st.owner, tenant => St#st.tenant,
                                                   context_id => St#st.context_id})
    end,
    St1 = persist(St),
    Snap = snapshot(St1),
    maps:foreach(fun(Pid, _) -> Pid ! {a2a_task_event, St#st.id, task, Snap, St#st.state} end,
                 St1#st.subscribers),
    St1.

persist(#st{provisional = true} = St) ->
    St;
persist(#st{store = undefined} = St) ->
    St;
persist(#st{store = Store} = St) ->
    case beamai_a2a_store:put_task(Store, record(St)) of
        ok -> ok;
        {error, Reason} ->
            logger:error("a2a task ~s: store write failed: ~p", [St#st.id, Reason])
    end,
    St.

load_push_configs(#st{store = undefined} = St) ->
    St;
load_push_configs(#st{store = Store, id = Id} = St) ->
    {ok, Cfgs} = beamai_a2a_store:list_push_configs(Store, Id),
    St#st{push_configs = Cfgs}.

%%====================================================================
%% 状态与事件
%%====================================================================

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
    St1 = persist(St#st{state = State, status_message = Message, status_ts = Now, history = History}),
    Event = beamai_a2a_convert:status_update(#{
        task_id => St#st.id, context_id => St#st.context_id,
        state => State, message => Message, timestamp => Now
    }),
    schedule_retire(broadcast(status_update, Event, St1)).

broadcast(Kind, Event, #st{id = Id, state = State, subscribers = Subs, push_configs = Cfgs} = St) ->
    maps:foreach(fun(Pid, _) -> Pid ! {a2a_task_event, Id, Kind, Event, State} end, Subs),
    case Cfgs of
        [] -> ok;
        _ -> beamai_a2a_push:deliver(Id, Cfgs, beamai_a2a_convert:stream_response(Kind, Event))
    end,
    St.

%% 退休计时：终态 → retention；中断态且无人订阅、无执行器 → idle_timeout
schedule_retire(#st{retire_ref = Old} = St) ->
    Old =/= undefined andalso erlang:cancel_timer(Old),
    Delay = case St of
        #st{provisional = true} -> infinity;
        #st{state = S, retention = R} when S =:= completed; S =:= failed;
                                           S =:= canceled; S =:= rejected -> R;
        #st{state = S, subscribers = Subs, executor = undefined, idle_timeout = I}
          when (S =:= input_required orelse S =:= auth_required), map_size(Subs) =:= 0 -> I;
        _ -> infinity
    end,
    case Delay of
        infinity -> St#st{retire_ref = undefined};
        D ->
            Ref = make_ref(),
            erlang:send_after(D, self(), {retire, Ref}),
            St#st{retire_ref = Ref}
    end.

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

forget_executor(#st{executor = {_Pid, Ref}} = St) ->
    erlang:demonitor(Ref, [flush]),
    St#st{executor = undefined};
forget_executor(St) ->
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
    maps:merge(#{<<"messageId">> => beamai_a2a_convert:generate_message_id(),
                 <<"role">> => <<"ROLE_AGENT">>}, Msg);
agent_message(Text) ->
    beamai_a2a_convert:new_message(agent, beamai_a2a_convert:to_parts(Text)).

stamp(Msg, #st{id = Id, context_id = Ctx}) ->
    Msg#{<<"taskId">> => Id, <<"contextId">> => Ctx}.

record(St) ->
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
        created_at => St#st.created_at,
        updated_at => beamai_a2a_types:now_ms()
    }.

snapshot(St) ->
    (record(St))#{provisional => St#st.provisional}.

reason_text(R) when is_binary(R) -> R;
reason_text(#{<<"parts">> := _} = Msg) -> Msg;
reason_text(R) -> beamai_a2a_utils:format_error(R).

crash_reason({Reason, Stack}) when is_list(Stack) -> Reason;
crash_reason(Reason) -> Reason.
