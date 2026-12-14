%%%-------------------------------------------------------------------
%%% @doc A2A 执行器
%%%
%%% 执行器决定"收到一条消息之后做什么"。server 配置里的 `executor' 可以是：
%%% - `fun((Ctx) -> Result)'；
%%% - `{Module, Arg}'：调用 `Module:execute(Ctx, Arg)'；
%%% - 不给：缺省执行器，用 `agent_config' 跑 `beamai_agent'
%%%   （取最新一条用户消息的文本作为输入；见 {@link default_executor/2}）。
%%%
%%% Ctx：
%%% ```
%%% #{task => pid(), task_id, context_id, message, history, extensions,
%%%   tenant, owner, metadata, accepted_output_modes}
%%% '''
%%% `task' 可直接用于 `beamai_a2a_task:working/2'、`add_artifact/2'、
%%% `append_artifact/4' 等发流式事件。
%%%
%%% Result：
%%% | 返回 | 效果 |
%%% |---|---|
%%% | `{ok, Content}' | Content（文本 / Part / Part 列表 / Artifact）作为产物，置 COMPLETED |
%%% | `{message, Content}' | 只回一条 Message（文本 / Part / Part 列表 / Message）；
%%%   新任务尚未对外可见时不建任务，否则以该消息置 COMPLETED |
%%% | `{input_required, Q}' | 置 INPUT_REQUIRED，Q 进状态消息 |
%%% | `{auth_required, X}' | 置 AUTH_REQUIRED |
%%% | `{rejected, R}' | 置 REJECTED |
%%% | `{error, R}' | 置 FAILED |
%%% | `ok' / 其他 | 执行器自己管状态，这里不动 |
%%%
%%% 执行器在独立进程里跑；崩溃时任务置 FAILED，取消任务时进程被杀。
%%%
%%% == 缺省执行器的 HITL：暂停存 pause_store，同一任务回话续跑 ==
%%%
%%% 缺省执行器每条消息新建一个 agent，进程里**不留状态**；agent 停在中断上
%%% （`interrupt_tools'、`on_tool_call' 返回 interrupt、`requires_confirmation' /
%%% `confirmation' 的确认暂停、`on_env_error => pause' 的环境暂停）时，暂停快照
%%% 由上游存进 pause_store，key 是 `a2a-task:<taskId>'（见 {@link beamai_a2a_pause}），
%%% 任务置 `INPUT_REQUIRED'，状态消息列出待处理的调用。客户端带同一个 taskId 回话
%%% （approve / reject，或 data Part 决定，口径见 {@link beamai_a2a_pause:decision/1}），
%%% 执行器从 store 认领快照续跑 —— 用的是新建的 agent，所以配持久 store
%%% （`beamai_pause_store_dets'）时换了进程 / 节点重启后照样接得上。
%%%
%%% pause_store 的来源依次是：执行器选项 `pause_store'、`agent_config' 里的
%%% `pause_store'、`beamai_a2a' 应用起的进程内 ETS 存储（`beamai_a2a_pause_store'）。
%%% 显式给 `pause_store => none'，或一个都没有（应用没起），或 Ctx 里没有 taskId 时
%%% 回到无状态的老行为：中断返回 `{error, {agent_interrupted, InterruptType}}'，
%%% 任务置 FAILED（不伪装成 INPUT_REQUIRED —— 接不上的暂停不该让客户端去回话）。
%%%
%%% 跨重启续跑（DETS 存储进程由宿主监督树起）：
%%% ```
%%% {ok, _} = beamai_pause_store_dets:start_link(my_a2a_pauses, #{file => "pauses.dets"}),
%%% Exec = beamai_a2a_executor:default_executor(
%%%          AgentConfig, #{pause_store => beamai_pause_store_dets:handle(my_a2a_pauses)}),
%%% {ok, _} = beamai_a2a_server:start_link(#{card => Card, executor => Exec}).
%%% '''
%%%
%%% == 只回 Message ==
%%%
%%% 阻塞 / 流式发送的新任务以"临时任务"起跑（见 {@link beamai_a2a_task}）：
%%% 执行器调用 `working/1' 这类不带消息的进度不会让任务对外可见；只要它没有发
%%% 带消息的状态、产物、中断态或终态，返回 `{message, ...}' 时客户端拿到的就是
%%% 一条 Message，服务端不留任务记录。`returnImmediately'、请求里带推送配置、
%%% 续接已有任务时任务一开始就已提交，`{message, ...}' 退化为带消息的 COMPLETED。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_executor).

-export([
    start/3,
    default_executor/1,
    default_executor/2
]).

-type executor() :: fun((map()) -> term()) | {module(), term()}.

%% 缺省执行器选项（见 default_executor/2）
-type options() :: #{
    pause_store => beamai_pause_store:handle() | none,
    decision => fun((map()) -> beamai_a2a_pause:decision()),
    pause_text => fun((beamai_a2a_pause:pending()) -> binary() | map() | [map()])
}.
-export_type([executor/0, options/0]).

%% beamai_agent:new/1 与 run/2 的成功类型跨模块推导不准，与旧实现同样压掉
-dialyzer({no_match, [stateless_execute/2, hitl_execute/4, agent_result/3]}).

%% @doc 在任务进程名下起执行器
-spec start(pid(), executor() | undefined, map()) -> ok | {error, term()}.
start(TaskPid, Executor, Ctx) ->
    Fun = fun() -> run(TaskPid, resolve(Executor, Ctx), Ctx#{task => TaskPid}) end,
    beamai_a2a_task:run(TaskPid, Fun).

%% @doc 缺省执行器（beamai_agent），选项全取缺省（见 default_executor/2）
-spec default_executor(map()) -> executor().
default_executor(AgentConfig) ->
    default_executor(AgentConfig, #{}).

%% @doc 缺省执行器（beamai_agent），带 HITL 选项
%%
%% - `pause_store'：暂停快照存哪儿（`beamai_pause_store' 句柄）；缺省依次取
%%   `AgentConfig' 里的 `pause_store'、`beamai_a2a' 应用的进程内 ETS 存储；
%%   `none' ⇒ 不续跑，中断即 `{error, {agent_interrupted, Type}}'；
%% - `decision'：`fun(A2AMessage) -> beamai_a2a_pause:decision()'，缺省
%%   {@link beamai_a2a_pause:decision/1}；
%% - `pause_text'：`fun(beamai_a2a_pause:pending()) -> 文本 | Part | [Part]'，缺省
%%   {@link beamai_a2a_pause:pause_text/1}；返回文本时状态消息另附一个列出待处理
%%   调用的 data Part。
-spec default_executor(map(), options()) -> executor().
default_executor(AgentConfig, Opts) when is_map(AgentConfig), is_map(Opts) ->
    fun(Ctx) -> agent_execute(Ctx, AgentConfig, Opts) end.

%%====================================================================
%% 内部
%%====================================================================

resolve(undefined, Ctx) ->
    default_executor(maps:get(agent_config, Ctx, #{}), #{});
resolve(Executor, _Ctx) ->
    Executor.

run(TaskPid, Executor, Ctx) ->
    _ = beamai_a2a_task:working(TaskPid),
    Result = invoke(Executor, maps:remove(agent_config, Ctx)),
    _ = apply_result(TaskPid, Result),
    ok.

invoke(Fun, Ctx) when is_function(Fun, 1) ->
    Fun(Ctx);
invoke({Module, Arg}, Ctx) when is_atom(Module) ->
    Module:execute(Ctx, Arg).

apply_result(Task, {ok, Content}) -> beamai_a2a_task:complete(Task, Content);
apply_result(Task, {message, Content}) -> beamai_a2a_task:reply_message(Task, to_message(Content));
apply_result(Task, {input_required, Q}) -> beamai_a2a_task:request_input(Task, Q);
apply_result(Task, {auth_required, X}) -> beamai_a2a_task:request_auth(Task, X);
apply_result(Task, {rejected, R}) -> beamai_a2a_task:reject(Task, R);
apply_result(Task, {error, R}) -> beamai_a2a_task:fail(Task, R);
apply_result(_Task, _Other) -> ok.

to_message(#{<<"parts">> := _} = Msg) -> Msg;
to_message(Content) -> beamai_a2a_convert:new_message(agent, beamai_a2a_convert:to_parts(Content)).

agent_execute(Ctx, AgentConfig, Opts) ->
    case {maps:get(task_id, Ctx, undefined), pause_store(AgentConfig, Opts)} of
        {TaskId, {ok, Store}} when is_binary(TaskId) ->
            hitl_execute(Ctx, maps:remove(pause_store, AgentConfig), Opts,
                         beamai_a2a_pause:task_handle(Store, TaskId));
        _ ->
            stateless_execute(Ctx, maps:remove(pause_store, AgentConfig))
    end.

%% @private pause_store 的来源：执行器选项 > agent_config > 应用的缺省 ETS
pause_store(AgentConfig, Opts) ->
    case maps:get(pause_store, Opts, maps:get(pause_store, AgentConfig, default)) of
        none -> none;
        undefined -> none;
        default -> beamai_a2a_pause:default_store();
        {Module, _} = Store when is_atom(Module) -> {ok, Store}
    end.

%% @private 无状态：中断续不了跑（见模块头）
stateless_execute(Ctx, AgentConfig) ->
    Input = beamai_a2a_convert:message_text(maps:get(message, Ctx, undefined)),
    case beamai_agent:new(AgentConfig) of
        {ok, Agent} ->
            case beamai_agent:run(Agent, Input) of
                {ok, #{content := Content}, _NewAgent} -> {ok, Content};
                {interrupt, Info, _PausedAgent} ->
                    {error, {agent_interrupted, maps:get(interrupt_type, Info, unknown)}};
                {error, Reason} -> {error, Reason}
            end;
        {error, Reason} ->
            {error, {agent_create_failed, Reason}}
    end.

%% @private 带 pause_store：这个任务有暂停快照就按回话续跑，否则当新输入跑
%%
%% 先只「看」快照（不认领）定暂停的类型；真正的认领在上游 resume 里（原子 take），
%% 并发回话两次只有一个续得上，另一个得 `{error, not_interrupted}'。
hitl_execute(Ctx, AgentConfig, Opts, Handle) ->
    Message = maps:get(message, Ctx, undefined),
    case beamai_agent:new(AgentConfig#{pause_store => Handle}) of
        {ok, Agent} ->
            Result = case beamai_pause_store:pause_load(Handle, <<>>) of
                {ok, #{interrupt_state := IntState}} ->
                    Decide = maps:get(decision, Opts, fun beamai_a2a_pause:decision/1),
                    resume(Agent, IntState, Decide(Message));
                _ ->
                    beamai_agent:run(Agent, beamai_a2a_convert:message_text(Message))
            end,
            agent_result(Result, Ctx, Opts);
        {error, Reason} ->
            {error, {agent_create_failed, Reason}}
    end.

%% @private 按暂停类型把决定交给上游
resume(Agent, #{phase := confirmation, pending_tool_calls := Pending}, Decision) ->
    Decisions = maps:from_list(
                  [begin
                       {Id, _Name, _Args} = beamai_tool:parse_tool_call(TC),
                       {Id, confirm_decision(call_decision(Id, Decision))}
                   end || TC <- Pending]),
    beamai_agent:confirm(Agent, Decisions);
resume(Agent, #{phase := env_retry}, #{action := approve}) ->
    beamai_agent:resume(Agent, <<"retry">>, #{});
resume(Agent, #{phase := env_retry}, _Decision) ->
    beamai_agent:resume(Agent, <<"proceed">>, #{});
resume(Agent, _Approval, #{action := approve} = Decision) ->
    beamai_agent:resume(Agent, <<"approved">>, maps:with([args], Decision));
resume(Agent, _Approval, #{action := reply} = Decision) ->
    beamai_agent:resume(Agent, <<"reply">>,
                        #{message => maps:get(text, Decision,
                                              maps:get(reason, Decision, <<>>))});
resume(Agent, _Approval, Decision) ->
    Payload = case maps:get(reason, Decision, undefined) of
        undefined -> #{};
        Reason -> #{message => Reason}
    end,
    beamai_agent:resume(Agent, <<"rejected">>, Payload).

call_decision(Id, #{calls := Calls} = Decision) ->
    maps:get(Id, Calls, maps:remove(calls, Decision));
call_decision(_Id, Decision) ->
    Decision.

%% @private 确认暂停只认批准 / 拒绝：reply 当拒绝（答复文本作理由）
confirm_decision(#{action := approve, args := Args}) -> {approve, Args};
confirm_decision(#{action := approve}) -> approve;
confirm_decision(Decision) ->
    case maps:get(reason, Decision, maps:get(text, Decision, undefined)) of
        Note when is_binary(Note) -> {reject, Note};
        _ -> reject
    end.

agent_result({ok, #{content := Content}, _Agent}, _Ctx, _Opts) ->
    {ok, Content};
agent_result({interrupt, _Info, Paused}, _Ctx, Opts) ->
    %% 快照此刻已由上游存进 pause_store（任务 key 下）
    Pending = beamai_a2a_pause:pending(maps:get(interrupt_state, Paused, #{})),
    TextFun = maps:get(pause_text, Opts, fun beamai_a2a_pause:pause_text/1),
    {input_required, beamai_a2a_pause:pause_content(Pending, TextFun(Pending))};
agent_result({error, not_interrupted}, Ctx, _Opts) ->
    %% 快照刚被另一次回话认领走
    {error, {pause_already_claimed, maps:get(task_id, Ctx, undefined)}};
agent_result({error, Reason}, _Ctx, _Opts) ->
    {error, Reason}.
