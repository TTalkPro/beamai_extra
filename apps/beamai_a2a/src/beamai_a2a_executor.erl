%%%-------------------------------------------------------------------
%%% @doc A2A 执行器
%%%
%%% 执行器决定"收到一条消息之后做什么"。server 配置里的 `executor' 可以是：
%%% - `fun((Ctx) -> Result)'；
%%% - `{Module, Arg}'：调用 `Module:execute(Ctx, Arg)'；
%%% - 不给：缺省执行器，用 `agent_config' 跑 `beamai_agent'
%%%   （取最新一条用户消息的文本作为输入）。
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
%%% == HITL agent 要自己写执行器 ==
%%%
%%% 缺省执行器每条消息新建一个 agent 跑 `beamai_agent:run/2`，**不留任何状态**。
%%% agent 停在中断上（`interrupt_tools`、`on_tool_call` 返回 interrupt、beamai 2.2.0
%%% 的工具确认 `requires_confirmation` / `confirmation` 配置）时它无从续跑，于是
%%% 返回 `{error, {agent_interrupted, InterruptType}}'，任务置 FAILED。
%%% **不伪装成 INPUT_REQUIRED**：下一条消息进来会再新建一个 agent 从头跑，根本
%%% 接不上那次暂停。需要人在回路的 agent 请写自定义执行器：给 agent 配
%%% `pause_store` + `conversation_id`（如取 A2A 的 context_id），中断时返回
%%% `{input_required, Q}'，下一条消息到来时用 `beamai_agent:resume/3`
%%% （确认暂停用 `beamai_agent:confirm/3`）续跑。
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
    default_executor/1
]).

-type executor() :: fun((map()) -> term()) | {module(), term()}.
-export_type([executor/0]).

%% beamai_agent:new/1 与 run/2 的成功类型跨模块推导不准，与旧实现同样压掉
-dialyzer({no_match, [agent_execute/2]}).

%% @doc 在任务进程名下起执行器
-spec start(pid(), executor() | undefined, map()) -> ok | {error, term()}.
start(TaskPid, Executor, Ctx) ->
    Fun = fun() -> run(TaskPid, resolve(Executor, Ctx), Ctx#{task => TaskPid}) end,
    beamai_a2a_task:run(TaskPid, Fun).

%% @doc 缺省执行器（beamai_agent）
-spec default_executor(map()) -> executor().
default_executor(AgentConfig) ->
    fun(Ctx) -> agent_execute(Ctx, AgentConfig) end.

%%====================================================================
%% 内部
%%====================================================================

resolve(undefined, Ctx) ->
    default_executor(maps:get(agent_config, Ctx, #{}));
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

agent_execute(Ctx, AgentConfig) ->
    Input = beamai_a2a_convert:message_text(maps:get(message, Ctx, undefined)),
    case beamai_agent:new(AgentConfig) of
        {ok, Agent} ->
            case beamai_agent:run(Agent, Input) of
                {ok, #{content := Content}, _NewAgent} -> {ok, Content};
                {interrupt, Info, _PausedAgent} ->
                    %% 无状态执行器续不了跑（见模块头「HITL agent 要自己写执行器」）
                    {error, {agent_interrupted, maps:get(interrupt_type, Info, unknown)}};
                {error, Reason} -> {error, Reason}
            end;
        {error, Reason} ->
            {error, {agent_create_failed, Reason}}
    end.
