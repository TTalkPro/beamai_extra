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
%%% | `{input_required, Q}' | 置 INPUT_REQUIRED，Q 进状态消息 |
%%% | `{auth_required, X}' | 置 AUTH_REQUIRED |
%%% | `{rejected, R}' | 置 REJECTED |
%%% | `{error, R}' | 置 FAILED |
%%% | `ok' / 其他 | 执行器自己管状态，这里不动 |
%%%
%%% 执行器在独立进程里跑；崩溃时任务置 FAILED，取消任务时进程被杀。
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
apply_result(Task, {input_required, Q}) -> beamai_a2a_task:request_input(Task, Q);
apply_result(Task, {auth_required, X}) -> beamai_a2a_task:request_auth(Task, X);
apply_result(Task, {rejected, R}) -> beamai_a2a_task:reject(Task, R);
apply_result(Task, {error, R}) -> beamai_a2a_task:fail(Task, R);
apply_result(_Task, _Other) -> ok.

agent_execute(Ctx, AgentConfig) ->
    Input = beamai_a2a_convert:message_text(maps:get(message, Ctx, undefined)),
    case beamai_agent:new(AgentConfig) of
        {ok, Agent} ->
            case beamai_agent:run(Agent, Input) of
                {ok, #{content := Content}, _NewAgent} -> {ok, Content};
                {error, Reason} -> {error, Reason}
            end;
        {error, Reason} ->
            {error, {agent_create_failed, Reason}}
    end.
