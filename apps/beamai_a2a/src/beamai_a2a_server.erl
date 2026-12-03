%%%-------------------------------------------------------------------
%%% @doc A2A 1.0 服务器（注册表）
%%%
%%% 一个 server 进程对应一个对外的 Agent：持有名片、执行器配置、存储句柄，
%%% 以及"活着的"任务进程表。它**不处理请求本身**——请求在调用者进程里由
%%% {@link beamai_a2a_handler} 执行，server 只负责起任务、查任务、重建任务。
%%%
%%% 任务的权威记录在存储里（{@link beamai_a2a_store}，缺省内存实现）。任务进程
%%% 退休后，查询直接读存储；需要推进（续接、取消、订阅）时按记录重建进程。
%%%
%%% 任务进程与 server 链接：server 退出时任务一并退出。
%%%
%%% == 配置 ==
%%%
%%% ```erlang
%%% {ok, Server} = beamai_a2a_server:start_link(#{
%%%     name => my_agent,                       %% 可选，注册名
%%%     card => #{name => ..., description => ..., url => ...},
%%%     extended_card => #{...},                %% 可选，认证后可见的扩展名片（覆盖字段）
%%%     executor => fun(Ctx) -> {ok, <<"hi">>} end,   %% 或 {Module, Arg}；缺省用 agent_config
%%%     agent_config => AgentConfig,            %% 缺省执行器的 beamai_agent 配置
%%%     store => {beamai_a2a_store_memory, #{}},%% 存储实现
%%%     streaming => true,                      %% 能力开关（缺省都开）
%%%     push_notifications => true,
%%%     supported_versions => [<<"1.0">>],
%%%     blocking_timeout => 60000,              %% 阻塞 SendMessage 最长等待
%%%     task_retention => 60000,                %% 终态任务进程在内存里留多久（记录仍在存储）
%%%     task_idle_timeout => 300000,            %% 中断态且无人订阅的任务进程多久后退休
%%%     max_push_configs => 10,
%%%     allow_private_webhooks => false         %% 允许推送到回环 / 私网地址（测试用）
%%% }).
%%% '''
%%%
%%% 为兼容旧用法，不给 `card' 时从 `agent_config' 里取 name / description / url / tools。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_server).

-behaviour(gen_server).

-export([
    start_link/1,
    start/1,
    stop/1,

    %% 配置与名片
    config/1,
    get_agent_card/1,
    get_extended_agent_card/1,

    %% 任务
    new_task/2,
    register_task/4,
    lookup/3,
    activate/3,
    live_pid/2
]).

-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2, code_change/3]).

-define(CALL_TIMEOUT, 10000).

-type server() :: pid() | atom().
-type scope() :: #{owner := binary(), tenant := binary() | undefined}.
-export_type([server/0, scope/0]).

-record(state, {
    config :: map(),
    live = #{} :: #{binary() => pid()},
    pids = #{} :: #{pid() => binary()}
}).

%%====================================================================
%% 生命周期
%%====================================================================

%% @doc 启动并链接
-spec start_link(map()) -> {ok, pid()} | {error, term()}.
start_link(Opts) ->
    case maps:get(name, Opts, undefined) of
        undefined -> gen_server:start_link(?MODULE, Opts, []);
        Name -> gen_server:start_link({local, Name}, ?MODULE, Opts, [])
    end.

%% @doc 启动（不链接）
-spec start(map()) -> {ok, pid()} | {error, term()}.
start(Opts) ->
    case maps:get(name, Opts, undefined) of
        undefined -> gen_server:start(?MODULE, Opts, []);
        Name -> gen_server:start({local, Name}, ?MODULE, Opts, [])
    end.

%% @doc 停止
-spec stop(server()) -> ok.
stop(Server) ->
    gen_server:stop(Server, normal, ?CALL_TIMEOUT).

%%====================================================================
%% 配置与名片
%%====================================================================

%% @doc 运行时配置（含存储句柄 `store'）
-spec config(server()) -> map().
config(Server) ->
    gen_server:call(Server, config, ?CALL_TIMEOUT).

%% @doc 公开名片（线上 JSON）
-spec get_agent_card(server()) -> {ok, map()}.
get_agent_card(Server) ->
    {ok, maps:get(card, config(Server))}.

%% @doc 扩展名片（未配置返回 {error, not_configured}）
-spec get_extended_agent_card(server()) -> {ok, map()} | {error, not_configured}.
get_extended_agent_card(Server) ->
    case maps:get(extended_card, config(Server), undefined) of
        undefined -> {error, not_configured};
        Card -> {ok, Card}
    end.

%%====================================================================
%% 任务
%%====================================================================

%% @doc 起一个新任务进程
%%
%% Opts：`context_id'、`owner'、`tenant'、`metadata'、`message'，以及
%% `provisional' + `waiter'（临时任务，提交时才登记）。非临时任务立即登记。
-spec new_task(server(), map()) -> {ok, binary(), pid()} | {error, term()}.
new_task(Server, Opts) ->
    gen_server:call(Server, {new_task, Opts}, ?CALL_TIMEOUT).

%% @doc 登记一个已提交的任务进程（任务进程提交时自己调用）
-spec register_task(server(), binary(), pid(), map()) -> ok.
register_task(Server, TaskId, Pid, _Info) ->
    gen_server:call(Server, {register, TaskId, Pid}, ?CALL_TIMEOUT).

%% @doc 查任务（只在调用者的 owner + tenant 范围内）
%%
%% 活着的任务返回 `{live, Pid}'，否则返回存储里的记录 `{stored, Record}'。
-spec lookup(server(), binary(), scope()) ->
    {live, pid()} | {stored, map()} | {error, not_found}.
lookup(Server, TaskId, Scope) when is_binary(TaskId) ->
    Store = maps:get(store, config(Server)),
    case beamai_a2a_store:get_task(Store, TaskId) of
        {ok, Rec} ->
            case in_scope(Rec, Scope) of
                false -> {error, not_found};
                true ->
                    case live_pid(Server, TaskId) of
                        {ok, Pid} -> {live, Pid};
                        error -> {stored, Rec}
                    end
            end;
        {error, not_found} ->
            {error, not_found}
    end;
lookup(_Server, _TaskId, _Scope) ->
    {error, not_found}.

%% @doc 拿到可推进的任务进程：活着就直接给，否则按存储记录重建
%%
%% 终态任务不重建，返回 `{terminal, Record}'。
-spec activate(server(), binary(), scope()) ->
    {ok, pid()} | {terminal, map()} | {error, not_found}.
activate(Server, TaskId, Scope) ->
    case lookup(Server, TaskId, Scope) of
        {live, Pid} -> {ok, Pid};
        {stored, #{state := S} = Rec} ->
            case beamai_a2a_types:is_terminal_state(S) of
                true -> {terminal, Rec};
                false -> gen_server:call(Server, {restore, Rec}, ?CALL_TIMEOUT)
            end;
        {error, not_found} = E -> E
    end.

%% @doc 活着的任务进程
-spec live_pid(server(), binary()) -> {ok, pid()} | error.
live_pid(Server, TaskId) ->
    gen_server:call(Server, {live_pid, TaskId}, ?CALL_TIMEOUT).

%%====================================================================
%% gen_server
%%====================================================================

init(Opts) ->
    process_flag(trap_exit, true),
    case build_config(Opts) of
        {ok, Config} -> {ok, #state{config = Config}};
        {error, Reason} -> {stop, Reason}
    end.

handle_call(config, _From, #state{config = Config} = S) ->
    {reply, Config, S};

handle_call({new_task, Opts}, _From, #state{config = Config} = S) ->
    TaskOpts = (task_opts(Config))#{server => self()},
    case beamai_a2a_task:start_link(maps:merge(Opts, TaskOpts)) of
        {ok, Pid} ->
            {ok, TaskId} = beamai_a2a_task:get_id(Pid),
            S1 = case maps:get(provisional, Opts, false) of
                true -> S;
                false -> track(TaskId, Pid, S)
            end,
            {reply, {ok, TaskId, Pid}, S1};
        {error, _} = Error ->
            {reply, Error, S}
    end;

handle_call({register, TaskId, Pid}, _From, S) ->
    {reply, ok, track(TaskId, Pid, S)};

handle_call({restore, #{id := TaskId} = Rec}, _From, #state{config = Config} = S) ->
    case maps:get(TaskId, S#state.live, undefined) of
        Pid when is_pid(Pid) ->
            {reply, {ok, Pid}, S};
        undefined ->
            TaskOpts = (task_opts(Config))#{server => self(), restore => Rec},
            case beamai_a2a_task:start_link(TaskOpts) of
                {ok, Pid} -> {reply, {ok, Pid}, track(TaskId, Pid, S)};
                {error, _} -> {reply, {error, not_found}, S}
            end
    end;

handle_call({live_pid, TaskId}, _From, S) ->
    case maps:get(TaskId, S#state.live, undefined) of
        undefined -> {reply, error, S};
        Pid -> {reply, {ok, Pid}, S}
    end;

handle_call(_Req, _From, S) ->
    {reply, {error, unknown_request}, S}.

handle_cast(_Msg, S) ->
    {noreply, S}.

handle_info({'EXIT', Pid, _Reason}, S) ->
    case maps:take(Pid, S#state.pids) of
        {TaskId, Pids} ->
            {noreply, S#state{pids = Pids, live = maps:remove(TaskId, S#state.live)}};
        error ->
            {noreply, S}
    end;
handle_info(_Info, S) ->
    {noreply, S}.

terminate(_Reason, #state{config = Config} = S) ->
    maps:foreach(fun(Pid, _) -> exit(Pid, shutdown) end, S#state.pids),
    beamai_a2a_store:terminate(maps:get(store, Config)),
    ok.

code_change(_OldVsn, S, _Extra) ->
    {ok, S}.

%%====================================================================
%% 内部
%%====================================================================

track(TaskId, Pid, S) ->
    S#state{live = (S#state.live)#{TaskId => Pid}, pids = (S#state.pids)#{Pid => TaskId}}.

task_opts(Config) ->
    #{store => maps:get(store, Config),
      retention => maps:get(task_retention, Config),
      idle_timeout => maps:get(task_idle_timeout, Config)}.

in_scope(#{owner := O, tenant := T}, #{owner := O, tenant := T}) -> true;
in_scope(_, _) -> false.

build_config(Opts) ->
    AgentConfig = maps:get(agent_config, Opts, #{}),
    CardCfg0 = maps:get(card, Opts, AgentConfig),
    ExtCfg = maps:get(extended_card, Opts, undefined),
    Caps = #{
        streaming => maps:get(streaming, Opts, true),
        push_notifications => maps:get(push_notifications, Opts, true),
        extended_agent_card => ExtCfg =/= undefined
    },
    maybe
        {ok, Card} ?= beamai_a2a_card:generate(CardCfg0, Caps),
        {ok, ExtCard} ?= case ExtCfg of
            undefined -> {ok, undefined};
            _ -> beamai_a2a_card:generate(maps:merge(CardCfg0, ExtCfg), Caps)
        end,
        {ok, Store} ?= beamai_a2a_store:init(maps:get(store, Opts, {beamai_a2a_store_memory, #{}})),
        {ok, #{
            card => Card,
            card_etag => beamai_a2a_card:etag(Card),
            extended_card => ExtCard,
            capabilities => Caps,
            required_extensions => beamai_a2a_card:required_extensions(Card),
            executor => maps:get(executor, Opts, undefined),
            agent_config => AgentConfig,
            store => Store,
            input_modes => maps:get(<<"defaultInputModes">>, Card),
            output_modes => maps:get(<<"defaultOutputModes">>, Card),
            supported_versions => maps:get(supported_versions, Opts,
                                           [beamai_a2a_types:protocol_version()]),
            blocking_timeout => maps:get(blocking_timeout, Opts, 60000),
            task_retention => maps:get(task_retention, Opts, 60000),
            task_idle_timeout => maps:get(task_idle_timeout, Opts, 300000),
            max_push_configs => maps:get(max_push_configs, Opts, 10),
            allow_private_webhooks => maps:get(allow_private_webhooks, Opts, false)
        }}
    end.
