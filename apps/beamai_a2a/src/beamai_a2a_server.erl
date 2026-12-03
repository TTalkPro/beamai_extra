%%%-------------------------------------------------------------------
%%% @doc A2A 1.0 服务器（注册表）
%%%
%%% 一个 server 进程对应一个对外的 Agent：持有名片、执行器配置与任务注册表。
%%% 它**不处理请求本身**——请求在调用者进程里由 {@link beamai_a2a_handler}
%%% 执行（阻塞等待、流式推送都不占 server），server 只负责建任务、查任务。
%%%
%%% 任务进程与 server 链接：server 退出时任务一并退出；任务退出（保留期到、
%%% 崩溃）时从注册表摘除。
%%%
%%% == 配置 ==
%%%
%%% ```erlang
%%% {ok, Server} = beamai_a2a_server:start_link(#{
%%%     name => my_agent,                       %% 可选，注册名
%%%     card => #{                              %% 名片（见 beamai_a2a_card:generate/2）
%%%         name => <<"Echo">>, description => <<"Echoes">>,
%%%         url => <<"https://agent.example.com/a2a">>
%%%     },
%%%     extended_card => #{...},                %% 可选，认证后可见的扩展名片（覆盖字段）
%%%     executor => fun(Ctx) -> {ok, <<"hi">>} end,   %% 或 {Module, Arg}；缺省用 agent_config
%%%     agent_config => AgentConfig,            %% 缺省执行器的 beamai_agent 配置
%%%     streaming => true,                      %% 能力开关（缺省都开）
%%%     push_notifications => true,
%%%     supported_versions => [<<"1.0">>],
%%%     default_version => undefined,           %% 缺 A2A-Version 头时按此版本（undefined = 按规范视为 0.3）
%%%     blocking_timeout => 60000,              %% 阻塞 SendMessage 最长等待
%%%     task_retention => infinity,             %% 任务到终态后保留多久（毫秒）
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

    %% 注册表
    create_task/2,
    lookup/3,
    list/2
]).

-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2, code_change/3]).

-define(CALL_TIMEOUT, 10000).

-type server() :: pid() | atom().
-type scope() :: #{owner := binary(), tenant := binary() | undefined}.
-export_type([server/0, scope/0]).

-record(entry, {
    pid :: pid(),
    owner :: binary(),
    tenant :: binary() | undefined,
    context_id :: binary()
}).

-record(state, {
    config :: map(),
    tasks = #{} :: #{binary() => #entry{}},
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

%% @doc 运行时配置（handler 每个请求取一次）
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
%% 注册表
%%====================================================================

%% @doc 新建任务进程（尚未运行执行器）
%%
%% Opts：`context_id'、`owner'、`tenant'、`metadata'、`message'。
-spec create_task(server(), map()) -> {ok, binary(), pid()} | {error, term()}.
create_task(Server, Opts) ->
    gen_server:call(Server, {create_task, Opts}, ?CALL_TIMEOUT).

%% @doc 按 ID 查任务（只在调用者的 owner + tenant 范围内）
-spec lookup(server(), binary(), scope()) -> {ok, pid()} | {error, not_found}.
lookup(Server, TaskId, Scope) when is_binary(TaskId) ->
    gen_server:call(Server, {lookup, TaskId, Scope}, ?CALL_TIMEOUT);
lookup(_Server, _TaskId, _Scope) ->
    {error, not_found}.

%% @doc 列出调用者范围内的任务 `[{TaskId, Pid}]'
-spec list(server(), scope()) -> [{binary(), pid()}].
list(Server, Scope) ->
    gen_server:call(Server, {list, Scope}, ?CALL_TIMEOUT).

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

handle_call({create_task, Opts}, _From, #state{config = Config} = S) ->
    TaskOpts = Opts#{retention => maps:get(task_retention, Config)},
    case beamai_a2a_task:start_link(TaskOpts) of
        {ok, Pid} ->
            {ok, TaskId} = beamai_a2a_task:get_id(Pid),
            Entry = #entry{
                pid = Pid,
                owner = maps:get(owner, Opts, <<"anonymous">>),
                tenant = maps:get(tenant, Opts, undefined),
                context_id = maps:get(context_id, Opts)
            },
            {reply, {ok, TaskId, Pid},
             S#state{tasks = (S#state.tasks)#{TaskId => Entry},
                     pids = (S#state.pids)#{Pid => TaskId}}};
        {error, _} = Error ->
            {reply, Error, S}
    end;

handle_call({lookup, TaskId, Scope}, _From, S) ->
    Reply = case maps:get(TaskId, S#state.tasks, undefined) of
        #entry{} = E ->
            case in_scope(E, Scope) of
                true -> {ok, E#entry.pid};
                false -> {error, not_found}
            end;
        undefined ->
            {error, not_found}
    end,
    {reply, Reply, S};

handle_call({list, Scope}, _From, S) ->
    L = [{Id, E#entry.pid} || {Id, E} <- maps:to_list(S#state.tasks), in_scope(E, Scope)],
    {reply, L, S};

handle_call(_Req, _From, S) ->
    {reply, {error, unknown_request}, S}.

handle_cast(_Msg, S) ->
    {noreply, S}.

handle_info({'EXIT', Pid, _Reason}, S) ->
    case maps:take(Pid, S#state.pids) of
        {TaskId, Pids} ->
            beamai_a2a_push:delete_task(TaskId),
            {noreply, S#state{pids = Pids, tasks = maps:remove(TaskId, S#state.tasks)}};
        error ->
            {noreply, S}
    end;
handle_info(_Info, S) ->
    {noreply, S}.

terminate(_Reason, S) ->
    maps:foreach(fun(Pid, _) -> exit(Pid, shutdown) end, S#state.pids),
    ok.

code_change(_OldVsn, S, _Extra) ->
    {ok, S}.

%%====================================================================
%% 内部
%%====================================================================

in_scope(#entry{owner = O, tenant = T}, #{owner := O, tenant := T}) -> true;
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
    case beamai_a2a_card:generate(CardCfg0, Caps) of
        {ok, Card} ->
            Extended = case ExtCfg of
                undefined -> {ok, undefined};
                _ -> beamai_a2a_card:generate(maps:merge(CardCfg0, ExtCfg), Caps)
            end,
            case Extended of
                {ok, ExtCard} ->
                    {ok, #{
                        card => Card,
                        card_etag => beamai_a2a_card:etag(Card),
                        extended_card => ExtCard,
                        capabilities => Caps,
                        required_extensions => beamai_a2a_card:required_extensions(Card),
                        executor => maps:get(executor, Opts, undefined),
                        agent_config => AgentConfig,
                        input_modes => maps:get(<<"defaultInputModes">>, Card),
                        output_modes => maps:get(<<"defaultOutputModes">>, Card),
                        supported_versions => maps:get(supported_versions, Opts,
                                                       [beamai_a2a_types:protocol_version()]),
                        default_version => maps:get(default_version, Opts, undefined),
                        blocking_timeout => maps:get(blocking_timeout, Opts, 60000),
                        task_retention => maps:get(task_retention, Opts, infinity),
                        max_push_configs => maps:get(max_push_configs, Opts, 10),
                        allow_private_webhooks => maps:get(allow_private_webhooks, Opts, false)
                    }};
                Error ->
                    Error
            end;
        Error ->
            Error
    end.
