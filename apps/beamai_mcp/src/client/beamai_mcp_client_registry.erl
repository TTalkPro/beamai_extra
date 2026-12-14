%%%-------------------------------------------------------------------
%%% @doc MCP 客户端注册表
%%%
%%% 统一管理所有 MCP 客户端连接，支持：
%%% - 客户端注册和注销
%%% - 按名称或标签查找客户端
%%% - 自动清理已死亡的客户端
%%% - 列出所有活跃客户端
%%%
%%% == 使用示例 ==
%%%
%%% ```erlang
%%% %% 启动客户端并注册
%%% {ok, Client} = beamai_mcp_client:start_link(Config),
%%% ok = beamai_mcp_client_registry:register(<<"filesystem">>, Client, #{
%%%     server_info => #{name => <<"fs-server">>},
%%%     tags => [file, local]
%%% }),
%%%
%%% %% 按名称查找
%%% {ok, Client} = beamai_mcp_client_registry:get_client(<<"filesystem">>),
%%%
%%% %% 按标签查找
%%% Clients = beamai_mcp_client_registry:get_clients_by_tag(file),
%%%
%%% %% 列出所有客户端
%%% AllClients = beamai_mcp_client_registry:list_clients().
%%%
%%% %% 启动并注册一步到位
%%% {ok, Pid} = beamai_mcp_client_registry:start_and_register(
%%%     <<"filesystem">>, #{transport => stdio, command => <<"npx">>, args => [<<"...">>]}
%%% ),
%%%
%%% %% 内省：某个名字注册了没有、带什么元数据
%%% true = beamai_mcp_client_registry:is_registered(<<"filesystem">>),
%%% {ok, Info} = beamai_mcp_client_registry:get_client_info(<<"filesystem">>),
%%% [Pid] = beamai_mcp_client_registry:list_client_pids().
%%% ```
%%%
%%% == 服务器池：不可达冷却 + 客户端作用域 ==
%%%
%%% register_server/3 只登记连接配置，用到时才连（`with_server/2'、
%%% `call_server_tool/3,4'）：
%%%
%%% - **冷却**：连不上（握手失败、调用时传输层断开——不是 server 回的 JSON-RPC
%%%   错误）⇒ 该 server 标成不可达 `cooldown_ms'（缺省 30000）；冷却期内的调用
%%%   直接回 `{error, {cooling_down, Name, RemainingMs, LastError}}'，不再碰网络。
%%%   冷却过后下一次调用再试。
%%% - **作用域** `client_scope'：`shared'（缺省，每个 server 一个长连接客户端，
%%%   掉线后下次调用重连）或 `per_call'（每次调用新建、连、调、停——给按请求
%%%   鉴权 / 无状态网关）。
%%%
%%% ```erlang
%%% ok = beamai_mcp_client_registry:register_server(<<"fs">>, ClientConfig,
%%%          #{cooldown_ms => 10000, client_scope => shared}),
%%% {ok, Result} = beamai_mcp_client_registry:call_server_tool(
%%%                    <<"fs">>, <<"read_file">>, #{<<"path">> => <<"/tmp/a">>}).
%%% ```
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_mcp_client_registry).

-behaviour(gen_server).

%%====================================================================
%% API 导出
%%====================================================================

-export([
    start_link/0,
    stop/0
]).

%% 注册管理
-export([
    register/2,
    register/3,
    unregister/1,
    is_registered/1
]).

%% 查询
-export([
    get_client/1,
    get_client_info/1,
    list_clients/0,
    list_client_pids/0,
    get_clients_by_tag/1,
    count/0
]).

%% 便捷函数：启动并注册
-export([
    start_and_register/2,
    start_and_register/3
]).

%% 服务器池（懒连接 + 不可达冷却 + 客户端作用域）
-export([
    register_server/2,
    register_server/3,
    unregister_server/1,
    with_server/2,
    call_server_tool/3,
    call_server_tool/4,
    server_status/1
]).

%%====================================================================
%% gen_server 回调
%%====================================================================

-export([
    init/1,
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    terminate/2,
    code_change/3
]).

%%====================================================================
%% 类型定义
%%====================================================================

-type client_name() :: binary() | atom().
-type client_info() :: #{
    pid := pid(),
    name := client_name(),
    registered_at := integer(),
    server_info => map(),
    tags => [atom()],
    metadata => map()
}.

-export_type([client_name/0, client_info/0]).

%%====================================================================
%% 宏定义
%%====================================================================

-define(SERVER, ?MODULE).
-define(TABLE, beamai_mcp_clients).
-define(DEFAULT_COOLDOWN_MS, 30000).
-define(DEFAULT_CONNECT_TIMEOUT, 10000).

%%====================================================================
%% API 函数
%%====================================================================

%% @doc 启动注册表服务
-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?SERVER}, ?MODULE, [], []).

%% @doc 停止注册表服务
-spec stop() -> ok.
stop() ->
    gen_server:stop(?SERVER).

%% @doc 注册 MCP 客户端（简单版本）
-spec register(client_name(), pid()) -> ok | {error, term()}.
register(Name, Pid) ->
    register(Name, Pid, #{}).

%% @doc 注册 MCP 客户端（带元数据）
%%
%% Opts:
%% - server_info: MCP 服务器信息
%% - tags: 标签列表，用于分类查找
%% - metadata: 其他元数据
-spec register(client_name(), pid(), map()) -> ok | {error, term()}.
register(Name, Pid, Opts) when is_pid(Pid) ->
    gen_server:call(?SERVER, {register, Name, Pid, Opts}).

%% @doc 注销 MCP 客户端
-spec unregister(client_name() | pid()) -> ok | {error, not_found}.
unregister(NameOrPid) ->
    gen_server:call(?SERVER, {unregister, NameOrPid}).

%% @doc 检查客户端是否已注册
-spec is_registered(client_name() | pid()) -> boolean().
is_registered(NameOrPid) ->
    gen_server:call(?SERVER, {is_registered, NameOrPid}).

%% @doc 按名称获取客户端 PID
-spec get_client(client_name()) -> {ok, pid()} | {error, not_found}.
get_client(Name) ->
    gen_server:call(?SERVER, {get_client, Name}).

%% @doc 获取客户端完整信息
-spec get_client_info(client_name() | pid()) -> {ok, client_info()} | {error, not_found}.
get_client_info(NameOrPid) ->
    gen_server:call(?SERVER, {get_client_info, NameOrPid}).

%% @doc 列出所有客户端信息
-spec list_clients() -> [client_info()].
list_clients() ->
    gen_server:call(?SERVER, list_clients).

%% @doc 列出所有客户端 PID
-spec list_client_pids() -> [pid()].
list_client_pids() ->
    gen_server:call(?SERVER, list_client_pids).

%% @doc 按标签获取客户端
-spec get_clients_by_tag(atom()) -> [client_info()].
get_clients_by_tag(Tag) ->
    gen_server:call(?SERVER, {get_clients_by_tag, Tag}).

%% @doc 获取注册的客户端数量
-spec count() -> non_neg_integer().
count() ->
    gen_server:call(?SERVER, count).

%% @doc 启动 MCP 客户端并自动注册
-spec start_and_register(client_name(), map()) -> {ok, pid()} | {error, term()}.
start_and_register(Name, ClientConfig) ->
    start_and_register(Name, ClientConfig, #{}).

%% @doc 启动 MCP 客户端并自动注册（带元数据）
-spec start_and_register(client_name(), map(), map()) -> {ok, pid()} | {error, term()}.
start_and_register(Name, ClientConfig, RegistryOpts) ->
    case beamai_mcp_client:start_link(ClientConfig) of
        {ok, Pid} ->
            case register(Name, Pid, RegistryOpts) of
                ok -> {ok, Pid};
                {error, Reason} ->
                    %% 注册失败，停止客户端
                    beamai_mcp_client:stop(Pid),
                    {error, {register_failed, Reason}}
            end;
        {error, Reason} ->
            {error, {start_failed, Reason}}
    end.

%% @doc 登记一个懒连接的 MCP server（缺省 shared 作用域、30 秒冷却）。
-spec register_server(client_name(), map()) -> ok | {error, term()}.
register_server(Name, ClientConfig) ->
    register_server(Name, ClientConfig, #{}).

%% @doc 登记一个懒连接的 MCP server。
%%
%% Opts：`cooldown_ms'（缺省 30000）、`client_scope'（`shared' | `per_call'，
%% 缺省 shared）、`connect_timeout'（握手等待，缺省 10000）。
-spec register_server(client_name(), map(), map()) -> ok | {error, term()}.
register_server(Name, ClientConfig, Opts) when is_map(ClientConfig), is_map(Opts) ->
    case maps:get(client_scope, Opts, shared) of
        Scope when Scope =:= shared; Scope =:= per_call ->
            gen_server:call(?SERVER, {register_server, Name, ClientConfig,
                                      Opts#{client_scope => Scope}});
        Other ->
            {error, {invalid_client_scope, Other}}
    end.

%% @doc 注销池里的 server（shared 客户端随之停掉）。
-spec unregister_server(client_name()) -> ok | {error, not_found}.
unregister_server(Name) ->
    gen_server:call(?SERVER, {unregister_server, Name}).

%% @doc 按作用域拿一个已连接的客户端跑 Fun。
%%
%% 冷却中 ⇒ `{error, {cooling_down, Name, RemainingMs, LastError}}'；连不上 ⇒
%% `{error, {connection_failed, Reason}}' 并进入冷却。Fun 的结果若是传输层
%% 失败（`{error, {connection_failed | not_connected, _}}'）同样进入冷却；
%% server 回的 JSON-RPC 错误说明它活着，不冷却。
-spec with_server(client_name(), fun((pid()) -> term())) -> term().
with_server(Name, Fun) when is_function(Fun, 1) ->
    case gen_server:call(?SERVER, {checkout_server, Name}) of
        {ok, Pid} ->
            run_on_client(Name, shared, Pid, Fun);
        {start, Config, Scope, Timeout} ->
            case start_pool_client(Config, Timeout) of
                {ok, Pid} when Scope =:= per_call ->
                    try
                        run_on_client(Name, per_call, Pid, Fun)
                    after
                        stop_pool_client(Pid)
                    end;
                {ok, Pid} ->
                    case gen_server:call(?SERVER, {server_up, Name, Pid}) of
                        {ok, Pid} ->
                            run_on_client(Name, shared, Pid, Fun);
                        {ok, Existing} ->
                            %% 并发起了两个：用先登记的那个，停掉自己的
                            stop_pool_client(Pid),
                            run_on_client(Name, shared, Existing, Fun);
                        {error, _} = Error ->
                            stop_pool_client(Pid),
                            Error
                    end;
                {error, Reason} ->
                    gen_server:call(?SERVER, {server_down, Name, undefined,
                                              Reason}),
                    {error, {connection_failed, Reason}}
            end;
        {error, _} = Error ->
            Error
    end.

%% @doc 经池调用工具（缺省工具超时）。
-spec call_server_tool(client_name(), binary(), map()) -> {ok, term()} | {error, term()}.
call_server_tool(Name, Tool, Args) ->
    call_server_tool(Name, Tool, Args, 60000).

%% @doc 经池调用工具（指定超时）。
-spec call_server_tool(client_name(), binary(), map(), timeout()) -> {ok, term()} | {error, term()}.
call_server_tool(Name, Tool, Args, Timeout) ->
    with_server(Name, fun(Pid) ->
        beamai_mcp_client:call_tool(Pid, Tool, Args, Timeout)
    end).

%% @doc 池里某个 server 的状态：`idle'（未连）/ `up' / `cooling_down'。
-spec server_status(client_name()) -> {ok, map()} | {error, not_found}.
server_status(Name) ->
    gen_server:call(?SERVER, {server_status, Name}).

%% @private 跑 Fun；传输层失败 ⇒ 标记冷却（shared 客户端随之丢弃）。
run_on_client(Name, Scope, Pid, Fun) ->
    Result = try Fun(Pid)
             catch
                 exit:{noproc, _} -> {error, {connection_failed, noproc}};
                 exit:{{shutdown, _} = R, _} -> {error, {connection_failed, R}};
                 exit:{normal, _} -> {error, {connection_failed, normal}}
             end,
    case transport_failure(Result) of
        {true, Reason} ->
            Down = case Scope of
                shared -> Pid;
                per_call -> undefined
            end,
            gen_server:call(?SERVER, {server_down, Name, Down, Reason});
        false ->
            ok
    end,
    Result.

transport_failure({error, {connection_failed, Reason}}) -> {true, Reason};
transport_failure({error, {not_connected, Reason}}) -> {true, Reason};
transport_failure(_) -> false.

start_pool_client(Config, Timeout) ->
    case beamai_mcp_client_sup:start_client(Config#{auto_connect => true}) of
        {ok, Pid} ->
            case catch beamai_mcp_client:await_connected(Pid, Timeout) of
                ok -> {ok, Pid};
                {error, {connection_failed, Reason}} ->
                    stop_pool_client(Pid),
                    {error, Reason};
                {error, Reason} ->
                    stop_pool_client(Pid),
                    {error, Reason};
                {'EXIT', Reason} ->
                    stop_pool_client(Pid),
                    {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

stop_pool_client(Pid) ->
    catch beamai_mcp_client_sup:stop_client(Pid),
    ok.

%%====================================================================
%% gen_server 回调
%%====================================================================

-record(state, {
    clients :: #{client_name() => client_info()},
    pid_to_name :: #{pid() => client_name()},
    %% 服务器池：Name => #{config, cooldown_ms, client_scope, connect_timeout,
    %% client => pid() | undefined, down_until => integer() | undefined,
    %% last_error => term()}
    servers = #{} :: #{client_name() => map()}
}).

init([]) ->
    %% 创建 ETS 表用于快速查找（可选优化）
    State = #state{
        clients = #{},
        pid_to_name = #{}
    },
    {ok, State}.

handle_call({register_server, Name, Config, Opts}, _From,
            #state{servers = Servers} = State) ->
    case maps:is_key(Name, Servers) of
        true ->
            {reply, {error, {already_registered, Name}}, State};
        false ->
            Entry = #{
                config => Config,
                cooldown_ms => maps:get(cooldown_ms, Opts, ?DEFAULT_COOLDOWN_MS),
                client_scope => maps:get(client_scope, Opts, shared),
                connect_timeout => maps:get(connect_timeout, Opts,
                                            ?DEFAULT_CONNECT_TIMEOUT),
                client => undefined,
                down_until => undefined,
                last_error => undefined
            },
            {reply, ok, State#state{servers = Servers#{Name => Entry}}}
    end;

handle_call({unregister_server, Name}, _From, #state{servers = Servers} = State) ->
    case maps:take(Name, Servers) of
        {#{client := Pid}, Rest} ->
            case is_pid(Pid) of
                true -> stop_pool_client(Pid);
                false -> ok
            end,
            {reply, ok, State#state{servers = Rest}};
        error ->
            {reply, {error, not_found}, State}
    end;

handle_call({checkout_server, Name}, _From, #state{servers = Servers} = State) ->
    case maps:find(Name, Servers) of
        error ->
            {reply, {error, not_found}, State};
        {ok, Entry} ->
            Now = erlang:monotonic_time(millisecond),
            #{down_until := Until, client := Client, client_scope := Scope,
              config := Config, connect_timeout := Timeout,
              last_error := LastError} = Entry,
            if
                is_integer(Until), Until > Now ->
                    {reply, {error, {cooling_down, Name, Until - Now,
                                     LastError}}, State};
                Scope =:= shared, is_pid(Client) ->
                    case is_process_alive(Client) of
                        true ->
                            {reply, {ok, Client}, State};
                        false ->
                            Entry1 = Entry#{client => undefined},
                            {reply, {start, Config, Scope, Timeout},
                             State#state{servers = Servers#{Name => Entry1}}}
                    end;
                true ->
                    {reply, {start, Config, Scope, Timeout}, State}
            end
    end;

handle_call({server_up, Name, Pid}, _From, #state{servers = Servers} = State) ->
    case maps:find(Name, Servers) of
        error ->
            {reply, {error, not_found}, State};
        {ok, #{client := Existing}} when is_pid(Existing) ->
            case is_process_alive(Existing) of
                true -> {reply, {ok, Existing}, State};
                false -> {reply, {ok, Pid}, put_client(Name, Pid, State)}
            end;
        {ok, _} ->
            {reply, {ok, Pid}, put_client(Name, Pid, State)}
    end;

handle_call({server_down, Name, Pid, Reason}, _From,
            #state{servers = Servers} = State) ->
    case maps:find(Name, Servers) of
        error ->
            {reply, ok, State};
        {ok, #{cooldown_ms := Cooldown, client := Client} = Entry} ->
            logger:warning("MCP server ~p unreachable, cooling down ~p ms: ~p",
                           [Name, Cooldown, Reason]),
            Client1 = case Pid =/= undefined andalso Client =:= Pid of
                true -> stop_pool_client(Pid), undefined;
                false -> Client
            end,
            Entry1 = Entry#{
                client => Client1,
                down_until => erlang:monotonic_time(millisecond) + Cooldown,
                last_error => Reason
            },
            {reply, ok, State#state{servers = Servers#{Name => Entry1}}}
    end;

handle_call({server_status, Name}, _From, #state{servers = Servers} = State) ->
    case maps:find(Name, Servers) of
        error ->
            {reply, {error, not_found}, State};
        {ok, #{down_until := Until, client := Client, client_scope := Scope,
               last_error := LastError}} ->
            Now = erlang:monotonic_time(millisecond),
            Status = if
                is_integer(Until), Until > Now -> cooling_down;
                is_pid(Client) -> up;
                true -> idle
            end,
            Remaining = case Status of
                cooling_down -> Until - Now;
                _ -> 0
            end,
            {reply, {ok, #{status => Status, client_scope => Scope,
                           cooldown_remaining_ms => Remaining,
                           last_error => LastError}}, State}
    end;

handle_call({register, Name, Pid, Opts}, _From, State) ->
    #state{clients = Clients, pid_to_name = PidToName} = State,

    %% 检查名称是否已存在
    case maps:is_key(Name, Clients) of
        true ->
            {reply, {error, {already_registered, Name}}, State};
        false ->
            %% 监控客户端进程
            erlang:monitor(process, Pid),

            %% 构建客户端信息
            Info = #{
                pid => Pid,
                name => Name,
                registered_at => erlang:system_time(millisecond),
                server_info => maps:get(server_info, Opts, #{}),
                tags => maps:get(tags, Opts, []),
                metadata => maps:get(metadata, Opts, #{})
            },

            NewState = State#state{
                clients = Clients#{Name => Info},
                pid_to_name = PidToName#{Pid => Name}
            },
            {reply, ok, NewState}
    end;

handle_call({unregister, NameOrPid}, _From, State) ->
    case do_unregister(NameOrPid, State) of
        {ok, NewState} ->
            {reply, ok, NewState};
        {error, Reason} ->
            {reply, {error, Reason}, State}
    end;

handle_call({is_registered, Name}, _From, #state{clients = Clients} = State)
  when is_binary(Name); is_atom(Name) ->
    {reply, maps:is_key(Name, Clients), State};

handle_call({is_registered, Pid}, _From, #state{pid_to_name = PidToName} = State)
  when is_pid(Pid) ->
    {reply, maps:is_key(Pid, PidToName), State};

handle_call({get_client, Name}, _From, #state{clients = Clients} = State) ->
    Result = case maps:find(Name, Clients) of
        {ok, #{pid := Pid}} ->
            %% 验证进程还活着
            case is_process_alive(Pid) of
                true -> {ok, Pid};
                false -> {error, not_found}
            end;
        error ->
            {error, not_found}
    end,
    {reply, Result, State};

handle_call({get_client_info, Name}, _From, #state{clients = Clients} = State)
  when is_binary(Name); is_atom(Name) ->
    Result = case maps:find(Name, Clients) of
        {ok, Info} -> {ok, Info};
        error -> {error, not_found}
    end,
    {reply, Result, State};

handle_call({get_client_info, Pid}, _From, State)
  when is_pid(Pid) ->
    #state{clients = Clients, pid_to_name = PidToName} = State,
    Result = case maps:find(Pid, PidToName) of
        {ok, Name} ->
            case maps:find(Name, Clients) of
                {ok, Info} -> {ok, Info};
                error -> {error, not_found}
            end;
        error ->
            {error, not_found}
    end,
    {reply, Result, State};

handle_call(list_clients, _From, #state{clients = Clients} = State) ->
    %% 过滤掉已死亡的客户端
    ActiveClients = maps:filter(fun(_Name, #{pid := Pid}) ->
        is_process_alive(Pid)
    end, Clients),
    {reply, maps:values(ActiveClients), State};

handle_call(list_client_pids, _From, #state{clients = Clients} = State) ->
    Pids = [Pid || #{pid := Pid} <- maps:values(Clients), is_process_alive(Pid)],
    {reply, Pids, State};

handle_call({get_clients_by_tag, Tag}, _From, #state{clients = Clients} = State) ->
    Filtered = maps:filter(fun(_Name, #{pid := Pid, tags := Tags}) ->
        is_process_alive(Pid) andalso lists:member(Tag, Tags)
    end, Clients),
    {reply, maps:values(Filtered), State};

handle_call(count, _From, #state{clients = Clients} = State) ->
    %% 只计算活跃的客户端
    Count = maps:fold(fun(_Name, #{pid := Pid}, Acc) ->
        case is_process_alive(Pid) of
            true -> Acc + 1;
            false -> Acc
        end
    end, 0, Clients),
    {reply, Count, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

%% @doc 处理客户端进程退出
handle_info({'DOWN', _MonitorRef, process, Pid, _Reason}, State0) ->
    %% 池里的 shared 客户端死了：清掉，下次调用重连
    State = clear_pool_client(Pid, State0),
    %% 自动清理已死亡的客户端
    case do_unregister(Pid, State) of
        {ok, NewState} ->
            logger:info("MCP 客户端已断开连接并自动注销: ~p", [Pid]),
            {noreply, NewState};
        {error, _} ->
            {noreply, State}
    end;

handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, _State) ->
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%====================================================================
%% 内部函数
%%====================================================================

%% @private 池里登记 shared 客户端并监控它。
put_client(Name, Pid, #state{servers = Servers} = State) ->
    erlang:monitor(process, Pid),
    Entry = maps:get(Name, Servers),
    State#state{servers = Servers#{Name => Entry#{client => Pid,
                                                  down_until => undefined}}}.

clear_pool_client(Pid, #state{servers = Servers} = State) ->
    State#state{servers = maps:map(fun(_Name, #{client := C} = E) when C =:= Pid ->
                                           E#{client => undefined};
                                      (_Name, E) -> E
                                   end, Servers)}.

%% @private 执行注销操作
-spec do_unregister(client_name() | pid(), #state{}) ->
    {ok, #state{}} | {error, not_found}.
do_unregister(Name, #state{clients = Clients, pid_to_name = PidToName} = State)
  when is_binary(Name); is_atom(Name) ->
    case maps:find(Name, Clients) of
        {ok, #{pid := Pid}} ->
            NewState = State#state{
                clients = maps:remove(Name, Clients),
                pid_to_name = maps:remove(Pid, PidToName)
            },
            {ok, NewState};
        error ->
            {error, not_found}
    end;

do_unregister(Pid, #state{pid_to_name = PidToName} = State)
  when is_pid(Pid) ->
    case maps:find(Pid, PidToName) of
        {ok, Name} ->
            do_unregister(Name, State);
        error ->
            {error, not_found}
    end.
