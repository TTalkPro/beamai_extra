%%%-------------------------------------------------------------------
%%% @doc MCP 服务器
%%%
%%% 使用 gen_server 实现 MCP 服务器会话管理。
%%% 每个服务器实例处理一个客户端连接。
%%%
%%% == 功能概述 ==
%%%
%%% - 处理客户端的初始化请求
%%% - 提供工具、资源、提示列表
%%% - 执行工具调用
%%% - 读取资源
%%% - 管理资源订阅
%%%
%%% == 使用示例 ==
%%%
%%% ```erlang
%%% %% 在 Cowboy handler 中启动服务器实例
%%% {ok, Pid} = beamai_mcp_server:start_link(#{
%%%     tools => [
%%%         beamai_mcp_types:make_tool(
%%%             <<"echo">>,
%%%             <<"Echo the input">>,
%%%             #{type => object, properties => #{text => #{type => string}}},
%%%             fun(#{<<"text">> := Text}) -> {ok, Text} end
%%%         )
%%%     ],
%%%     resources => [],
%%%     prompts => [],
%%%     server_info => #{name => <<"my-server">>, version => <<"1.0">>}
%%% }).
%%%
%%% %% 处理请求
%%% Response = beamai_mcp_server:handle_request(Pid, RequestJson).
%%% ```
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_mcp_server).

-behaviour(gen_server).

-include("beamai_mcp.hrl").

%%====================================================================
%% API 导出
%%====================================================================

-export([
    start_link/1,
    stop/1,
    handle_request/2,
    handle_notification/2,
    register_tool/2,
    register_resource/2,
    register_prompt/2,
    unregister_tool/2,
    unregister_resource/2,
    unregister_prompt/2,
    get_session/1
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


-record(state, {
    %% 服务器配置
    server_info :: map(),
    server_capabilities :: #mcp_server_capabilities{},
    %% 会话信息
    session :: #mcp_session{} | undefined,
    initialized = false :: boolean(),
    %% 原语注册
    tools = #{} :: #{binary() => #mcp_tool{}},
    resources = #{} :: #{binary() => #mcp_resource{}},
    resource_templates = [] :: [#mcp_resource_template{}],
    prompts = #{} :: #{binary() => #mcp_prompt{}},
    %% 订阅管理
    subscriptions = #{} :: #{binary() => [pid()]},
    %% Conservative 2026 cache policy; families opt into real hints.
    cache_policy = #{} :: #{atom() => {non_neg_integer(), public | private}},
    %% MRTR is disabled unless the host supplies a non-empty signing key.
    request_state_key = undefined :: binary() | undefined,
    request_state_ttl = 300000 :: pos_integer(),
    %% Official Tasks and Skills extensions. Tasks default to an in-memory
    %% store linked to this server; skills are immutable once loaded.
    task_store :: pid() | undefined,
    skills = #{} :: #{binary() => #mcp_skill{}}
}).

%%====================================================================
%% API 函数
%%====================================================================

%% @doc 启动 MCP 服务器实例
%%
%% @param Config 服务器配置
%% @returns {ok, Pid} | {error, Reason}
-spec start_link(map()) -> {ok, pid()} | {error, term()}.
start_link(Config) ->
    gen_server:start_link(?MODULE, Config, []).

%% @doc 停止服务器
-spec stop(pid()) -> ok.
stop(Pid) ->
    gen_server:stop(Pid).

%% @doc 处理 JSON-RPC 请求
%%
%% @param Pid 服务器进程
%% @param Request JSON 请求（binary 或已解码的 map）
%% @returns {ok, Response} | {error, Reason}
%% 返回 {ok, no_response} 表示无响应体（批处理内全是通知）——调用方应回 202/204。
-spec handle_request(pid(), binary() | map() | {batch, [map()]}) ->
    {ok, binary() | no_response} | {error, term()}.
handle_request(Pid, Request) when is_binary(Request) ->
    case beamai_mcp_jsonrpc:decode(Request) of
        {ok, Decoded} ->
            handle_request(Pid, Decoded);
        {error, _} = Error ->
            Error
    end;
handle_request(Pid, {batch, _} = Request) ->
    gen_server:call(Pid, {handle_request, Request});
handle_request(Pid, Request) when is_map(Request) ->
    gen_server:call(Pid, {handle_request, Request}).

%% @doc 处理 JSON-RPC 通知
-spec handle_notification(pid(), binary() | map()) -> ok.
handle_notification(Pid, Notification) when is_binary(Notification) ->
    case beamai_mcp_jsonrpc:decode(Notification) of
        {ok, Decoded} ->
            handle_notification(Pid, Decoded);
        {error, _} ->
            ok
    end;
handle_notification(Pid, Notification) when is_map(Notification) ->
    gen_server:cast(Pid, {handle_notification, Notification}).

%% @doc 注册工具
-spec register_tool(pid(), #mcp_tool{}) -> ok.
register_tool(Pid, Tool) ->
    gen_server:call(Pid, {register_tool, Tool}).

%% @doc 注册资源
-spec register_resource(pid(), #mcp_resource{}) -> ok.
register_resource(Pid, Resource) ->
    gen_server:call(Pid, {register_resource, Resource}).

%% @doc 注册提示
-spec register_prompt(pid(), #mcp_prompt{}) -> ok.
register_prompt(Pid, Prompt) ->
    gen_server:call(Pid, {register_prompt, Prompt}).

%% @doc 注销工具
-spec unregister_tool(pid(), binary()) -> ok.
unregister_tool(Pid, Name) ->
    gen_server:call(Pid, {unregister_tool, Name}).

%% @doc 注销资源
-spec unregister_resource(pid(), binary()) -> ok.
unregister_resource(Pid, Uri) ->
    gen_server:call(Pid, {unregister_resource, Uri}).

%% @doc 注销提示
-spec unregister_prompt(pid(), binary()) -> ok.
unregister_prompt(Pid, Name) ->
    gen_server:call(Pid, {unregister_prompt, Name}).

%% @doc 获取会话信息
-spec get_session(pid()) -> {ok, #mcp_session{}} | {error, not_initialized}.
get_session(Pid) ->
    gen_server:call(Pid, get_session).

%%====================================================================
%% gen_server 回调
%%====================================================================

init(Config) ->
    ServerInfo = maps:get(server_info, Config, #{
        <<"name">> => <<"erlang-mcp-server">>,
        <<"version">> => <<"0.1.0">>
    }),

    %% 初始化工具
    Tools = lists:foldl(fun(#mcp_tool{name = Name} = Tool, Acc) ->
        Acc#{Name => Tool}
    end, #{}, maps:get(tools, Config, [])),

    %% 初始化资源
    Resources = lists:foldl(fun(#mcp_resource{uri = Uri} = Res, Acc) ->
        Acc#{Uri => Res}
    end, #{}, maps:get(resources, Config, [])),

    %% 初始化提示
    Prompts = lists:foldl(fun(#mcp_prompt{name = Name} = Prompt, Acc) ->
        Acc#{Name => Prompt}
    end, #{}, maps:get(prompts, Config, [])),

    %% 计算能力
    Capabilities = #mcp_server_capabilities{
        tools = map_size(Tools) > 0,
        resources = map_size(Resources) > 0,
        prompts = map_size(Prompts) > 0,
        logging = maps:get(logging, Config, false),
        extensions = maps:get(extensions, Config, #{})
    },

    %% A task store passed from the host belongs to the host lifecycle.
    TaskStore = case maps:get(task_store, Config, undefined) of
        Pid when is_pid(Pid) -> Pid;
        _ ->
            {ok, Store} = beamai_mcp_task_store:start_link(),
            Store
    end,
    Skills = case maps:get(skills_dir, Config, undefined) of
        undefined ->
            #{};
        SkillsDir ->
            case beamai_mcp_skills:load(SkillsDir,
                                        maps:get(skills_page_size, Config,
                                                 100)) of
                {ok, Catalog} -> Catalog;
                {error, Reason} -> erlang:error({invalid_skills_catalog,
                                                 Reason})
            end
    end,
    State = #state{
        server_info = ServerInfo,
        server_capabilities = Capabilities,
        tools = Tools,
        resources = Resources,
        prompts = Prompts,
        cache_policy = maps:get(cache_policy, Config, #{}),
        request_state_key = maps:get(request_state_key, Config, undefined),
        request_state_ttl = maps:get(request_state_ttl, Config, 300000),
        task_store = TaskStore,
        skills = Skills
    },
    {ok, State}.

handle_call({handle_request, Request}, _From, State) ->
    {Response, NewState} = do_handle_request(Request, State),
    {reply, {ok, Response}, NewState};

handle_call({register_tool, #mcp_tool{name = Name} = Tool}, _From,
            #state{tools = Tools} = State) ->
    NewTools = Tools#{Name => Tool},
    NewState = update_capabilities(State#state{tools = NewTools}),
    {reply, ok, NewState};

handle_call({register_resource, #mcp_resource{uri = Uri} = Resource}, _From,
            #state{resources = Resources} = State) ->
    NewResources = Resources#{Uri => Resource},
    NewState = update_capabilities(State#state{resources = NewResources}),
    {reply, ok, NewState};

handle_call({register_prompt, #mcp_prompt{name = Name} = Prompt}, _From,
            #state{prompts = Prompts} = State) ->
    NewPrompts = Prompts#{Name => Prompt},
    NewState = update_capabilities(State#state{prompts = NewPrompts}),
    {reply, ok, NewState};

handle_call({unregister_tool, Name}, _From, #state{tools = Tools} = State) ->
    NewTools = maps:remove(Name, Tools),
    NewState = update_capabilities(State#state{tools = NewTools}),
    {reply, ok, NewState};

handle_call({unregister_resource, Uri}, _From, #state{resources = Resources} = State) ->
    NewResources = maps:remove(Uri, Resources),
    NewState = update_capabilities(State#state{resources = NewResources}),
    {reply, ok, NewState};

handle_call({unregister_prompt, Name}, _From, #state{prompts = Prompts} = State) ->
    NewPrompts = maps:remove(Name, Prompts),
    NewState = update_capabilities(State#state{prompts = NewPrompts}),
    {reply, ok, NewState};

handle_call(get_session, _From, #state{session = undefined} = State) ->
    {reply, {error, not_initialized}, State};
handle_call(get_session, _From, #state{session = Session} = State) ->
    {reply, {ok, Session}, State};

handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast({handle_notification, Notification}, State) ->
    NewState = do_handle_notification(Notification, State),
    {noreply, NewState};

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, _State) ->
    ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%====================================================================
%% 内部函数 - 请求处理
%%====================================================================

%% @private 处理请求（单个或批处理），产出可直接作为 HTTP body 的 binary
%%          （或 no_response 表示无响应体）。
%%
%% 单个请求：产出一个响应对象的 JSON。
%% 批处理（JSON-RPC 2.0）：逐个处理，收集有响应的对象（通知不产生响应），
%%   最后**一次性**编码为 JSON 数组——关键是先收集 map 再统一 encode，
%%   若每个响应先各自编码成 binary 再塞进数组，数组元素会被二次编码成字符串。
%% 空数组 / 全是通知：按规范分别为 invalid_request / 无响应体。
do_handle_request({batch, []}, State) ->
    %% 空批处理数组是非法请求
    {beamai_mcp_jsonrpc:invalid_request(null), State};
do_handle_request({batch, Requests}, State) ->
    {RevResponses, NewState} =
        lists:foldl(
          fun(Req, {Acc, S}) ->
              case build_response(Req, S) of
                  {no_response, S1} -> {Acc, S1};
                  {RespMap, S1} -> {[RespMap | Acc], S1}
              end
          end, {[], State}, Requests),
    case RevResponses of
        [] -> {no_response, NewState};   %% 全是通知：无响应体，调用方回 202/204
        _  -> {beamai_utils:encode_json(lists:reverse(RevResponses)), NewState}
    end;
do_handle_request(Request, State) ->
    case build_response(Request, State) of
        {no_response, NewState} -> {no_response, NewState};
        {RespMap, NewState} -> {beamai_utils:encode_json(RespMap), NewState}
    end.

%% @private 处理单个请求，产出响应 **map**（通知返回 no_response，均不编码）。
%%          编码由 do_handle_request 在边界统一完成，使批处理能一次性编码为数组。
build_response(#{<<"id">> := Id, <<"method">> := Method} = Req, State) ->
    Params = maps:get(<<"params">>, Req, #{}),
    case beamai_mcp_protocol:request_context(Req) of
        {ok, Era} when Era =:= legacy; is_map(Era) ->
            case beamai_mcp_protocol:log_filter(Era) of
                {ok, _LogFilter} ->
                    case dispatch_method(Method, Params, Id, Era, State) of
                        {ok, Result, NewState} ->
                            {response_map(Id,
                                          modernize_result(Era, Method,
                                                           Result, State)),
                             NewState};
                        {error, Code, Message, NewState} ->
                            {beamai_jsonrpc:custom_error(
                                 Id, Code, Message, null), NewState};
                        {error, Code, Message, Data, NewState} ->
                            {beamai_jsonrpc:custom_error(
                                 Id, Code, Message, Data), NewState}
                    end;
                {error, invalid_log_level} ->
                    {beamai_jsonrpc:invalid_params(
                        Id, <<"Invalid modern request log level">>), State}
            end;
        {error, invalid_envelope} ->
            {beamai_jsonrpc:invalid_params(
                Id, <<"Invalid modern protocol envelope">>), State};
        {error, unsupported_protocol_version, Version} ->
            {beamai_mcp_protocol:modern_error(
                 Id, unsupported_protocol_version,
                 <<"Unsupported protocol version">>,
                 #{<<"supported">> => ?MCP_MODERN_SUPPORTED_VERSIONS,
                   <<"received">> => Version}), State}
    end;
build_response(#{<<"method">> := _} = Notification, State) ->
    %% 批处理中的通知（有 method 无 id）：执行副作用，不产生响应
    NewState = do_handle_notification(Notification, State),
    {no_response, NewState};
build_response(#{<<"id">> := Id}, State) ->
    {beamai_jsonrpc:invalid_request(Id), State};
build_response(_, State) ->
    {beamai_jsonrpc:invalid_request(null), State}.

%% @private JSON-RPC 成功响应 map（beamai_jsonrpc 只提供 binary 版 encode_response）
response_map(Id, Result) ->
    #{<<"jsonrpc">> => <<"2.0">>, <<"id">> => Id, <<"result">> => Result}.

%% @private 方法分发；Era 是 legacy atom 或 modern envelope map。
dispatch_method(?MCP_METHOD_SERVER_DISCOVER, _Params, _Id, Era, State)
  when is_map(Era) ->
    handle_server_discover(State);
dispatch_method(?MCP_METHOD_INITIALIZE, Params, _Id, legacy, State) ->
    handle_initialize(Params, State);
dispatch_method(?MCP_METHOD_PING, _Params, _Id, legacy, State) ->
    {ok, #{}, State};
dispatch_method(_Method, _Params, _Id, legacy, #state{initialized = false} = State) ->
    {error, ?MCP_ERROR_INVALID_REQUEST, <<"Server not initialized">>, State};
dispatch_method(?MCP_METHOD_TOOLS_LIST, Params, _Id, _Era, State) ->
    handle_tools_list(Params, State);
dispatch_method(?MCP_METHOD_TOOLS_CALL, Params, _Id, Era, State) ->
    handle_tools_call(Params, State, Era);
dispatch_method(?MCP_METHOD_TASKS_GET, Params, _Id, Era, State)
  when is_map(Era) ->
    require_extension(?MCP_EXTENSION_TASKS, Era, State,
                      fun() -> handle_task_get(Params, State) end);
dispatch_method(?MCP_METHOD_TASKS_UPDATE, Params, _Id, Era, State)
  when is_map(Era) ->
    require_extension(?MCP_EXTENSION_TASKS, Era, State,
                      fun() -> handle_task_update(Params, State) end);
dispatch_method(?MCP_METHOD_TASKS_CANCEL, Params, _Id, Era, State)
  when is_map(Era) ->
    require_extension(?MCP_EXTENSION_TASKS, Era, State,
                      fun() -> handle_task_cancel(Params, State) end);
dispatch_method(?MCP_METHOD_SKILLS_LIST, Params, _Id, Era, State)
  when is_map(Era) ->
    require_extension(?MCP_EXTENSION_SKILLS, Era, State,
                      fun() -> handle_skills_list(Params, State) end);
dispatch_method(?MCP_METHOD_RESOURCES_LIST, Params, _Id, _Era, State) ->
    handle_resources_list(Params, State);
dispatch_method(?MCP_METHOD_RESOURCES_READ, Params, _Id, Era, State) ->
    handle_resources_read(Params, State, Era);
dispatch_method(?MCP_METHOD_RESOURCES_TEMPLATES_LIST, _Params, _Id, _Era,
                State) ->
    handle_resources_templates_list(State);
dispatch_method(?MCP_METHOD_RESOURCES_SUBSCRIBE, Params, _Id, legacy, State) ->
    handle_resources_subscribe(Params, State);
dispatch_method(?MCP_METHOD_RESOURCES_UNSUBSCRIBE, Params, _Id, legacy, State) ->
    handle_resources_unsubscribe(Params, State);
dispatch_method(?MCP_METHOD_PROMPTS_LIST, Params, _Id, _Era, State) ->
    handle_prompts_list(Params, State);
dispatch_method(?MCP_METHOD_PROMPTS_GET, Params, _Id, _Era, State) ->
    handle_prompts_get(Params, State);
dispatch_method(Method, _Params, _Id, _Era, State) ->
    {error, ?MCP_ERROR_METHOD_NOT_FOUND, <<"Method not found">>,
     #{<<"method">> => Method}, State}.

%%====================================================================
%% 内部函数 - modern 发现方法
%%====================================================================

%% @private Stateless discovery required before any primitive call.
handle_server_discover(#state{server_info = ServerInfo,
                              server_capabilities = Caps,
                              cache_policy = Policy} = State) ->
    {TtlMs, CacheScope} = cache_policy(Policy, discover, 0, private),
    Result = #{
        <<"supportedVersions">> => ?MCP_MODERN_SUPPORTED_VERSIONS,
        <<"capabilities">> => beamai_mcp_types:server_capabilities_to_map(Caps),
        <<"ttlMs">> => TtlMs,
        <<"cacheScope">> => atom_to_binary(CacheScope, utf8),
        ?MCP_META_SERVER_INFO => ServerInfo
    },
    {ok, Result, State}.

%%====================================================================
%% 内部函数 - 生命周期方法
%%====================================================================

%% @private 处理初始化
handle_initialize(Params, #state{server_info = ServerInfo,
                                  server_capabilities = Caps} = State) ->
    ClientInfo = maps:get(<<"clientInfo">>, Params, #{}),
    ClientCaps = maps:get(<<"capabilities">>, Params, #{}),
    ProtocolVersion = maps:get(<<"protocolVersion">>, Params, ?MCP_PROTOCOL_VERSION),

    %% 检查协议版本
    case lists:member(ProtocolVersion, ?MCP_SUPPORTED_VERSIONS) of
        true ->
            SessionId = beamai_mcp_types:new_session_id(),
            Session = #mcp_session{
                id = SessionId,
                client_info = ClientInfo,
                client_capabilities = ClientCaps,
                protocol_version = ProtocolVersion,
                created_at = erlang:system_time(millisecond),
                last_active = erlang:system_time(millisecond)
            },
            Result = #{
                <<"protocolVersion">> => ProtocolVersion,
                <<"capabilities">> => beamai_mcp_types:server_capabilities_to_map(Caps),
                <<"serverInfo">> => ServerInfo
            },
            NewState = State#state{
                session = Session,
                initialized = true
            },
            {ok, Result, NewState};
        false ->
            {error, ?MCP_ERROR_INVALID_REQUEST, <<"Unsupported protocol version">>,
             #{<<"supported">> => ?MCP_SUPPORTED_VERSIONS}, State}
    end.

%%====================================================================
%% 内部函数 - 工具方法
%%====================================================================

%% @private 列出工具
handle_tools_list(_Params, #state{tools = Tools} = State) ->
    ToolList = [beamai_mcp_types:tool_to_map(T) ||
                T <- sorted_by_id(maps:values(Tools),
                                  fun(#mcp_tool{name = Name}) -> Name end)],
    {ok, #{<<"tools">> => ToolList}, State}.

%% @private 调用工具；era-aware 以支持 MRTR 和请求上下文。
handle_tools_call(#{<<"name">> := Name} = Params,
                  #state{tools = Tools} = State, Era) ->
    case maps:get(Name, Tools, undefined) of
        undefined ->
            {error, ?MCP_ERROR_TOOL_NOT_FOUND, <<"Tool not found">>,
             #{<<"tool">> => Name}, State};
        #mcp_tool{handler = Handler} ->
            Arguments = maps:get(<<"arguments">>, Params, #{}),
            case mrtr_context(Params, Era, State) of
                {ok, {_InputResponses, SignedState, Ctx}} ->
                    try invoke_tool_handler(Handler, Arguments, Ctx) of
                        Returned ->
                            handle_tool_return(
                                Returned, SignedState, Era, State)
                    catch
                        _:Exception:_Stack ->
                            ExceptionContent = [beamai_mcp_types:text_content(
                                iolist_to_binary(io_lib:format("Tool execution failed: ~p", [Exception]))
                            )],
                            {ok, #{<<"content">> => ExceptionContent,
                                   <<"isError">> => true}, State}
                    end;
                {error, Code, Message} ->
                    {error, Code, Message, State}
            end
    end;
handle_tools_call(_Params, State, _Era) ->
    {error, ?MCP_ERROR_INVALID_PARAMS, <<"Missing tool name">>, State}.

%% @private Lift reserved MRTR fields before application arguments.
mrtr_context(_Params, legacy, _State) ->
    {ok, {#{}, undefined, legacy}};
mrtr_context(Params, Era, #state{request_state_key = Key}) ->
    InputResponses = maps:get(<<"inputResponses">>, Params, #{}),
    ClientInfo = maps:get(client_info, Era, #{}),
    ClientCaps = maps:get(client_capabilities, Era, #{}),
    {ok, LogFilter} = beamai_mcp_protocol:log_filter(Era),
    case maps:get(<<"requestState">>, Params, undefined) of
        undefined ->
            {ok, {InputResponses, undefined, #{
                client_info => ClientInfo,
                client_capabilities => ClientCaps,
                log_filter => LogFilter,
                request_state => undefined,
                input_responses => InputResponses
            }}};
        Token when is_binary(Token) ->
            case beamai_mcp_request_state:verify(Token, Key) of
                {ok, StatePayload} ->
                    {ok, {InputResponses, StatePayload, #{
                        client_info => ClientInfo,
                        client_capabilities => ClientCaps,
                log_filter => LogFilter,
                        request_state => StatePayload,
                        input_responses => InputResponses
                    }}};
                {error, expired} ->
                    {error, ?MCP_ERROR_INVALID_PARAMS, <<"Request state expired">>};
                {error, _} ->
                    {error, ?MCP_ERROR_INVALID_PARAMS, <<"Invalid request state">>}
            end;
        _ ->
            {error, ?MCP_ERROR_INVALID_PARAMS, <<"requestState must be a string">>}
    end.

%% @private Convert a handler MRTR return into the modern wire result.
-dialyzer({nowarn_function, handle_mrtr_or_tool_result/3}).
handle_mrtr_or_tool_result({input_required, InputRequests, HandlerState},
                           _SignedState,
                           #state{request_state_key = Key,
                                  request_state_ttl = Ttl} = State) ->
    case beamai_mcp_request_state:encode(HandlerState, Key, Ttl) of
        {ok, Token} ->
            {ok, #{
                <<"resultType">> => <<"input_required">>,
                <<"inputRequests">> => InputRequests,
                <<"requestState">> => Token
            }, State};
        {error, bad_key} ->
            {error, ?MCP_ERROR_INVALID_PARAMS,
             <<"MRTR requires a configured request_state_key">>, State}
    end;
handle_mrtr_or_tool_result(Returned, _SignedState, State) ->
    tool_call_response(Returned, State).

%% @private Task results are extension data, never part of the core tool model.
-dialyzer({nowarn_function, handle_tool_return/4}).
handle_tool_return({task, TaskId, Status, PollMs, TtlMs},
                   _SignedState, Era, State) ->
    case require_extension_gate(?MCP_EXTENSION_TASKS, Era, State) of
        ok ->
            Store = State#state.task_store,
            case beamai_mcp_task_store:create(
                Store, TaskId, Status, PollMs, TtlMs) of
                ok ->
                    {ok, #{
                        <<"resultType">> => <<"task">>,
                        <<"taskId">> => TaskId,
                        <<"status">> => Status,
                        <<"pollIntervalMs">> => PollMs,
                        <<"ttlMs">> => TtlMs
                    }, State};
                {error, exists} ->
                    {error, ?MCP_ERROR_INVALID_PARAMS,
                     <<"Task id already exists">>, State}
            end;
        Error ->
            Error
    end;
handle_tool_return(Returned, SignedState, _Era, State) ->
    handle_mrtr_or_tool_result(Returned, SignedState, State).

%% @private Mutual declaration is required before any extension method runs.
require_extension(Extension, Era, State, Fun) ->
    case require_extension_gate(Extension, Era, State) of
        ok -> Fun();
        Error -> Error
    end.

require_extension_gate(Extension, Era,
                       #state{server_capabilities = ServerCaps} = State) ->
    ServerExtensions = ServerCaps#mcp_server_capabilities.extensions,
    ClientCapabilities = maps:get(client_capabilities, Era, #{}),
    ClientExtensions = client_extension_map(ClientCapabilities),
    case maps:is_key(Extension, ServerExtensions)
        andalso maps:is_key(Extension, ClientExtensions) of
        true -> ok;
        false ->
            {error, ?MCP_ERROR_MISSING_CLIENT_CAPABILITY,
             <<"Extension is not mutually declared">>,
             #{<<"extension">> => Extension}, State}
    end.

%% @private Extension declarations live directly in modern client capabilities.
client_extension_map(#{<<"extensions">> := Extensions}) when is_map(Extensions) ->
    Extensions;
client_extension_map(Capabilities) when is_map(Capabilities) ->
    maps:with([K || K <- maps:keys(Capabilities), is_binary(K),
                    string:prefix(K, <<"io.modelcontextprotocol/">>) =/= nomatch],
              Capabilities).

%% @private tasks/get.
handle_task_get(#{<<"taskId">> := TaskId},
                #state{task_store = Store} = State) ->
    case beamai_mcp_task_store:get(Store, TaskId) of
        {ok, Task} -> {ok, task_map(Task), State};
        {error, expired} ->
            {error, ?MCP_ERROR_INVALID_PARAMS, <<"Task expired">>, State};
        {error, not_found} ->
            {error, ?MCP_ERROR_RESOURCE_NOT_FOUND, <<"Task not found">>, State}
    end;
handle_task_get(_Params, State) ->
    {error, ?MCP_ERROR_INVALID_PARAMS, <<"Missing taskId">>, State}.

%% @private tasks/update; cancelled is reserved for tasks/cancel.
handle_task_update(#{<<"taskId">> := TaskId, <<"status">> := Status} = Params,
                   #state{task_store = Store} = State)
  when Status =:= <<"queued">>; Status =:= <<"running">>;
       Status =:= <<"completed">>; Status =:= <<"failed">> ->
    Result = maps:get(<<"result">>, Params, undefined),
    case beamai_mcp_task_store:update(Store, TaskId, Status, Result) of
        {ok, Task} -> {ok, task_map(Task), State};
        {error, not_found} ->
            {error, ?MCP_ERROR_RESOURCE_NOT_FOUND, <<"Task not found">>, State}
    end;
handle_task_update(_Params, State) ->
    {error, ?MCP_ERROR_INVALID_PARAMS,
     <<"taskId and a transitionable status are required">>, State}.

%% @private tasks/cancel.
handle_task_cancel(#{<<"taskId">> := TaskId},
                   #state{task_store = Store} = State) ->
    case beamai_mcp_task_store:cancel(Store, TaskId) of
        {ok, Task} -> {ok, task_map(Task), State};
        {error, not_found} ->
            {error, ?MCP_ERROR_RESOURCE_NOT_FOUND, <<"Task not found">>, State}
    end.

task_map(#mcp_task{id = Id, status = Status, poll_ms = PollMs,
                   ttl_ms = TtlMs, created_at = CreatedAt,
                   updated_at = UpdatedAt, result = Result}) ->
    Base = #{
        <<"taskId">> => Id,
        <<"status">> => Status,
        <<"pollIntervalMs">> => PollMs,
        <<"ttlMs">> => TtlMs,
        <<"createdAt">> => CreatedAt,
        <<"updatedAt">> => UpdatedAt
    },
    case Result of
        undefined -> Base;
        _ -> Base#{<<"result">> => Result}
    end.

%% @private skills/list with deterministic name ordering and offset cursor.
handle_skills_list(Params, #state{skills = Skills} = State) ->
    Cursor = maps:get(<<"cursor">>, Params, undefined),
    case beamai_mcp_skills:list(Skills, Cursor) of
        {ok, SkillsList, NextCursor} ->
            Result = #{<<"skills">> => SkillsList},
            Result1 = case NextCursor of
                undefined -> Result;
                _ -> Result#{<<"nextCursor">> => NextCursor}
            end,
            {ok, Result1, State};
        {error, invalid_cursor} ->
            {error, ?MCP_ERROR_INVALID_PARAMS, <<"Invalid cursor">>, State}
    end.

%% @private skills/list with deterministic name ordering and offset cursor.
handle_skill_read(Uri, Era, State) ->
    case require_extension_gate(?MCP_EXTENSION_SKILLS, Era, State) of
        ok ->
            case beamai_mcp_skills:read(State#state.skills, Uri) of
                {ok, Content, Skill} ->
                    {ok, #{
                        <<"contents">> => [#{
                            <<"uri">> => Uri,
                            <<"mimeType">> => <<"text/markdown">>,
                            <<"text">> => Content,
                            <<"size">> => Skill#mcp_skill.size,
                            <<"sha256">> => Skill#mcp_skill.sha256
                        }]
                    }, State};
                {error, not_found} ->
                    {error, ?MCP_ERROR_RESOURCE_NOT_FOUND,
                     <<"Resource not found">>, #{<<"uri">> => Uri}, State};
                {error, {verification_failed, Reason}} ->
                    {error, ?MCP_ERROR_INTERNAL,
                     <<"Skill verification failed">>,
                     #{<<"reason">> => Reason}, State}
            end;
        Error ->
            Error
    end.

%% @private Call either arity contract without leaking wire envelope fields.
-dialyzer({nowarn_function, invoke_tool_handler/3}).
invoke_tool_handler(Handler, Arguments, Ctx) when is_map(Ctx) ->
    case erlang:fun_info(Handler, arity) of
        {arity, 2} ->
            Handler(Arguments, Ctx);
        _ ->
            call_tool_handler(Handler, Arguments)
    end;
invoke_tool_handler(Handler, Arguments, _Ctx) ->
    call_tool_handler(Handler, Arguments).

%% @private
-spec call_tool_handler(fun((map()) -> term()), map()) -> term().
call_tool_handler(Handler, Arguments) ->
    Handler(Arguments).

%% tool handler 的静态契约是精确的，但运行时值属于宿主边界。Dialyzer 能证明
%% Other 在该契约下不可达；为了不放宽公共类型，这里只对运行时信任边界函数
%% 关闭 unreachable-type 告警，防御分支仍由回归测试锁住。
-dialyzer({nowarn_function, tool_call_response/2}).
tool_call_response({ok, Result}, State) ->
    ResultContent = format_tool_result(Result),
    {ok, #{<<"content">> => ResultContent,
           <<"isError">> => false}, State};
tool_call_response({error, Error}, State) ->
    %% 二进制错误按原文透出（handler 已经写好了给模型看的句子），
    %% 其余形状用 ~p——否则 <<"...">> 会一起进文本。
    ErrorContent = [beamai_mcp_types:text_content(format_error_text(Error))],
    {ok, #{<<"content">> => ErrorContent,
           <<"isError">> => true}, State};
tool_call_response(Other, State) ->
    OtherContent = [beamai_mcp_types:text_content(
        iolist_to_binary(io_lib:format(
            "Tool returned unexpected shape: ~p", [Other]))
    )],
    {ok, #{<<"content">> => OtherContent,
           <<"isError">> => true}, State}.

%%====================================================================
%% 内部函数 - 资源方法
%%====================================================================

%% @private 列出资源
handle_resources_list(_Params, #state{resources = Resources} = State) ->
    ResourceList = [beamai_mcp_types:resource_to_map(R) ||
                    R <- sorted_by_id(maps:values(Resources),
                                      fun(#mcp_resource{uri = Uri}) -> Uri end)],
    {ok, #{<<"resources">> => ResourceList}, State}.

%% @private 读取资源
handle_resources_templates_list(#state{resource_templates = Templates} = State) ->
    TemplateList = [beamai_mcp_types:resource_template_to_map(T) ||
                    T <- sorted_by_id(Templates,
                         fun(#mcp_resource_template{uri_template = Uri}) ->
                             Uri end)],
    {ok, #{<<"resourceTemplates">> => TemplateList}, State}.

%% @private 读取资源
handle_resources_read(#{<<"uri">> := Uri}, #state{resources = Resources} = State) ->
    case maps:get(Uri, Resources, undefined) of
        undefined ->
            {error, ?MCP_ERROR_RESOURCE_NOT_FOUND, <<"Resource not found">>,
             #{<<"uri">> => Uri}, State};
        #mcp_resource{handler = Handler, mime_type = MimeType} ->
            try
                case Handler() of
                    {ok, Content} when is_binary(Content) ->
                        {ok, #{
                            <<"contents">> => [#{
                                <<"uri">> => Uri,
                                <<"mimeType">> => default_mime_type(MimeType),
                                <<"text">> => Content
                            }]
                        }, State};
                    {ok, Content} when is_map(Content) ->
                        {ok, #{<<"contents">> => [Content#{<<"uri">> => Uri}]}, State};
                    {error, Error} ->
                        {error, ?MCP_ERROR_INTERNAL, <<"Resource read failed">>,
                         #{<<"error">> => iolist_to_binary(io_lib:format("~p", [Error]))}, State}
                end
            catch
                _:Exception:_Stack ->
                    {error, ?MCP_ERROR_INTERNAL, <<"Resource read exception">>,
                     #{<<"error">> => iolist_to_binary(io_lib:format("~p", [Exception]))}, State}
            end
    end;
handle_resources_read(_Params, State) ->
    {error, ?MCP_ERROR_INVALID_PARAMS, <<"Missing resource URI">>, State}.

%% @private The 2026 revision aligns missing resource URI with invalid params.
handle_resources_read(#{<<"uri">> := Uri}, State, Era) when is_map(Era) ->
    case string:prefix(Uri, <<"skill://">>) of
        nomatch -> handle_modern_resource_read(Uri, State, Era);
        _ -> handle_skill_read(Uri, Era, State)
    end;
handle_resources_read(Params, State, _Era) ->
    handle_resources_read(Params, State).

%% @private Legacy resource reads map missing URI to invalid params.
handle_modern_resource_read(Uri, State, _Era) ->
    case handle_resources_read(#{<<"uri">> => Uri}, State) of
        {error, ?MCP_ERROR_RESOURCE_NOT_FOUND, Message, Data, State2} ->
            {error, ?MCP_ERROR_INVALID_PARAMS, Message, Data, State2};
        Other -> Other
    end.

%% @private 订阅资源
%%
%% 缺 uri 的兜底子句不能省：params 来自网络，`{"params":{}}' 打在单头子句上
%% 就是 function_clause → server 崩 → 带走 linked 的 Cowboy 进程。
%% 同文件的 handle_resources_read/handle_tools_call 都有兜底，此前唯独这两个没有。
handle_resources_subscribe(#{<<"uri">> := Uri}, #state{subscriptions = Subs} = State) ->
    %% TODO: 实际的订阅逻辑
    NewSubs = maps:update_with(Uri, fun(L) -> [self() | L] end, [self()], Subs),
    {ok, #{}, State#state{subscriptions = NewSubs}};
handle_resources_subscribe(_Params, State) ->
    {error, ?MCP_ERROR_INVALID_PARAMS, <<"Missing resource URI">>, State}.

%% @private 取消订阅
handle_resources_unsubscribe(#{<<"uri">> := Uri}, #state{subscriptions = Subs} = State) ->
    NewSubs = maps:update_with(Uri, fun(L) -> lists:delete(self(), L) end, [], Subs),
    {ok, #{}, State#state{subscriptions = NewSubs}};
handle_resources_unsubscribe(_Params, State) ->
    {error, ?MCP_ERROR_INVALID_PARAMS, <<"Missing resource URI">>, State}.

%%====================================================================
%% 内部函数 - 提示方法
%%====================================================================

%% @private 列出提示
handle_prompts_list(_Params, #state{prompts = Prompts} = State) ->
    PromptList = [beamai_mcp_types:prompt_to_map(P) ||
                  P <- sorted_by_id(maps:values(Prompts),
                                    fun(#mcp_prompt{name = Name}) -> Name end)],
    {ok, #{<<"prompts">> => PromptList}, State}.

%% @private 获取提示
handle_prompts_get(#{<<"name">> := Name} = Params, #state{prompts = Prompts} = State) ->
    case maps:get(Name, Prompts, undefined) of
        undefined ->
            {error, ?MCP_ERROR_PROMPT_NOT_FOUND, <<"Prompt not found">>,
             #{<<"prompt">> => Name}, State};
        #mcp_prompt{handler = Handler} ->
            Arguments = maps:get(<<"arguments">>, Params, #{}),
            try
                case Handler(Arguments) of
                    {ok, Messages} ->
                        {ok, #{<<"messages">> => Messages}, State};
                    {error, Error} ->
                        {error, ?MCP_ERROR_INTERNAL, <<"Prompt execution failed">>,
                         #{<<"error">> => iolist_to_binary(io_lib:format("~p", [Error]))}, State}
                end
            catch
                _:Exception:_Stack ->
                    {error, ?MCP_ERROR_INTERNAL, <<"Prompt exception">>,
                     #{<<"error">> => iolist_to_binary(io_lib:format("~p", [Exception]))}, State}
            end
    end;
handle_prompts_get(_Params, State) ->
    {error, ?MCP_ERROR_INVALID_PARAMS, <<"Missing prompt name">>, State}.

%%====================================================================
%% 内部函数 - 通知处理
%%====================================================================

%% @private 处理通知
do_handle_notification(#{<<"method">> := ?MCP_NOTIFY_INITIALIZED}, State) ->
    %% 客户端已完成初始化
    State;
do_handle_notification(#{<<"method">> := ?MCP_NOTIFY_CANCELLED, <<"params">> := _Params}, State) ->
    %% TODO: 取消进行中的请求
    State;
do_handle_notification(_Notification, State) ->
    State.

%%====================================================================
%% 内部函数 - 辅助函数
%%====================================================================

%% @private 更新能力
update_capabilities(#state{tools = Tools, resources = Resources, prompts = Prompts,
                           server_capabilities = Caps} = State) ->
    NewCaps = Caps#mcp_server_capabilities{
        tools = map_size(Tools) > 0,
        resources = map_size(Resources) > 0,
        prompts = map_size(Prompts) > 0
    },
    State#state{server_capabilities = NewCaps}.

%% @private 格式化工具结果
format_tool_result(Result) when is_binary(Result) ->
    [beamai_mcp_types:text_content(Result)];
format_tool_result(Result) when is_list(Result) ->
    Result;
format_tool_result(Result) when is_map(Result) ->
    [Result];
format_tool_result(Result) ->
    [beamai_mcp_types:text_content(
        iolist_to_binary(io_lib:format("~p", [Result]))
    )].

%% @private 工具错误 → 文本
format_error_text(Error) when is_binary(Error) -> Error;
format_error_text(Error) ->
    iolist_to_binary(io_lib:format("~p", [Error])).

%% @private 默认 MIME 类型
default_mime_type(undefined) -> <<"text/plain">>;
default_mime_type(MimeType) -> MimeType.

%% @private Attach 2026 wire-only fields at the protocol boundary. Handler
%% code remains era-neutral and never sees resultType/cache metadata.
modernize_result(Era, Method, Result, State) when is_map(Era) ->
    Cacheable = lists:member(Method, [
        ?MCP_METHOD_SERVER_DISCOVER,
        ?MCP_METHOD_TOOLS_LIST,
        ?MCP_METHOD_RESOURCES_LIST,
        ?MCP_METHOD_RESOURCES_TEMPLATES_LIST,
        ?MCP_METHOD_PROMPTS_LIST,
        ?MCP_METHOD_RESOURCES_READ
    ]),
    if
        Cacheable ->
            #state{cache_policy = Policy, server_info = ServerInfo} = State,
            {TtlMs, Scope} = cache_policy(
                Policy, cache_family(Method), 0, private),
            beamai_mcp_protocol:cacheable_result(
                Result, ServerInfo, 0, TtlMs, Scope);
        true ->
            beamai_mcp_protocol:complete_result(
                Result, State#state.server_info, 0)
    end;
modernize_result(_Era, _Method, Result, _State) ->
    Result.

%% @private
cache_policy(Policy, Family, DefaultTtl, DefaultScope) ->
    case maps:get(Family, Policy, undefined) of
        {Ttl, Scope} when is_integer(Ttl), Ttl >= 0,
                          Scope =:= public ->
            {Ttl, Scope};
        {Ttl, Scope} when is_integer(Ttl), Ttl >= 0,
                          Scope =:= private ->
            {Ttl, Scope};
        _ ->
            {DefaultTtl, DefaultScope}
    end.

%% @private
cache_family(?MCP_METHOD_SERVER_DISCOVER) -> discover;
cache_family(?MCP_METHOD_TOOLS_LIST) -> tools_list;
cache_family(?MCP_METHOD_RESOURCES_LIST) -> resources_list;
cache_family(?MCP_METHOD_RESOURCES_TEMPLATES_LIST) -> resources_templates;
cache_family(?MCP_METHOD_PROMPTS_LIST) -> prompts_list;
cache_family(?MCP_METHOD_RESOURCES_READ) -> resources_read;
cache_family(_) -> private.

%% @private Stable wire output is required for client-side cache hits.
sorted_by_id(Items, KeyFun) ->
    lists:sort(fun(A, B) -> KeyFun(A) =< KeyFun(B) end, Items).
