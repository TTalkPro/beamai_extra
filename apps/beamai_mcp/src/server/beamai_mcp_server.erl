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
%%% == 可选配置（均缺省关闭 / 保持原行为）==
%%%
%%% - `subscription_registry' / `push': 有广播 hub（或 `push => true'）时，
%%%   capabilities 的 tools / prompts / resources 多报 `listChanged'；
%%%   `push => false' 强制不报。
%%% - `on_tool_error': `fun(Info) -> binary() | map() | default'，工具抛异常或
%%%   返回 `{error, _}' 时由宿主决定回什么（binary ⇒ 一块 text 的 isError
%%%   结果；map ⇒ 原样作 CallToolResult，缺 isError 补 true；其余 / 钩子自身
%%%   崩溃 ⇒ 缺省文本）。Info 含 tool / arguments / kind（exception | error）/
%%%   reason，exception 另有 class / stacktrace。
%%% - `methods': `#{Method => fun(Params) | fun(Params, Ctx)}' 扩展方法；内建
%%%   方法优先。handler 回 `{ok, Map}' / Map，或 method_error/2,3 表示协议错误。
%%% - `complete': `fun(#{ref, argument, context}) -> {ok, Result}' 处理
%%%   `completion/complete'，给了才声明 `completions' 能力。
%%% - Skills 扩展（SEP-2640）：`skills' 是 skill 定义的 list（形状见
%%%   `beamai_mcp_skills:skill/2'）或零参函数（每次请求现取，给目录会变的宿主）；
%%%   `skills_dir' 是磁盘目录（见 `beamai_mcp_skills:load_dir/2'）；两者可以同时给。
%%%   给了就自动声明扩展（`{"directoryRead": true}'，`extensions' 里显式写的设置
%%%   优先）与 `resources'，并答 `skills/list'（`skills_page_size' 分页，缺省 100）、
%%%   `skills/get'、`resources/directory/read'；skill 文件走标准的
%%%   `resources/list' / `resources/read'。这些都要求双方声明了扩展（modern 看
%%%   请求的 clientCapabilities，legacy 看 initialize），否则 -32021。
%%%   `skills_options' 传给装配（`parse_yaml'、`allow_oversize'）。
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
    get_session/1,
    method_error/2,
    method_error/3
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
    skills = #{} :: #{binary() => #mcp_skill{}},
    %% Skills：配了 skills / skills_dir 才开；skills 给的是函数时每次请求现取
    skills_enabled = false :: boolean(),
    skills_fun = undefined :: fun(() -> term()) | undefined,
    skills_page_size = 100 :: pos_integer(),
    skills_options = #{} :: map(),
    %% 有推送能力（广播 hub）时 capabilities 多报 listChanged
    push = false :: boolean(),
    %% 工具出错钩子 / 扩展方法 / completion handler（均可选）
    on_tool_error = undefined :: fun((map()) -> term()) | undefined,
    methods = #{} :: #{binary() => function()},
    complete = undefined :: fun((map()) -> term()) | undefined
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

%% @doc 扩展方法（`methods' 配置）的 handler 用它表示协议错误。
%%
%% Code 是 JSON-RPC 错误码（整数）；返回值直接作为 handler 的返回值。
-spec method_error(integer(), binary()) -> {error, {mcp_method_error, integer(), binary(), null}}.
method_error(Code, Message) ->
    method_error(Code, Message, null).

%% @doc 同 method_error/2，另带 `error.data'。
-spec method_error(integer(), binary(), term()) -> {error, {mcp_method_error, integer(), binary(), term()}}.
method_error(Code, Message, Data) when is_integer(Code), is_binary(Message) ->
    {error, {mcp_method_error, Code, Message, Data}}.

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

    %% 计算能力：有推送能力时三类原语多报 listChanged（真推得出去才报）
    Push = push_enabled(Config),
    Complete = case maps:get(complete, Config, undefined) of
        F when is_function(F, 1) -> F;
        _ -> undefined
    end,
    SkillsEnabled = maps:is_key(skills_dir, Config)
        orelse maps:is_key(skills, Config),
    Capabilities = #mcp_server_capabilities{
        tools = primitive_capability(map_size(Tools) > 0, Push),
        resources = primitive_capability(
                      map_size(Resources) > 0 orelse SkillsEnabled, Push),
        prompts = primitive_capability(map_size(Prompts) > 0, Push),
        logging = maps:get(logging, Config, false),
        extensions = server_extensions(maps:get(extensions, Config, #{}),
                                       SkillsEnabled),
        completions = case Complete of
            undefined -> false;
            _ -> #{}
        end
    },

    %% A task store passed from the host belongs to the host lifecycle.
    TaskStore = case maps:get(task_store, Config, undefined) of
        Pid when is_pid(Pid) -> Pid;
        _ ->
            {ok, Store} = beamai_mcp_task_store:start_link(),
            Store
    end,
    SkillsOptions = maps:get(skills_options, Config, #{}),
    {Skills, SkillsFun} = init_skills(Config, SkillsOptions),
    State = #state{
        server_info = ServerInfo,
        server_capabilities = Capabilities,
        tools = Tools,
        resources = Resources,
        resource_templates = maps:get(resource_templates, Config, []),
        prompts = Prompts,
        push = Push,
        on_tool_error = case maps:get(on_tool_error, Config, undefined) of
            Hook when is_function(Hook, 1) -> Hook;
            _ -> undefined
        end,
        methods = normalize_methods(maps:get(methods, Config, #{})),
        complete = Complete,
        cache_policy = maps:get(cache_policy, Config, #{}),
        request_state_key = maps:get(request_state_key, Config, undefined),
        request_state_ttl = maps:get(request_state_ttl, Config, 300000),
        task_store = TaskStore,
        skills = Skills,
        skills_enabled = SkillsEnabled,
        skills_fun = SkillsFun,
        skills_page_size = case maps:get(skills_page_size, Config, 100) of
            Size when is_integer(Size), Size > 0 -> Size;
            _ -> 100
        end,
        skills_options = SkillsOptions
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
dispatch_method(Method, Params, _Id, Era, State)
  when Method =:= ?MCP_METHOD_SKILLS_LIST;
       Method =:= ?MCP_METHOD_SKILLS_GET;
       Method =:= ?MCP_METHOD_RESOURCES_DIRECTORY_READ ->
    case builtin_skills_method(Method, State) of
        true ->
            require_extension(?MCP_EXTENSION_SKILLS, Era, State,
                              fun() -> handle_skills_method(Method, Params, State) end);
        false ->
            dispatch_extension_method(Method, Params, Era, State)
    end;
dispatch_method(?MCP_METHOD_RESOURCES_LIST, Params, _Id, Era, State) ->
    handle_resources_list(Params, State, Era);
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
dispatch_method(?MCP_METHOD_COMPLETION_COMPLETE, Params, _Id, _Era,
                #state{complete = Complete} = State)
  when Complete =/= undefined ->
    handle_complete(Params, State);
dispatch_method(Method, Params, _Id, Era, State) ->
    dispatch_extension_method(Method, Params, Era, State).

%% @private 扩展方法：内建方法都没接住才轮到它。
dispatch_extension_method(Method, Params, Era, #state{methods = Methods} = State) ->
    case maps:get(Method, Methods, undefined) of
        undefined ->
            {error, ?MCP_ERROR_METHOD_NOT_FOUND, <<"Method not found">>,
             #{<<"method">> => Method}, State};
        Fun ->
            handle_extension_method(Method, Fun, Params, Era, State)
    end.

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
                        {error, Error} = Returned ->
                            apply_tool_error_hook(
                                #{tool => Name, arguments => Arguments,
                                  kind => error, reason => Error},
                                fun() -> tool_call_response(Returned, State) end,
                                State);
                        Returned ->
                            handle_tool_return(
                                Returned, SignedState, Era, State)
                    catch
                        Class:Exception:Stack ->
                            apply_tool_error_hook(
                                #{tool => Name, arguments => Arguments,
                                  kind => exception, class => Class,
                                  reason => Exception, stacktrace => Stack},
                                fun() -> tool_exception_response(Exception, State) end,
                                State)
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
%%
%% 能力闸（-32021）：modern 请求里，inputRequests 要的能力客户端没在本请求的
%% clientCapabilities 里声明 ⇒ 这一轮作废，回 -32021 并列出缺的能力
%% （规范：server MUST NOT 向客户端要它没声明的能力）。
%% 与 handle_tool_return/4 同理：tool handler 的静态契约里没有 input_required，
%% Dialyzer 会把这条运行时分支及其辅助函数判成不可达。
-dialyzer({nowarn_function, [handle_mrtr_or_tool_result/4,
                             encode_input_required/5,
                             required_capabilities/2,
                             required_capability/2,
                             missing_capability/2]}).
handle_mrtr_or_tool_result({input_required, InputRequests, HandlerState},
                           _SignedState, Era,
                           #state{request_state_key = Key,
                                  request_state_ttl = Ttl} = State) ->
    ClientCaps = case Era of
        #{client_capabilities := Caps} when is_map(Caps) -> Caps;
        _ -> #{}
    end,
    Missing = case is_map(Era) of
        true -> required_capabilities(InputRequests, ClientCaps);
        false -> []
    end,
    case Missing of
        [] -> encode_input_required(InputRequests, HandlerState, Key, Ttl,
                                    State);
        _ ->
            {error, ?MCP_ERROR_MISSING_CLIENT_CAPABILITY,
             <<"Missing required client capability">>,
             #{<<"requiredCapabilities">> => Missing}, State}
    end;
handle_mrtr_or_tool_result(Returned, _SignedState, _Era, State) ->
    tool_call_response(Returned, State).

%% @private 签名 requestState 并组 input_required 结果。
encode_input_required(InputRequests, HandlerState, Key, Ttl, State) ->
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
    end.

%% @private inputRequests 要求客户端具备、但 clientCapabilities 里没有的能力。
%%
%% 只认规范形状的请求项（`method' = elicitation/create、sampling/createMessage、
%% roots/list，见 beamai_mcp_types:elicitation_request/1 等）；别的形状不设闸。
%% `elicitation: {}' 等同只支持 form；URL 模式要显式声明 `elicitation.url'。
-spec required_capabilities(term(), map()) -> [binary()].
required_capabilities(InputRequests, ClientCaps) when is_map(InputRequests) ->
    Required = lists:filtermap(
        fun(Request) -> required_capability(Request, ClientCaps) end,
        maps:values(InputRequests)),
    lists:usort(Required);
required_capabilities(_InputRequests, _ClientCaps) ->
    [].

required_capability(#{<<"method">> := ?MCP_METHOD_ELICITATION_CREATE} = Req,
                    Caps) ->
    Params = case maps:get(<<"params">>, Req, #{}) of
        P when is_map(P) -> P;
        _ -> #{}
    end,
    UrlMode = maps:get(<<"mode">>, Params, undefined) =:= <<"url">>,
    case maps:get(<<"elicitation">>, Caps, undefined) of
        undefined ->
            {true, <<"elicitation">>};
        Elicitation when UrlMode ->
            case is_map(Elicitation) andalso
                 maps:is_key(<<"url">>, Elicitation) of
                true -> false;
                false -> {true, <<"elicitation.url">>}
            end;
        Elicitation when is_map(Elicitation), map_size(Elicitation) > 0 ->
            case maps:is_key(<<"form">>, Elicitation) of
                true -> false;
                false -> {true, <<"elicitation.form">>}
            end;
        _ ->
            false
    end;
required_capability(#{<<"method">> := ?MCP_METHOD_SAMPLING_CREATE_MESSAGE},
                    Caps) ->
    missing_capability(<<"sampling">>, Caps);
required_capability(#{<<"method">> := ?MCP_METHOD_ROOTS_LIST}, Caps) ->
    missing_capability(<<"roots">>, Caps);
required_capability(_Request, _Caps) ->
    false.

missing_capability(Key, Caps) ->
    case maps:is_key(Key, Caps) of
        true -> false;
        false -> {true, Key}
    end.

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
handle_tool_return(Returned, SignedState, Era, State) ->
    handle_mrtr_or_tool_result(Returned, SignedState, Era, State).

%% @private Mutual declaration is required before any extension method runs.
require_extension(Extension, Era, State, Fun) ->
    case require_extension_gate(Extension, Era, State) of
        ok -> Fun();
        Error -> Error
    end.

require_extension_gate(Extension, Era,
                       #state{server_capabilities = ServerCaps} = State) ->
    ServerExtensions = ServerCaps#mcp_server_capabilities.extensions,
    ClientCapabilities = era_client_capabilities(Era, State),
    ClientExtensions = client_extension_map(ClientCapabilities),
    case maps:is_key(Extension, ServerExtensions)
        andalso maps:is_key(Extension, ClientExtensions) of
        true -> ok;
        false ->
            {error, ?MCP_ERROR_MISSING_CLIENT_CAPABILITY,
             <<"Extension is not mutually declared">>,
             #{<<"extension">> => Extension}, State}
    end.

%% @private 这次请求的客户端能力：modern 取请求信封里的，legacy 取 initialize 时声明的。
era_client_capabilities(Era, _State) when is_map(Era) ->
    case maps:get(client_capabilities, Era, #{}) of
        Caps when is_map(Caps) -> Caps;
        _ -> #{}
    end;
era_client_capabilities(_Legacy, #state{session = #mcp_session{client_capabilities = Caps}})
  when is_map(Caps) ->
    Caps;
era_client_capabilities(_Legacy, _State) ->
    #{}.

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

%%====================================================================
%% 内部函数 - Skills 扩展（SEP-2640）
%%====================================================================

%% @private 装配目录：skills_dir（磁盘）与 skills（list 或零参函数）。
%% 静态部分在这里规范化，错了就让 server 起不来（同旧版 skills_dir）。
init_skills(Config, Options) ->
    DirCatalog = case maps:get(skills_dir, Config, undefined) of
        undefined ->
            #{};
        SkillsDir ->
            case beamai_mcp_skills:load_dir(SkillsDir, Options) of
                {ok, Catalog} -> Catalog;
                {error, Reason} -> erlang:error({invalid_skills_catalog, Reason})
            end
    end,
    case maps:get(skills, Config, undefined) of
        undefined ->
            {DirCatalog, undefined};
        Fun when is_function(Fun, 0) ->
            {DirCatalog, Fun};
        Definitions when is_list(Definitions) ->
            Merged = case beamai_mcp_skills:catalog(Definitions, Options) of
                {ok, Defined} -> beamai_mcp_skills:merge(DirCatalog, Defined);
                {error, _} = Error -> Error
            end,
            case Merged of
                {ok, All} -> {All, undefined};
                {error, Reason2} -> erlang:error({invalid_skills_catalog, Reason2})
            end;
        Other ->
            erlang:error({invalid_skills_catalog, {bad_skills_option, Other}})
    end.

%% @private 配了 skills 就替调用方声明扩展；`extensions' 里显式写的设置优先。
server_extensions(Configured, false) ->
    Configured;
server_extensions(Configured, true) ->
    case maps:is_key(?MCP_EXTENSION_SKILLS, Configured) of
        true -> Configured;
        false -> Configured#{?MCP_EXTENSION_SKILLS =>
                                 beamai_mcp_skills:extension_settings()}
    end.

%% @private skills/* 由内建实现答：配了 skills，或者显式声明了扩展且宿主没在
%% `methods' 里自己实现这个方法。
builtin_skills_method(_Method, #state{skills_enabled = true}) ->
    true;
builtin_skills_method(Method, #state{server_capabilities = Caps, methods = Methods}) ->
    maps:is_key(?MCP_EXTENSION_SKILLS, Caps#mcp_server_capabilities.extensions)
        andalso not maps:is_key(Method, Methods).

%% @private 这次请求用的目录：函数现取现规范化（定义有错按内部错误回）。
skill_catalog(#state{skills_fun = undefined, skills = Skills}) ->
    {ok, Skills};
skill_catalog(#state{skills_fun = Fun, skills = Static, skills_options = Options}) ->
    try Fun() of
        Definitions when is_list(Definitions) ->
            case beamai_mcp_skills:catalog(Definitions, Options) of
                {ok, Dynamic} -> beamai_mcp_skills:merge(Static, Dynamic);
                {error, _} = Error -> Error
            end;
        Other ->
            {error, {bad_skills_result, Other}}
    catch
        Class:Reason -> {error, {Class, Reason}}
    end.

with_skill_catalog(State, Fun) ->
    case skill_catalog(State) of
        {ok, Catalog} ->
            Fun(Catalog);
        {error, Reason} ->
            logger:warning("MCP skills catalog failed: ~p", [Reason]),
            {error, ?MCP_ERROR_INTERNAL, <<"Skills catalog unavailable">>,
             #{<<"error">> => format_error_text(Reason)}, State}
    end.

%% @private skills/list、skills/get、resources/directory/read。
handle_skills_method(?MCP_METHOD_SKILLS_LIST, Params,
                     #state{skills_page_size = PageSize} = State) ->
    with_skill_catalog(State, fun(Catalog) ->
        Cursor = case maps:get(<<"cursor">>, Params, undefined) of
            null -> undefined;
            C -> C
        end,
        case beamai_mcp_skills:list_result(Catalog, Cursor, PageSize) of
            {ok, Result} -> {ok, Result, State};
            {error, invalid_cursor} ->
                {error, ?MCP_ERROR_INVALID_PARAMS, <<"Invalid cursor">>, State}
        end
    end);
handle_skills_method(?MCP_METHOD_SKILLS_GET, Params, State) ->
    with_skill_catalog(State, fun(Catalog) ->
        Uri = maps:get(<<"uri">>, Params, undefined),
        case beamai_mcp_skills:get_result(Catalog, Uri) of
            {ok, Result} -> {ok, Result, State};
            {error, not_found} ->
                {error, ?MCP_ERROR_INVALID_PARAMS, <<"No skill is served at this URI">>,
                 #{<<"uri">> => json_safe(Uri)}, State}
        end
    end);
handle_skills_method(?MCP_METHOD_RESOURCES_DIRECTORY_READ, Params, State) ->
    with_skill_catalog(State, fun(Catalog) ->
        Uri = maps:get(<<"uri">>, Params, undefined),
        case beamai_mcp_skills:directory_result(Catalog, Uri) of
            {ok, Result} -> {ok, Result, State};
            {error, not_a_directory} ->
                {error, ?MCP_ERROR_INVALID_PARAMS, <<"Not a directory resource">>,
                 #{<<"uri">> => json_safe(Uri)}, State}
        end
    end).

json_safe(V) when is_binary(V) -> V;
json_safe(_) -> null.

%% @private skill 文件走标准的 resources/read（扩展没有专用的读法）。
%% 不是目录里的文件 ⇒ `not_skill'，交回普通资源处理。
handle_skill_read(_Uri, _Era, #state{skills_enabled = false}) ->
    not_skill;
handle_skill_read(Uri, Era, State) ->
    case skill_catalog(State) of
        {ok, Catalog} ->
            case beamai_mcp_skills:is_file_uri(Catalog, Uri) of
                false ->
                    not_skill;
                true ->
                    require_extension(?MCP_EXTENSION_SKILLS, Era, State,
                                      fun() -> skill_read_result(Catalog, Uri, State) end)
            end;
        {error, _} ->
            not_skill
    end.

skill_read_result(Catalog, Uri, State) ->
    case beamai_mcp_skills:read_result(Catalog, Uri) of
        {ok, Result} ->
            {ok, Result, State};
        {error, not_found} ->
            {error, ?MCP_ERROR_RESOURCE_NOT_FOUND, <<"Resource not found">>,
             #{<<"uri">> => Uri}, State};
        {error, {verification_failed, Reason}} ->
            {error, ?MCP_ERROR_INTERNAL, <<"Skill verification failed">>,
             #{<<"reason">> => Reason}, State}
    end.

%% @private resources/list 里的 skill 文件：只给声明了扩展的客户端
%% （没声明的读不了，列出来也没用）。
skill_resources(Era, #state{skills_enabled = true} = State) ->
    case require_extension_gate(?MCP_EXTENSION_SKILLS, Era, State) of
        ok ->
            case skill_catalog(State) of
                {ok, Catalog} -> beamai_mcp_skills:resources(Catalog);
                {error, _} -> []
            end;
        _ ->
            []
    end;
skill_resources(_Era, _State) ->
    [].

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
tool_call_response({call_tool_result, Result}, State) when is_map(Result) ->
    %% handler 自己组好的 CallToolResult：原样回（structuredContent、isError…）
    {ok, Result, State};
tool_call_response({ok, {call_tool_result, Result}}, State) when is_map(Result) ->
    {ok, Result, State};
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

%% @private 工具抛异常时的缺省结果（历史行为：~p 文本 + isError）。
tool_exception_response(Exception, State) ->
    ExceptionContent = [beamai_mcp_types:text_content(
        iolist_to_binary(io_lib:format("Tool execution failed: ~p", [Exception]))
    )],
    {ok, #{<<"content">> => ExceptionContent, <<"isError">> => true}, State}.

%% @private `on_tool_error' 钩子：宿主决定工具出错时回什么。
%%
%% binary ⇒ 一块 text 的 isError 结果；map ⇒ 原样作 CallToolResult（没写
%% isError 就补 true）；其余返回值或钩子自己崩溃 ⇒ 缺省行为。
apply_tool_error_hook(_Info, Default, #state{on_tool_error = undefined}) ->
    Default();
apply_tool_error_hook(Info, Default, #state{on_tool_error = Hook} = State) ->
    try Hook(Info) of
        Text when is_binary(Text) ->
            {ok, #{<<"content">> => [beamai_mcp_types:text_content(Text)],
                   <<"isError">> => true}, State};
        Result when is_map(Result) ->
            {ok, maps:merge(#{<<"isError">> => true}, Result), State};
        _ ->
            Default()
    catch
        Class:Reason ->
            logger:warning("MCP on_tool_error hook crashed: ~p:~p",
                           [Class, Reason]),
            Default()
    end.

%%====================================================================
%% 内部函数 - completion 与扩展方法
%%====================================================================

%% @private completion/complete：handler 吃 #{ref, argument, context}，回
%% `{ok, #{values => [...], total => N, has_more => Bool}}' 或 `{ok, [Value]}'。
%% 规范：一次最多 100 个候选，多的截掉并标 hasMore。
handle_complete(#{<<"ref">> := Ref, <<"argument">> := Argument} = Params,
                #state{complete = Complete} = State)
  when is_map(Ref), is_map(Argument) ->
    Request = #{ref => Ref, argument => Argument,
                context => maps:get(<<"context">>, Params, undefined)},
    try Complete(Request) of
        {ok, Values} when is_list(Values) ->
            {ok, completion_result(Values, undefined, false), State};
        {ok, Result} when is_map(Result) ->
            Values = completion_field(Result, values, <<"values">>, []),
            Total = completion_field(Result, total, <<"total">>, undefined),
            HasMore = completion_field(Result, has_more, <<"hasMore">>, false),
            case is_list(Values) of
                true ->
                    {ok, completion_result(Values, Total, HasMore =:= true),
                     State};
                false ->
                    {error, ?MCP_ERROR_INTERNAL,
                     <<"Completion handler returned invalid values">>, State}
            end;
        {error, Reason} ->
            {error, ?MCP_ERROR_INTERNAL, <<"Completion failed">>,
             #{<<"error">> => format_error_text(Reason)}, State};
        _ ->
            {error, ?MCP_ERROR_INTERNAL,
             <<"Completion handler returned invalid result">>, State}
    catch
        _:Exception ->
            {error, ?MCP_ERROR_INTERNAL, <<"Completion exception">>,
             #{<<"error">> => format_error_text(Exception)}, State}
    end;
handle_complete(_Params, State) ->
    {error, ?MCP_ERROR_INVALID_PARAMS,
     <<"completion/complete requires ref and argument objects">>, State}.

completion_field(Result, AtomKey, BinKey, Default) ->
    maps:get(AtomKey, Result, maps:get(BinKey, Result, Default)).

completion_result(Values0, Total, HasMore) ->
    Values = [completion_value(V) || V <- Values0],
    Capped = lists:sublist(Values, 100),
    Base = #{<<"values">> => Capped},
    WithTotal = case Total of
        T when is_integer(T), T >= 0 -> Base#{<<"total">> => T};
        _ -> Base
    end,
    case HasMore orelse length(Values) > 100 of
        true -> #{<<"completion">> => WithTotal#{<<"hasMore">> => true}};
        false -> #{<<"completion">> => WithTotal}
    end.

completion_value(V) when is_binary(V) -> V;
completion_value(V) when is_atom(V) -> atom_to_binary(V, utf8);
completion_value(V) when is_integer(V) -> integer_to_binary(V);
completion_value(V) -> unicode:characters_to_binary(io_lib:format("~p", [V])).

%% @private 扩展方法：handler 收 Params（或 Params + Ctx），回结果 map。
%% Ctx = #{era => legacy | modern, client_info, client_capabilities}。
handle_extension_method(Method, Fun, Params, Era, State) ->
    Ctx = extension_ctx(Era),
    try call_extension(Fun, Params, Ctx) of
        {ok, Result} when is_map(Result) ->
            {ok, Result, State};
        {error, {mcp_method_error, Code, Message, Data}} ->
            {error, Code, Message, Data, State};
        {error, Reason} ->
            {error, ?MCP_ERROR_INTERNAL, <<"Extension method failed">>,
             #{<<"method">> => Method, <<"error">> => format_error_text(Reason)},
             State};
        Result when is_map(Result) ->
            {ok, Result, State};
        _ ->
            {error, ?MCP_ERROR_INTERNAL,
             <<"Extension method did not return a result object">>,
             #{<<"method">> => Method}, State}
    catch
        _:Exception ->
            {error, ?MCP_ERROR_INTERNAL, <<"Extension method exception">>,
             #{<<"method">> => Method,
               <<"error">> => format_error_text(Exception)}, State}
    end.

-dialyzer({nowarn_function, call_extension/3}).
call_extension(Fun, Params, Ctx) when is_function(Fun, 2) ->
    Fun(Params, Ctx);
call_extension(Fun, Params, _Ctx) when is_function(Fun, 1) ->
    Fun(Params).

extension_ctx(legacy) ->
    #{era => legacy, client_info => #{}, client_capabilities => #{}};
extension_ctx(Era) when is_map(Era) ->
    #{era => modern,
      client_info => maps:get(client_info, Era, #{}),
      client_capabilities => maps:get(client_capabilities, Era, #{})}.

%% @private 只收 binary 方法名 → 1/2 元函数；其余条目丢弃并记一条告警。
normalize_methods(Methods) when is_map(Methods) ->
    maps:filter(fun(Name, Fun) when is_binary(Name),
                                    (is_function(Fun, 1) orelse
                                     is_function(Fun, 2)) ->
                        true;
                   (Name, _Fun) ->
                        logger:warning("MCP server ignores invalid extension "
                                       "method entry: ~p", [Name]),
                        false
                end, Methods);
normalize_methods(_) ->
    #{}.

%%====================================================================
%% 内部函数 - 资源方法
%%====================================================================

%% @private 列出资源（配了 Skills 时附上 skill 文件）
handle_resources_list(_Params, #state{resources = Resources} = State, Era) ->
    ResourceList = [beamai_mcp_types:resource_to_map(R) ||
                    R <- sorted_by_id(maps:values(Resources),
                                      fun(#mcp_resource{uri = Uri}) -> Uri end)],
    {ok, #{<<"resources">> => ResourceList ++ skill_resources(Era, State)}, State}.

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
handle_resources_read(#{<<"uri">> := Uri} = Params, State, Era) when is_binary(Uri) ->
    case handle_skill_read(Uri, Era, State) of
        not_skill when is_map(Era) -> handle_modern_resource_read(Uri, State, Era);
        not_skill -> handle_resources_read(Params, State);
        Result -> Result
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
                           server_capabilities = Caps, push = Push,
                           skills_enabled = SkillsEnabled} = State) ->
    NewCaps = Caps#mcp_server_capabilities{
        tools = primitive_capability(map_size(Tools) > 0, Push),
        resources = primitive_capability(
                      map_size(Resources) > 0 orelse SkillsEnabled, Push),
        prompts = primitive_capability(map_size(Prompts) > 0, Push)
    },
    State#state{server_capabilities = NewCaps}.

%% @private 原语能力位：空表不报；有推送能力时带 listChanged。
primitive_capability(false, _Push) -> false;
primitive_capability(true, true) -> #{list_changed => true};
primitive_capability(true, false) -> true.

%% @private 推送能力：`push' 显式给 true / false 为准；缺省看是否配了
%% 广播 hub（subscription_registry）。
push_enabled(Config) ->
    case maps:get(push, Config, auto) of
        true -> true;
        false -> false;
        _ -> is_pid(maps:get(subscription_registry, Config, undefined))
    end.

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
        ?MCP_METHOD_RESOURCES_READ,
        ?MCP_METHOD_SKILLS_LIST,
        ?MCP_METHOD_SKILLS_GET,
        ?MCP_METHOD_RESOURCES_DIRECTORY_READ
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
cache_family(?MCP_METHOD_SKILLS_LIST) -> skills_list;
cache_family(?MCP_METHOD_SKILLS_GET) -> skills_get;
cache_family(?MCP_METHOD_RESOURCES_DIRECTORY_READ) -> resources_directory;
cache_family(_) -> private.

%% @private Stable wire output is required for client-side cache hits.
sorted_by_id(Items, KeyFun) ->
    lists:sort(fun(A, B) -> KeyFun(A) =< KeyFun(B) end, Items).
