%%%-------------------------------------------------------------------
%%% @doc MCP 客户端
%%%
%%% 使用 gen_statem 实现 MCP 客户端状态机。
%%% 支持连接 MCP 服务器、调用工具、访问资源等操作。
%%%
%%% == 状态转换 ==
%%%
%%% ```
%%% disconnected -> connecting -> connected
%%%                     |             |
%%%                     v             v
%%%                  [error]     disconnected
%%% ```
%%%
%%% == 使用示例 ==
%%%
%%% ```erlang
%%% %% 启动客户端
%%% {ok, Pid} = beamai_mcp_client:start_link(#{
%%%     transport => stdio,
%%%     command => "npx",
%%%     args => ["-y", "@modelcontextprotocol/server-filesystem", "/tmp"],
%%%     client_info => #{name => <<"my-client">>, version => <<"1.0">>}
%%% }).
%%%
%%% %% 列出工具
%%% {ok, Tools} = beamai_mcp_client:list_tools(Pid).
%%%
%%% %% 调用工具
%%% {ok, Result} = beamai_mcp_client:call_tool(Pid, <<"read_file">>,
%%%                                           #{<<"path">> => <<"/tmp/test.txt">>}).
%%% ```
%%%
%%% == 可选配置 ==
%%%
%%% - `client_capabilities'：声明的客户端能力（wire 形状的 map）。modern 请求
%%%   放进 `_meta' 的 clientCapabilities，legacy 放进 initialize。缺省：legacy
%%%   沿用 roots + sampling；modern 在配了 `input_required_handler' 时声明
%%%   elicitation（form + url）/ sampling / roots（handler 负责答这些请求），
%%%   否则为空——服务端的 -32021 能力闸据此判断。
%%% - `extensions'：`#{ExtensionId => Settings}'，并进能力的 `extensions'。
%%% - `trace_context'：W3C Trace Context（SEP-414），map 或零参函数（每条请求
%%%   现取当前 span）；只放行 traceparent / tracestate / baggage 三个键进 `_meta'。
%%% - `response_cache'（缺省 true）/ `cache_max_entries'（缺省 512）：按服务端
%%%   的 ttlMs / cacheScope 缓存可缓存方法的结果（进程私有 ETS）；收到
%%%   list_changed / resources/updated 通知时失效对应条目。
%%% - tools/list 拿到的 inputSchema 会被记住：之后 modern 的 tools/call 按
%%%   `x-mcp-header' 声明自动带 `Mcp-Param-*' 头（HTTP 传输）。
%%%
%%% == Skills 扩展（SEP-2640）==
%%%
%%% `list_skills/1'、`get_skill/2'、`read_skill_file/3'、`load_skill/2,3'、
%%% `read_resource_directory/2' 在调用方进程里跑，规范写成 MUST 的宿主义务里
%%% **取回与核对**这一半落在这里：
%%%
%%% - 没看到 server 的声明就不发 `skills/*'（本地回
%%%   `{error, {extension_not_declared, server, Ext}}'）；本端也要在 `extensions'
%%%   选项里声明它（`#{<<"io.modelcontextprotocol/skills">> => #{}}'），否则本地回
%%%   `{error, {extension_not_declared, client, Ext}}'——不声明服务端会回 -32021；
%%%   server 没声明 `directoryRead: true' 时不发目录读取；
%%% - 清单项形状不合规的：`list_skills' 丢掉并记 warning，`get_skill' 报错；
%%% - 每个取回的文件核对 `digest' 与 `size'；清单外的文件本地就拒；
%%% - `SKILL.md' 的 frontmatter 与清单项逐字段相等；
%%% - 不预取：`load_skill' 只取 `SKILL.md'，附属文件用到才 `read_skill_file'；
%%% - 上限 512 文件 / 16 MiB；`"dynamic"' 的 skill 没有内容完整性，要
%%%   `allow_dynamic => true' 才加载。
%%%
%%% 核对不过一律是 `{error, {skill_verification_failed, Reason, Detail}}'：这份
%%% 内容**不能用**，恢复办法是 `get_skill/2' 取当前清单项再来。规范留给宿主的
%%% 策略（标注来源 server、按 (server, uri) 记身份、审批与清单绑定、忽略
%%% `allowed-tools' 这类放宽权限的 frontmatter）不在本模块里。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_mcp_client).

-behaviour(gen_statem).

-include("beamai_mcp.hrl").

%% 传输层轮询间隔。recv(0) 只取“当前已到”的数据，
%% 没拼完时靠这个间隔再来一轮。
-define(MCP_RECV_POLL_INTERVAL, 100).

%%====================================================================
%% API 导出
%%====================================================================

-export([
    start_link/1,
    stop/1,
    await_connected/1,
    await_connected/2
]).

%% 生命周期
-export([
    initialize/1,
    ping/1
]).

%% 工具
-export([
    list_tools/1,
    list_tools/2,
    call_tool/3,
    call_tool/4
]).

%% 资源
-export([
    list_resources/1,
    list_resources/2,
    read_resource/2,
    read_resource/3,
    subscribe_resource/2,
    unsubscribe_resource/2
]).

%% 提示
-export([
    list_prompts/1,
    list_prompts/2,
    get_prompt/3,
    get_prompt/4
]).

%% 状态查询
-export([
    get_state/1,
    get_capabilities/1,
    get_client_capabilities/1
]).

%% Skills 扩展（SEP-2640）
-export([
    skills_extension/1,
    list_skills/1,
    get_skill/2,
    read_skill_file/3,
    load_skill/2,
    load_skill/3,
    read_resource_directory/2
]).

%% 通用请求 / completion / 缓存
-export([
    request/3,
    request/4,
    complete/3,
    complete/4,
    invalidate_cache/1
]).

%%====================================================================
%% gen_statem 回调
%%====================================================================

-export([
    init/1,
    callback_mode/0,
    terminate/3,
    code_change/4
]).

%% 状态处理
-export([
    disconnected/3,
    connecting/3,
    connected/3
]).

%%====================================================================
%% 类型定义
%%====================================================================

-record(data, {
    %% 配置
    config :: map(),
    client_info :: map(),
    %% 传输层
    transport_mod :: module(),
    transport_state :: term(),
    %% 会话信息
    session_id :: binary() | undefined,
    server_info :: map() | undefined,
    server_capabilities :: map() | undefined,
    protocol_version :: binary() | undefined,
    %% 请求追踪
    pending_requests = #{} :: #{term() => {pid(), reference()}},
    request_id = 1 :: pos_integer(),
    awaiting_connect = [] :: [gen_statem:from()],
    last_error :: term() | undefined,
    %% MRTR automatic completion.
    input_required_handler ::
        fun((map()) -> {ok, map()} | {error, term()}) | undefined,
    max_input_rounds = 8 :: pos_integer(),
    pending_contexts = #{} ::
        #{term() => #{method := binary(), params := map(),
                      rounds := pos_integer()}},
    modern_protocol = false :: boolean(),
    %% 声明的客户端能力（wire map；undefined = 按时代取缺省）
    client_capabilities = undefined :: map() | undefined,
    extensions = #{} :: map(),
    trace_context = undefined :: map() | fun(() -> map()) | undefined,
    %% 结果缓存（进程私有 ETS；undefined = 关闭）
    cache = undefined :: ets:tid() | undefined,
    cache_max_entries = 512 :: pos_integer(),
    %% tools/list 拿到的 inputSchema（按工具名），用于 Mcp-Param-* 头
    tool_schemas = #{} :: #{binary() => map()},
    %% 超时配置
    init_timeout :: pos_integer(),
    default_timeout :: pos_integer(),
    tool_timeout :: pos_integer()
}).

%%====================================================================
%% API 函数
%%====================================================================

%% @doc 启动 MCP 客户端
%%
%% @param Config 客户端配置
%% @returns {ok, Pid} | {error, Reason}
-spec start_link(map()) -> {ok, pid()} | {error, term()}.
start_link(Config) ->
    gen_statem:start_link(?MODULE, Config, []).

%% @doc 停止客户端
-spec stop(pid()) -> ok.
stop(Pid) ->
    gen_statem:stop(Pid).

%% @doc 等待自动 initialize 完成
%%
%% `start_link/1' 保持异步语义；调用方可用本函数拿到连接失败的原始原因。
-spec await_connected(pid()) -> ok | {error, term()}.
await_connected(Pid) ->
    await_connected(Pid, 30000).

%% @doc 等待自动 initialize 完成（指定超时）
-spec await_connected(pid(), timeout()) -> ok | {error, term()}.
await_connected(Pid, Timeout) ->
    gen_statem:call(Pid, await_connected, Timeout).

%% @doc 手动初始化连接
-spec initialize(pid()) -> ok | {error, term()}.
initialize(Pid) ->
    gen_statem:call(Pid, initialize).

%% @doc 发送 ping
-spec ping(pid()) -> ok | {error, term()}.
ping(Pid) ->
    gen_statem:call(Pid, ping).

%% @doc 列出工具
-spec list_tools(pid()) -> {ok, map()} | {error, term()}.
list_tools(Pid) ->
    list_tools(Pid, undefined).

-spec list_tools(pid(), binary() | undefined) -> {ok, map()} | {error, term()}.
list_tools(Pid, Cursor) ->
    gen_statem:call(Pid, {list_tools, Cursor}).

%% @doc 调用工具
-spec call_tool(pid(), binary(), map()) -> {ok, term()} | {error, term()}.
call_tool(Pid, Name, Arguments) ->
    call_tool(Pid, Name, Arguments, ?MCP_TOOL_CALL_TIMEOUT).

-spec call_tool(pid(), binary(), map(), timeout()) -> {ok, term()} | {error, term()}.
call_tool(Pid, Name, Arguments, Timeout) ->
    gen_statem:call(Pid, {call_tool, Name, Arguments}, Timeout).

%% @doc 列出资源
-spec list_resources(pid()) -> {ok, [map()]} | {error, term()}.
list_resources(Pid) ->
    list_resources(Pid, undefined).

-spec list_resources(pid(), binary() | undefined) -> {ok, [map()]} | {error, term()}.
list_resources(Pid, Cursor) ->
    gen_statem:call(Pid, {list_resources, Cursor}).

%% @doc 读取资源
-spec read_resource(pid(), binary()) -> {ok, term()} | {error, term()}.
read_resource(Pid, Uri) ->
    read_resource(Pid, Uri, ?MCP_DEFAULT_TIMEOUT).

-spec read_resource(pid(), binary(), timeout()) -> {ok, term()} | {error, term()}.
read_resource(Pid, Uri, Timeout) ->
    gen_statem:call(Pid, {read_resource, Uri}, Timeout).

%% @doc 订阅资源
-spec subscribe_resource(pid(), binary()) -> ok | {error, term()}.
subscribe_resource(Pid, Uri) ->
    gen_statem:call(Pid, {subscribe_resource, Uri}).

%% @doc 取消订阅资源
-spec unsubscribe_resource(pid(), binary()) -> ok | {error, term()}.
unsubscribe_resource(Pid, Uri) ->
    gen_statem:call(Pid, {unsubscribe_resource, Uri}).

%% @doc 列出提示
-spec list_prompts(pid()) -> {ok, [map()]} | {error, term()}.
list_prompts(Pid) ->
    list_prompts(Pid, undefined).

-spec list_prompts(pid(), binary() | undefined) -> {ok, [map()]} | {error, term()}.
list_prompts(Pid, Cursor) ->
    gen_statem:call(Pid, {list_prompts, Cursor}).

%% @doc 获取提示
-spec get_prompt(pid(), binary(), map()) -> {ok, term()} | {error, term()}.
get_prompt(Pid, Name, Arguments) ->
    get_prompt(Pid, Name, Arguments, ?MCP_DEFAULT_TIMEOUT).

-spec get_prompt(pid(), binary(), map(), timeout()) -> {ok, term()} | {error, term()}.
get_prompt(Pid, Name, Arguments, Timeout) ->
    gen_statem:call(Pid, {get_prompt, Name, Arguments}, Timeout).

%% @doc 获取客户端状态
-spec get_state(pid()) -> {ok, atom()}.
get_state(Pid) ->
    gen_statem:call(Pid, get_state).

%% @doc 获取服务器能力
-spec get_capabilities(pid()) -> {ok, map()} | {error, {not_connected, term()}}.
get_capabilities(Pid) ->
    gen_statem:call(Pid, get_capabilities).

%% @doc 本端声明的客户端能力（modern 放进请求信封、legacy 放进 initialize 的那一份）。
-spec get_client_capabilities(pid()) -> {ok, map()} | {error, term()}.
get_client_capabilities(Pid) ->
    gen_statem:call(Pid, get_client_capabilities).

%% @doc 按方法名发任意请求（扩展方法、skills/*、completion 等）。
%%
%% 结果与其它 API 一样去掉 modern 信封；可缓存方法同样走结果缓存。
-spec request(pid(), binary(), map()) -> {ok, map()} | {error, term()}.
request(Pid, Method, Params) ->
    request(Pid, Method, Params, ?MCP_DEFAULT_TIMEOUT).

%% @doc 同 request/3，指定超时。
-spec request(pid(), binary(), map(), timeout()) -> {ok, map()} | {error, term()}.
request(Pid, Method, Params, Timeout) when is_binary(Method), is_map(Params) ->
    gen_statem:call(Pid, {request, Method, Params}, Timeout).

%% @doc `completion/complete'：Ref 如 `#{<<"type">> => <<"ref/prompt">>,
%% <<"name">> => ...}'，Argument 如 `#{<<"name">> => ..., <<"value">> => ...}'。
-spec complete(pid(), map(), map()) -> {ok, map()} | {error, term()}.
complete(Pid, Ref, Argument) ->
    complete(Pid, Ref, Argument, undefined).

%% @doc 同 complete/3，另带 `context'（如已填的其它参数 `#{<<"arguments">> => ...}'）。
-spec complete(pid(), map(), map(), map() | undefined) -> {ok, map()} | {error, term()}.
complete(Pid, Ref, Argument, Context) when is_map(Ref), is_map(Argument) ->
    Params0 = #{<<"ref">> => Ref, <<"argument">> => Argument},
    Params = case Context of
        undefined -> Params0;
        _ when is_map(Context) -> Params0#{<<"context">> => Context}
    end,
    request(Pid, ?MCP_METHOD_COMPLETION_COMPLETE, Params).

%%--------------------------------------------------------------------
%% Skills 扩展（SEP-2640）
%%--------------------------------------------------------------------

%% @doc server 声明的 Skills 扩展设置（如 `#{<<"directoryRead">> => true}'）。
%%
%% server 没声明 ⇒ `{error, {extension_not_declared, server, ExtensionId}}'。
-spec skills_extension(pid()) -> {ok, map()} | {error, term()}.
skills_extension(Pid) ->
    case get_capabilities(Pid) of
        {ok, Caps} ->
            Extensions = case maps:get(<<"extensions">>, Caps, #{}) of
                E when is_map(E) -> E;
                _ -> #{}
            end,
            case maps:get(?MCP_EXTENSION_SKILLS, Extensions, undefined) of
                undefined ->
                    {error, {extension_not_declared, server, ?MCP_EXTENSION_SKILLS}};
                Settings when is_map(Settings) ->
                    {ok, Settings};
                _ ->
                    {ok, #{}}
            end;
        {error, _} = Error ->
            Error
    end.

%% @doc `skills/list' → 全部清单项（翻页取全；形状不合规的项丢掉并记 warning）。
%%
%% 空的或不全的清单**不能**当作「这个 server 没有 skill」：按 URI 加载始终可用。
-spec list_skills(pid()) -> {ok, [map()]} | {error, term()}.
list_skills(Pid) ->
    case ensure_skills(Pid) of
        {ok, _} ->
            case paginate(Pid, ?MCP_METHOD_SKILLS_LIST, #{}, <<"skills">>) of
                {ok, Entries} ->
                    {ok, lists:filtermap(fun valid_listed_entry/1, Entries)};
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

%% @doc `skills/get' → 一个清单项（当前快照）。
%%
%% 形状不合规 ⇒ `{error, {skill_verification_failed, bad_entry, _}}'；不认识的
%% URI 是协议错误（`-32602'，原样返回）。
-spec get_skill(pid(), binary()) -> {ok, map()} | {error, term()}.
get_skill(Pid, Uri) when is_binary(Uri) ->
    case ensure_skills(Pid) of
        {ok, _} ->
            case request(Pid, ?MCP_METHOD_SKILLS_GET, #{<<"uri">> => Uri}) of
                {ok, #{<<"skill">> := Entry}} ->
                    beamai_mcp_skills:validate_entry(Entry);
                {ok, _Other} ->
                    beamai_mcp_skills:validate_entry(undefined);
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

%% @doc 读 skill 的一个文件并核对：URI 必须在清单项的 `resources' 里，字节数与
%% SHA-256 都要对上（`"dynamic"' 的项无从核对，只确认在 skill 目录之内）。
%%
%% 清单外的文件本地就拒、不发请求。读取绕过结果缓存。返回
%% `#{uri, bytes, mime_type}'，文本内容另有 `text'。
-spec read_skill_file(pid(), map(), binary()) -> {ok, map()} | {error, term()}.
read_skill_file(Pid, Entry, Uri) when is_map(Entry), is_binary(Uri) ->
    case ensure_skills(Pid) of
        {ok, _} ->
            case listed_file(Entry, Uri) of
                ok -> fetch_skill_file(Pid, Entry, Uri);
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

%% @doc 同 `load_skill/3'，不带选项。
-spec load_skill(pid(), binary() | map()) -> {ok, map()} | {error, term()}.
load_skill(Pid, UriOrEntry) ->
    load_skill(Pid, UriOrEntry, #{}).

%% @doc 加载一个 skill：给 `SKILL.md' 的 URI（先 `skills/get' 取清单项）或已经拿到的清单项。
%%
%% 做完规范要求宿主做的几件事：清单项形状、上限、`SKILL.md' 的 digest / size、
%% frontmatter 逐字段相等。**只取 `SKILL.md'**，附属文件用到再 `read_skill_file/3'。
%% 返回 `#{entry, uri, skill_md, frontmatter}'。
%%
%% Opts：`max_files' / `max_bytes'（改上限）、`parse_yaml'（换完整的 YAML 解析器）、
%% `allow_dynamic'（缺省 false：`"dynamic"' 的 skill 要显式同意才加载）。
-spec load_skill(pid(), binary() | map(), map()) -> {ok, map()} | {error, term()}.
load_skill(Pid, UriOrEntry, Opts) when is_map(Opts) ->
    Fetched = case UriOrEntry of
        Uri when is_binary(Uri) -> get_skill(Pid, Uri);
        Entry -> beamai_mcp_skills:validate_entry(Entry)
    end,
    case Fetched of
        {ok, ValidEntry} -> load_valid_skill(Pid, ValidEntry, Opts);
        {error, _} = Error -> Error
    end.

%% @doc `resources/directory/read' → 直接子项（文件与子目录；翻页取全）。
%%
%% server 没声明 `directoryRead: true' ⇒ 本地回 `{error, directory_read_not_declared}'。
%% 目录里列出的文件**不扩充**手上的清单：清单里没有的文件不能读，要先 `get_skill/2' 刷新。
-spec read_resource_directory(pid(), binary()) -> {ok, [map()]} | {error, term()}.
read_resource_directory(Pid, Uri) when is_binary(Uri) ->
    case ensure_skills(Pid) of
        {ok, #{<<"directoryRead">> := true}} ->
            paginate(Pid, ?MCP_METHOD_RESOURCES_DIRECTORY_READ,
                     #{<<"uri">> => Uri}, <<"resources">>);
        {ok, _} ->
            {error, directory_read_not_declared};
        {error, _} = Error ->
            Error
    end.

%% @doc 清空这个客户端的结果缓存。
-spec invalidate_cache(pid()) -> ok.
invalidate_cache(Pid) ->
    gen_statem:call(Pid, invalidate_cache).

%%====================================================================
%% gen_statem 回调
%%====================================================================

callback_mode() ->
    [state_functions, state_enter].

init(Config) ->
    %% 提取配置
    ClientInfo = maps:get(client_info, Config, #{
        <<"name">> => <<"erlang-mcp-client">>,
        <<"version">> => <<"0.1.0">>
    }),
    InitTimeout = maps:get(init_timeout, Config, ?MCP_INIT_TIMEOUT),
    DefaultTimeout = maps:get(default_timeout, Config, ?MCP_DEFAULT_TIMEOUT),
    ToolTimeout = maps:get(tool_timeout, Config, ?MCP_TOOL_CALL_TIMEOUT),
    MaxInputRounds = maps:get(max_input_rounds, Config, 8),

    Data = #data{
        config = Config,
        client_info = ClientInfo,
        init_timeout = InitTimeout,
        default_timeout = DefaultTimeout,
        tool_timeout = ToolTimeout,
        input_required_handler = maps:get(input_required_handler, Config,
                                         undefined),
        max_input_rounds = MaxInputRounds,
        modern_protocol = maps:get(protocol_mode, Config, modern) =:= modern,
        client_capabilities = case maps:get(client_capabilities, Config,
                                            undefined) of
            Caps when is_map(Caps) -> Caps;
            _ -> undefined
        end,
        extensions = case maps:get(extensions, Config, #{}) of
            Ext when is_map(Ext) -> Ext;
            _ -> #{}
        end,
        trace_context = case maps:get(trace_context, Config, undefined) of
            TC when is_map(TC); is_function(TC, 0) -> TC;
            _ -> undefined
        end,
        cache = case maps:get(response_cache, Config, true) of
            false -> undefined;
            _ -> ets:new(beamai_mcp_client_cache, [set, private])
        end,
        cache_max_entries = case maps:get(cache_max_entries, Config, 512) of
            Max when is_integer(Max), Max > 0 -> Max;
            _ -> 512
        end
    },

    %% 自动连接
    case maps:get(auto_connect, Config, true) of
        true ->
            {ok, connecting, Data};
        false ->
            {ok, disconnected, Data}
    end.

terminate(_Reason, _State, #data{transport_mod = undefined}) ->
    ok;
terminate(_Reason, _State, #data{transport_mod = Mod, transport_state = TState}) ->
    Mod:close(TState),
    ok.

code_change(_Vsn, State, Data, _Extra) ->
    {ok, State, Data}.

%%====================================================================
%% 状态: disconnected
%%====================================================================

disconnected(enter, _OldState, Data) ->
    {keep_state, Data};

disconnected({call, From}, await_connected, Data) ->
    Reason = not_connected_reason(Data),
    {keep_state, Data,
     [{reply, From, {error, {connection_failed, Reason}}}]};

disconnected({call, From}, initialize, Data) ->
    {next_state, connecting, Data, [{reply, From, ok}]};

disconnected({call, From}, get_state, Data) ->
    {keep_state, Data, [{reply, From, {ok, disconnected}}]};

disconnected({call, From}, _, Data) ->
    Reason = not_connected_reason(Data),
    {keep_state, Data, [{reply, From, {error, {not_connected, Reason}}}]};

%% 静默吞掉迟到的 info：从 connecting/connected 掉下来时，在途的
%% send_after(100, recv_loop) 或传输层残留消息会追到这里——没有这条子句
%% 就是 function_clause 崩掉整个客户端。
disconnected(info, _Msg, Data) ->
    {keep_state, Data}.

%%====================================================================
%% 状态: connecting
%%====================================================================

%% enter 回调**不允许改状态**（callback_mode 含 state_enter，gen_statem 只接受
%% keep_state/repeat_state 系返回）。历史实现在这里做 transport 连接、失败时返回
%% {next_state, disconnected, ...}——一个干净的 {error, Reason}（stdio 命令不存在、
%% URL 不可达）会变成 bad_state_enter_return_from_state_function 崩溃，还顺着
%% start_link 带崩调用方。所以真正的连接动作挪到 state_timeout 0 事件里做。
connecting(enter, _OldState, Data) ->
    {keep_state, Data, [{state_timeout, 0, connect}]};

connecting(state_timeout, connect, #data{config = Config} = Data) ->
    case beamai_mcp_transport:create(Config) of
        {ok, {Mod, TState}} ->
            NewData = Data#data{
                transport_mod = Mod,
                transport_state = TState
            },
            %% 发送 initialize 请求
            {keep_state, NewData, [{state_timeout, 0, send_initialize}]};
        {error, Reason} ->
            %% 注意不能往 disconnected armed state_timeout：那个状态没有
            %% state_timeout 子句，事件到达即 function_clause
            logger:warning("MCP transport connect failed: ~p", [Reason]),
            disconnect_with_reason(Reason, Data)
    end;

connecting(state_timeout, send_initialize, Data) ->
    case send_initialize_request(Data) of
        {ok, NewData} ->
            %% 必须在 connecting 里就开始轮询传输层。
            %% 历史实现只在 connected(enter) 武装 recv_loop——而进入 connected
            %% 的唯一途径是收到 initialize 响应，响应又只能靠 recv_loop 从传输层
            %% 读上来：鸡生蛋死锁。实测任何传输、任何行为端正的 server，客户端
            %% 都在 connecting 干等到 init_timeout 然后掉 disconnected，
            %% list_tools/call_tool 永远 {error, not_connected}。
            self() ! recv_loop,
            {keep_state, NewData, [{state_timeout, Data#data.init_timeout, init_timeout}]};
        {error, Reason} ->
            logger:warning("MCP initialize send failed: ~p", [Reason]),
            disconnect_with_reason(Reason, Data)
    end;

connecting(state_timeout, init_timeout, Data) ->
    disconnect_with_reason(init_timeout, Data);

%% 轮询传输层读 initialize 响应（与 connected 的 recv_loop 同构；
%% handle_incoming_message 会把响应转成 {response, Id, Msg} 投回本进程，
%% 由下面既有的 {response, ...} 子句完成状态迁移）
connecting(info, recv_loop, #data{transport_mod = Mod, transport_state = TState} = Data) ->
    case Mod:recv(0, TState) of
        {ok, Message, NewTState} ->
            handle_incoming_message(Message, Data#data{transport_state = NewTState});
        %% 本轮没拼出完整消息，但传输层可能已经把响应分块收进了 NewTState。
        %% 必须穿着它继续轮询：gun 事件/port 数据已被取走，不会再来第二次，
        %% 回到调用前的 TState 等于把已到手的字节扔掉（分块越多越拼不完整）。
        {wait, NewTState} ->
            erlang:send_after(?MCP_RECV_POLL_INTERVAL, self(), recv_loop),
            {keep_state, Data#data{transport_state = NewTState}};
        {error, timeout} ->
            erlang:send_after(?MCP_RECV_POLL_INTERVAL, self(), recv_loop),
            {keep_state, Data};
        {error, no_pending_request} ->
            {keep_state, Data};
        {error, Reason} ->
            logger:warning("MCP transport recv failed during init: ~p", [Reason]),
            disconnect_with_reason(Reason, Data)
    end;

connecting(info, {response, ReqId, Response}, #data{pending_requests = Pending} = Data) ->
    case maps:get(ReqId, Pending, undefined) of
        undefined ->
            {keep_state, Data};
        {_From, _Ref} ->
            %% 处理 initialize 响应
            case handle_initialize_response(Response, Data) of
                {ok, NewData} ->
                    %% 发送 initialized 通知。返回的 state 必须穿下去：通知的
                    %% 确认（202/200）就在里面，既不占用在途请求位，也不会让
                    %% 下一个请求把这条迟到的确认当成自己的响应。
                    ProtocolData = set_transport_protocol(NewData),
                    NotifiedData = send_initialized_notification(ProtocolData),
                    {next_state, connected, NotifiedData#data{
                        pending_requests = maps:remove(ReqId, Pending)
                    }};
                {error, Reason} ->
                    disconnect_with_reason(Reason, Data)
            end
    end;

%% 静默吞掉未识别的 info：传输层的超时 / 连接失败通知（如
%% {beamai_mcp_http, Pid, Ref, timeout}）会直接落进来——没有这条子句就是
%% function_clause，客户端进程崩掉，调用方还卡在 await_connected 里。
%% 连接本身仍由 init_timeout 收尾，不必在这里提前断开。
connecting(info, Msg, Data) ->
    logger:debug("MCP client ignoring info in connecting: ~p", [Msg]),
    {keep_state, Data};

connecting({call, From}, get_state, Data) ->
    {keep_state, Data, [{reply, From, {ok, connecting}}]};

connecting({call, From}, await_connected, Data) ->
    Waiting = [From | Data#data.awaiting_connect],
    {keep_state, Data#data{awaiting_connect = Waiting}};

connecting({call, From}, _, Data) ->
    {keep_state, Data, [{reply, From, {error, initializing}}]}.

%%====================================================================
%% 状态: connected
%%====================================================================

connected(enter, _OldState, Data) ->
    %% 启动消息接收循环
    self() ! recv_loop,
    %% 连接握手成功；connect 期间排队进来的 await_connected 现在放行。
    Actions = [{reply, From, ok} || From <- Data#data.awaiting_connect],
    {keep_state, Data#data{awaiting_connect = []}, Actions};

connected(info, recv_loop, #data{transport_mod = Mod, transport_state = TState} = Data) ->
    %% 非阻塞接收
    case Mod:recv(0, TState) of
        {ok, Message, NewTState} ->
            NewData = Data#data{transport_state = NewTState},
            handle_incoming_message(Message, NewData);
        %% 同 connecting/3：半成品 state 也要穿线下去，否则大响应永远读不完。
        {wait, NewTState} ->
            erlang:send_after(?MCP_RECV_POLL_INTERVAL, self(), recv_loop),
            {keep_state, Data#data{transport_state = NewTState}};
        {error, timeout} ->
            %% 继续循环
            erlang:send_after(?MCP_RECV_POLL_INTERVAL, self(), recv_loop),
            {keep_state, Data};
        {error, no_pending_request} ->
            %% 请求响应已消费完；尾部的空 fin 事件不是连接故障。
            erlang:send_after(?MCP_RECV_POLL_INTERVAL, self(), recv_loop),
            {keep_state, Data};
        {error, Reason} ->
            disconnect_with_reason(Reason, Data)
    end;

connected(info, {response, ReqId, Response}, #data{pending_requests = Pending} = Data) ->
    case maps:take(ReqId, Pending) of
        {{From, _Ref}, NewPending} ->
            {NewData, Action} = handle_client_response(
                ReqId, Response, From, Data),
            case Action of
                {reply, Reply} ->
                    gen_statem:reply(From, Reply);
                noreply -> noreply
            end,
            case Action of
                {reply, _} ->
                    {keep_state, NewData#data{pending_requests = NewPending}};
                %% MRTR replacement requests are already registered in
                %% NewData; applying the original request's removal here
                %% would erase the retry.
                noreply -> {keep_state, NewData}
            end;
        error ->
            {keep_state, Data}
    end;

connected({call, From}, get_state, Data) ->
    {keep_state, Data, [{reply, From, {ok, connected}}]};

connected({call, From}, await_connected, Data) ->
    {keep_state, Data, [{reply, From, ok}]};

connected({call, From}, get_capabilities, #data{server_capabilities = Caps} = Data) ->
    Result = case Caps of
        undefined -> {error, not_available};
        _ -> {ok, Caps}
    end,
    {keep_state, Data, [{reply, From, Result}]};

connected({call, From}, ping, Data) ->
    case Data#data.modern_protocol of
        true ->
            Error = {error, {unsupported_in_modern_era, ping}},
            {keep_state, Data, [{reply, From, Error}]};
        false ->
            handle_call_request(?MCP_METHOD_PING, #{}, From, Data)
    end;

connected({call, From}, {list_tools, Cursor}, Data) ->
    handle_call_request(?MCP_METHOD_TOOLS_LIST, build_cursor_params(Cursor), From, Data);

connected({call, From}, {call_tool, Name, Arguments}, Data) ->
    handle_call_request(?MCP_METHOD_TOOLS_CALL,
                        #{<<"name">> => Name, <<"arguments">> => Arguments},
                        From, Data);

connected({call, From}, {list_resources, Cursor}, Data) ->
    handle_call_request(?MCP_METHOD_RESOURCES_LIST, build_cursor_params(Cursor), From, Data);

connected({call, From}, {read_resource, Uri}, Data) ->
    handle_call_request(?MCP_METHOD_RESOURCES_READ, #{<<"uri">> => Uri}, From, Data);

connected({call, From}, {subscribe_resource, Uri}, Data) ->
    handle_call_request(?MCP_METHOD_RESOURCES_SUBSCRIBE, #{<<"uri">> => Uri}, From, Data);

connected({call, From}, {unsubscribe_resource, Uri}, Data) ->
    handle_call_request(?MCP_METHOD_RESOURCES_UNSUBSCRIBE, #{<<"uri">> => Uri}, From, Data);

connected({call, From}, {list_prompts, Cursor}, Data) ->
    handle_call_request(?MCP_METHOD_PROMPTS_LIST, build_cursor_params(Cursor), From, Data);

connected({call, From}, {get_prompt, Name, Arguments}, Data) ->
    handle_call_request(?MCP_METHOD_PROMPTS_GET,
                        #{<<"name">> => Name, <<"arguments">> => Arguments},
                        From, Data);

connected({call, From}, {request, Method, Params}, Data) ->
    handle_call_request(Method, Params, From, Data);

%% 不读也不写结果缓存（skill 文件：要缓存就缓存核对过的字节）
connected({call, From}, {request_uncached, Method, Params}, Data) ->
    send_call_request(Method, Params, From, Data, bypass);

connected({call, From}, get_client_capabilities, Data) ->
    Caps = case Data#data.modern_protocol of
        true -> modern_capabilities(Data);
        false -> legacy_capabilities(Data)
    end,
    {keep_state, Data, [{reply, From, {ok, Caps}}]};

connected({call, From}, invalidate_cache, Data) ->
    cache_clear(Data),
    {keep_state, Data, [{reply, From, ok}]};

%% 未识别的 call 要回复而不是崩：没有这条子句，`initialize/1' 打到已连接的
%% 客户端就是 function_clause——客户端进程崩掉，调用方还卡在 gen_statem:call 里。
connected({call, From}, Unsupported, Data) ->
    {keep_state, Data, [{reply, From, {error, {unsupported_in_state, connected, Unsupported}}}]};

%% 静默吞掉未识别的 info：stdio 传输的端口归本进程所有（connecting 阶段
%% open_port），子进程退出的 {Port, {exit_status,_}} / {'EXIT', Port, _} 会
%% 直接落进来——没有这条子句就是 function_clause，MCP server 子进程一退出
%% 就带崩客户端。
connected(info, Msg, Data) ->
    logger:debug("MCP client ignoring info in connected: ~p", [Msg]),
    {keep_state, Data}.

%%====================================================================
%% 内部函数 - 请求处理辅助
%%====================================================================

%% @private 处理标准请求调用
%%
%% 统一处理 connected 状态下的请求发送模式，减少重复代码。
%%
%% @param Method JSON-RPC 方法名
%% @param Params 请求参数
%% @param From 调用者
%% @param Data 状态数据
%% @returns gen_statem 响应
-spec handle_call_request(binary(), map(), gen_statem:from(), #data{}) ->
    gen_statem:event_handler_result(atom()).
handle_call_request(Method, Params, From, Data) ->
    case cache_lookup(Method, Params, Data) of
        {hit, Result} ->
            {keep_state, Data, [{reply, From, normalize_result({ok, Result})}]};
        miss ->
            send_call_request(Method, Params, From, Data)
    end.

send_call_request(Method, Params, From, Data) ->
    send_call_request(Method, Params, From, Data, use).

send_call_request(Method, Params, From, Data, CacheMode) ->
    case send_request(Method, Params, From, Data) of
        {ok, NewData} ->
            ReqId = NewData#data.request_id - 1,
            Context = #{method => Method, params => Params, rounds => 1,
                        cache => CacheMode},
            {keep_state, NewData#data{
                pending_contexts =
                    (Data#data.pending_contexts)#{ReqId => Context}}};
        {error, Reason} ->
            {keep_state, Data, [{reply, From, {error, Reason}}]}
    end.

%% @private Complete an MCP 2026 input_required result automatically.
%%
%% The callback receives inputRequests only. Missing callbacks decline; both
%% decline and callback failures are structured final results rather than an
%% unbounded retry loop.
handle_client_response(ReqId, Response, From,
                       #data{pending_contexts = Contexts} = Data) ->
    Result = extract_result(Response),
    case maps:take(ReqId, Contexts) of
        {#{method := ?MCP_METHOD_TOOLS_CALL} = Context, Remaining}
        when element(1, Result) =:= ok ->
            handle_input_required(
                ReqId, element(2, Result), Context, From, Remaining, Data);
        {Context, Remaining} ->
            Data1 = remember_result(Context, Result, Data),
            {Data1#data{pending_contexts = Remaining},
             {reply, normalize_result(Result)}};
        error ->
            {Data, {reply, normalize_result(Result)}}
    end.

%% @private 成功结果：写缓存；tools/list 的 inputSchema 记下来供 Mcp-Param-*。
remember_result(#{cache := bypass}, _Result, Data) ->
    Data;
remember_result(#{method := Method, params := Params}, {ok, Result}, Data)
  when is_map(Result) ->
    cache_store(Method, Params, Result, Data),
    case Method of
        ?MCP_METHOD_TOOLS_LIST -> remember_tool_schemas(Result, Data);
        _ -> Data
    end;
remember_result(_Context, _Result, Data) ->
    Data.

remember_tool_schemas(#{<<"tools">> := Tools}, #data{tool_schemas = Known} = Data)
  when is_list(Tools) ->
    Schemas = lists:foldl(
        fun(#{<<"name">> := Name, <<"inputSchema">> := Schema}, Acc)
              when is_binary(Name), is_map(Schema) ->
                Acc#{Name => Schema};
           (_, Acc) ->
                Acc
        end, Known, Tools),
    Data#data{tool_schemas = Schemas};
remember_tool_schemas(_Result, Data) ->
    Data.

%% @private Client APIs return domain results, not the modern wire envelope.
normalize_result({ok, Result}) when is_map(Result) ->
    case maps:get(<<"resultType">>, Result, undefined) of
        <<"complete">> ->
            {ok, maps:without(
                   [<<"resultType">>, <<"cache">>, <<"ttlMs">>,
                    <<"cacheScope">>, <<"_meta">>],
                   Result)};
        _ ->
            {ok, Result}
    end;
normalize_result(Result) ->
    Result.

handle_input_required(ReqId,
                      #{<<"resultType">> := <<"input_required">>,
                        <<"inputRequests">> := Requests,
                        <<"requestState">> := RequestState} = Original,
                      #{params := Params, rounds := Rounds} = Context,
	                      From, Remaining,
                      #data{input_required_handler = Handler,
                            max_input_rounds = MaxRounds} = Data) ->
    case Rounds >= MaxRounds of
        true ->
            {Data#data{pending_contexts = Remaining},
             {reply, {error,
                      Original#{<<"resultType">> => <<"input_limit_reached">>}}}};
        false ->
            case call_input_handler(Handler, Requests) of
                {ok, InputResponses} ->
                    RetryParams = Params#{
                        <<"inputResponses">> => InputResponses,
                        <<"requestState">> => RequestState
                    },
                    case send_request(?MCP_METHOD_TOOLS_CALL, RetryParams,
                                      From, Data) of
                        {ok, SentData} ->
                            NewReqId = SentData#data.request_id - 1,
                            %% The caller has not removed the original pending
                            %% request yet, and send_request starts from that
                            %% same map. Replace the original entry before the
                            %% connected handler applies its removal.
                            RetryPending =
                                maps:remove(ReqId, SentData#data.pending_requests),
                            {SentData#data{
                                pending_requests = RetryPending#{
                                    NewReqId => {From, make_ref()}},
                                pending_contexts =
                                    Remaining#{NewReqId =>
                                                   Context#{rounds => Rounds + 1}}
                             }, noreply};
                        {error, Reason} ->
                            {Data#data{pending_contexts = Remaining},
                             {reply, {error, {retry_failed, Reason}}}}
                    end;
                {error, Reason} ->
                    {Data#data{pending_contexts = Remaining},
                     {reply, {error, Original#{
                         <<"resultType">> => <<"input_declined">>,
                         <<"reason">> => Reason}}}}
            end
    end;
handle_input_required(_ReqId, Result, _Context, _From, Remaining, Data) ->
    {Data#data{pending_contexts = Remaining},
     {reply, normalize_result({ok, Result})}}.

call_input_handler(undefined, _Requests) ->
    {error, declined};
call_input_handler(Handler, Requests) ->
    try Handler(Requests) of
        {ok, _} = Ok -> Ok;
        {error, _} = Error -> Error
    catch
        _:Reason -> {error, Reason}
    end.

%% @private 构建带游标的参数
%%
%% 用于分页请求（list_tools, list_resources, list_prompts）。
-spec build_cursor_params(binary() | undefined) -> map().
build_cursor_params(undefined) -> #{};
build_cursor_params(Cursor) -> #{<<"cursor">> => Cursor}.

%% @private 降级前保留失败原因，并立刻回复所有在途调用/等待连接方。
%%
%% 过去这里只转 disconnected：调用方只看到 not_connected / initializing，
%% HTTP 401、响应过大、连接被拒等原因只能翻日志；connected 下 recv 失败时
%% pending_requests 更是一个都不回，所有调用都干等到自身超时。
-spec disconnect_with_reason(term(), #data{}) ->
    gen_statem:event_handler_result(atom()).
disconnect_with_reason(Reason, Data) ->
    #data{pending_requests = Pending, awaiting_connect = Awaiting} = Data,
    Error = {error, {connection_failed, Reason}},
    ReplyActions =
        [{reply, From, Error} ||
            {From, _Ref} <- maps:values(Pending), From =/= undefined] ++
        [{reply, From, Error} || From <- Awaiting],
    NewData = Data#data{
        last_error = Reason,
        pending_requests = #{},
        awaiting_connect = []
    },
    {next_state, disconnected, NewData, ReplyActions}.

%% @private disconnected 下的错误要带上历史原因，否则调用方只能拿到状态。
not_connected_reason(#data{last_error = Reason}) ->
    case Reason of
        undefined -> unknown;
        _ -> Reason
    end.

%% @private 把 initialize 协商后的版本交给支持该可选回调的传输层。
set_transport_protocol(#data{transport_mod = Mod, transport_state = TState,
                             protocol_version = Version} = Data) ->
    case erlang:function_exported(Mod, set_protocol_version, 2) of
        true ->
            NewTState = Mod:set_protocol_version(Version, TState),
            Data#data{transport_state = NewTState};
        false ->
            Data
    end.

%%====================================================================
%% 内部函数 - 初始化
%%====================================================================

%% @private 发送 initialize 请求
send_initialize_request(#data{client_info = ClientInfo} = Data) ->
    BaseParams = #{
        <<"protocolVersion">> => ?MCP_PROTOCOL_VERSION,
        <<"capabilities">> => legacy_capabilities(Data),
        <<"clientInfo">> => ClientInfo
    },
    case Data#data.modern_protocol of
        true ->
            send_modern_discovery(Data);
        false ->
            Params = BaseParams,
            ReqId = make_request_id(Data),
            Message = beamai_mcp_jsonrpc:encode_request(
                ReqId, ?MCP_METHOD_INITIALIZE, Params),
            case send_message(Message, Data) of
                {ok, NewData} ->
                    {ok, NewData#data{
                        pending_requests = #{ReqId => {undefined, make_ref()}},
                        request_id = Data#data.request_id + 1
                    }};
                Error ->
                    Error
            end
    end.

%% @private Modern clients discover instead of creating a session.
send_modern_discovery(Data) ->
    Params = #{<<"_meta">> => modern_meta(Data)},
    ReqId = make_request_id(Data),
    Message = beamai_mcp_jsonrpc:encode_request(
        ReqId, ?MCP_METHOD_SERVER_DISCOVER, Params),
    case send_message(Message, Data) of
        {ok, NewData} ->
            {ok, NewData#data{
                pending_requests = #{ReqId => {undefined, make_ref()}},
                request_id = Data#data.request_id + 1
            }};
        Error ->
            Error
    end.

modern_meta(#data{client_info = ClientInfo} = Data) ->
    Base = #{
        ?MCP_META_PROTOCOL_VERSION => ?MCP_MODERN_PROTOCOL_VERSION,
        ?MCP_META_CLIENT_INFO => ClientInfo,
        ?MCP_META_CLIENT_CAPABILITIES => modern_capabilities(Data)
    },
    maps:merge(trace_meta(Data), Base).

%% @private modern 请求声明的 clientCapabilities（-32021 能力闸据此判断）。
%% 显式配置优先；配了 input_required_handler 时声明它能答的三类请求。
modern_capabilities(#data{client_capabilities = undefined,
                          input_required_handler = Handler} = Data) ->
    Base = case Handler of
        undefined -> #{};
        _ -> #{<<"elicitation">> => #{<<"form">> => #{}, <<"url">> => #{}},
               <<"sampling">> => #{},
               <<"roots">> => #{}}
    end,
    with_extensions(Base, Data);
modern_capabilities(#data{client_capabilities = Caps} = Data) ->
    with_extensions(Caps, Data).

%% @private legacy initialize 的 capabilities：缺省沿用历史值。
legacy_capabilities(#data{client_capabilities = undefined} = Data) ->
    with_extensions(#{<<"roots">> => #{<<"listChanged">> => true},
                      <<"sampling">> => #{}}, Data);
legacy_capabilities(#data{client_capabilities = Caps} = Data) ->
    with_extensions(Caps, Data).

with_extensions(Caps, #data{extensions = Ext}) when map_size(Ext) =:= 0 ->
    Caps;
with_extensions(Caps, #data{extensions = Ext}) ->
    Existing = case maps:get(<<"extensions">>, Caps, #{}) of
        M when is_map(M) -> M;
        _ -> #{}
    end,
    Caps#{<<"extensions">> => maps:merge(Existing, Ext)}.

%% @private 按**已存在的** atom 键取值；该 atom 不存在 ⇒ map 里不可能有这个键
existing_atom_get(Key, Map) ->
    try maps:get(binary_to_existing_atom(Key, utf8), Map, undefined)
    catch error:badarg -> undefined
    end.

%% @private W3C Trace Context（SEP-414）：只放行三个标准键，值转 binary。
trace_meta(#data{trace_context = undefined}) ->
    #{};
trace_meta(#data{trace_context = TC}) ->
    Map = case TC of
        F when is_function(F, 0) ->
            try F() catch _:_ -> #{} end;
        M -> M
    end,
    case is_map(Map) of
        true ->
            lists:foldl(fun(Key, Acc) ->
                %% 不用 binary_to_atom/2：atom 不回收，不从任何输入新建 atom
                case maps:get(Key, Map, existing_atom_get(Key, Map)) of
                    undefined -> Acc;
                    Value -> Acc#{Key => to_binary(Value)}
                end
            end, #{}, ?MCP_TRACE_META_KEYS);
        false ->
            #{}
    end.

to_binary(V) when is_binary(V) -> V;
to_binary(V) when is_list(V) -> unicode:characters_to_binary(V);
to_binary(V) when is_atom(V) -> atom_to_binary(V, utf8);
to_binary(V) when is_integer(V) -> integer_to_binary(V);
to_binary(V) -> unicode:characters_to_binary(io_lib:format("~p", [V])).

%% @private 处理 initialize 响应
handle_initialize_response(#{<<"result">> := Result}, Data) ->
    ServerInfo = maps:get(<<"serverInfo">>, Result, #{}),
    Capabilities = maps:get(<<"capabilities">>, Result, #{}),
    Version = maps:get(<<"protocolVersion">>, Result,
        case Data#data.modern_protocol of
            true -> ?MCP_MODERN_PROTOCOL_VERSION;
            false -> ?MCP_PROTOCOL_VERSION
        end),
    {ok, Data#data{
        server_info = ServerInfo,
        server_capabilities = Capabilities,
        protocol_version = Version
    }};
handle_initialize_response(#{<<"error">> := Error}, _Data) ->
    {error, Error};
handle_initialize_response(_, _Data) ->
    {error, invalid_response}.

%% @private 发送 initialized 通知
%% 通知没有响应体，发送失败不阻断握手；返回穿过 state 的 Data 供调用方接续。
-spec send_initialized_notification(#data{}) -> #data{}.
send_initialized_notification(#data{transport_mod = Mod, transport_state = TState} = Data) ->
    case Data#data.modern_protocol of
        true -> Data;
        false ->
            Message = beamai_mcp_jsonrpc:encode_notification(
                ?MCP_NOTIFY_INITIALIZED, #{}),
            case Mod:send(Message, TState) of
                {ok, NewTState} -> Data#data{transport_state = NewTState};
                {error, Reason} ->
                    logger:debug("MCP initialized notification failed: ~p",
                                 [Reason]),
                    Data
            end
    end.

%% @private 发送请求
send_request(Method, Params, From, Data) ->
    FinalParams = case Data#data.modern_protocol of
        true ->
            Params#{<<"_meta">> => modern_meta(Data)};
        false ->
            case trace_meta(Data) of
                Trace when map_size(Trace) =:= 0 -> Params;
                Trace -> Params#{<<"_meta">> => Trace}
            end
    end,
    ReqId = make_request_id(Data),
    Message = case maps:size(FinalParams) =:= 0 of
        true -> beamai_mcp_jsonrpc:encode_request(ReqId, Method);
        false -> beamai_mcp_jsonrpc:encode_request(ReqId, Method, FinalParams)
    end,
    Headers = param_headers(Method, Params, Data),
    case send_message(Message, Headers, Data) of
        {ok, NewData} ->
            {ok, NewData#data{
                pending_requests = maps:put(ReqId, {From, make_ref()},
                                            Data#data.pending_requests),
                request_id = Data#data.request_id + 1
            }};
        Error ->
            Error
    end.

%% @private 发送消息
send_message(Message, Data) ->
    send_message(Message, [], Data).

%% @private 带每请求额外头发送（只有实现了可选回调 send_with_headers/3 的
%% 传输才用得上；其余传输忽略额外头）。
send_message(Message, Headers, #data{transport_mod = Mod,
                                     transport_state = TState} = Data) ->
    Result = case Headers =/= [] andalso
                  erlang:function_exported(Mod, send_with_headers, 3) of
        true -> Mod:send_with_headers(Message, Headers, TState);
        false -> Mod:send(Message, TState)
    end,
    case Result of
        {ok, NewTState} ->
            {ok, Data#data{transport_state = NewTState}};
        Error ->
            Error
    end.

%% @private SEP-2243：modern tools/call 按已知 inputSchema 的 x-mcp-header
%% 声明组 Mcp-Param-* 头；schema 未知或不合规 ⇒ 不带（服务端自会报错）。
param_headers(?MCP_METHOD_TOOLS_CALL, #{<<"name">> := Name} = Params,
              #data{modern_protocol = true, tool_schemas = Schemas}) ->
    case maps:get(Name, Schemas, undefined) of
        undefined -> [];
        Schema ->
            Args = case maps:get(<<"arguments">>, Params, #{}) of
                A when is_map(A) -> A;
                _ -> #{}
            end,
            case beamai_mcp_param_headers:build_headers(Schema, Args) of
                {ok, Headers} -> Headers;
                {error, _} -> []
            end
    end;
param_headers(_Method, _Params, _Data) ->
    [].

%%====================================================================
%% 内部函数 - 结果缓存
%%====================================================================

%% @private 规范允许缓存的读操作（加 Skills 扩展的三个）；tools/call、
%% prompts/get 等不缓存。
cacheable_method(?MCP_METHOD_TOOLS_LIST) -> true;
cacheable_method(?MCP_METHOD_RESOURCES_LIST) -> true;
cacheable_method(?MCP_METHOD_RESOURCES_TEMPLATES_LIST) -> true;
cacheable_method(?MCP_METHOD_RESOURCES_READ) -> true;
cacheable_method(?MCP_METHOD_PROMPTS_LIST) -> true;
cacheable_method(?MCP_METHOD_SKILLS_LIST) -> true;
cacheable_method(?MCP_METHOD_SKILLS_GET) -> true;
cacheable_method(?MCP_METHOD_RESOURCES_DIRECTORY_READ) -> true;
cacheable_method(_) -> false.

cache_lookup(_Method, _Params, #data{cache = undefined}) ->
    miss;
cache_lookup(Method, Params, #data{cache = Tab}) ->
    case cacheable_method(Method) of
        false -> miss;
        true ->
            Key = {Method, Params},
            Now = erlang:monotonic_time(millisecond),
            case ets:lookup(Tab, Key) of
                [{Key, Result, ExpiresAt}] when ExpiresAt > Now ->
                    {hit, Result};
                [_] ->
                    ets:delete(Tab, Key),
                    miss;
                [] ->
                    miss
            end
    end.

%% @private 只在服务端给了 ttlMs > 0 与合法 cacheScope 时写入；超上限先扔
%% 过期的，再按到期时间从早到晚扔。
cache_store(_Method, _Params, _Result, #data{cache = undefined}) ->
    ok;
cache_store(Method, Params, Result, #data{cache = Tab, cache_max_entries = Max}) ->
    case cacheable_method(Method) andalso cache_ttl(Result) of
        Ttl when is_integer(Ttl) ->
            Now = erlang:monotonic_time(millisecond),
            true = ets:insert(Tab, {{Method, Params}, Result, Now + Ttl}),
            trim_cache(Tab, Max, Now);
        _ ->
            ok
    end.

cache_ttl(#{<<"ttlMs">> := Ttl, <<"cacheScope">> := Scope})
  when is_integer(Ttl), Ttl > 0,
       (Scope =:= <<"public">> orelse Scope =:= <<"private">>) ->
    Ttl;
cache_ttl(_) ->
    false.

trim_cache(Tab, Max, Now) ->
    case ets:info(Tab, size) > Max of
        false -> ok;
        true ->
            _ = ets:select_delete(Tab, [{{'_', '_', '$1'},
                                         [{'=<', '$1', Now}], [true]}]),
            Size = ets:info(Tab, size),
            case Size > Max of
                false -> ok;
                true ->
                    ByExpiry = lists:keysort(3, ets:tab2list(Tab)),
                    Drop = lists:sublist(ByExpiry, Size - Max),
                    lists:foreach(fun({Key, _, _}) -> ets:delete(Tab, Key) end,
                                  Drop)
            end
    end.

cache_clear(#data{cache = undefined}) -> ok;
cache_clear(#data{cache = Tab}) -> true = ets:delete_all_objects(Tab), ok.

%% @private 某个方法的全部缓存页失效。
cache_invalidate_method(_Method, #data{cache = undefined}) ->
    ok;
cache_invalidate_method(Method, #data{cache = Tab}) ->
    _ = ets:select_delete(Tab, [{{{Method, '_'}, '_', '_'}, [], [true]}]),
    ok.

%% @private 生成请求 ID
make_request_id(#data{request_id = Id}) ->
    Id.

%% @private 处理收到的消息
handle_incoming_message(Message, Data) ->
    case beamai_mcp_jsonrpc:decode(Message) of
        {ok, Decoded} ->
            process_decoded_message(Decoded, Data);
        {error, _} ->
            %% 忽略无效消息
            erlang:send_after(?MCP_RECV_POLL_INTERVAL, self(), recv_loop),
            {keep_state, Data}
    end.

%% @private 处理解码后的消息
process_decoded_message(#{<<"id">> := Id} = Msg, Data)
  when is_map_key(<<"result">>, Msg); is_map_key(<<"error">>, Msg) ->
    %% 这是响应
    self() ! {response, Id, Msg},
    erlang:send_after(?MCP_RECV_POLL_INTERVAL, self(), recv_loop),
    {keep_state, Data};
process_decoded_message(#{<<"method">> := Method} = Msg, Data) ->
    %% 这是通知或请求
    handle_notification(Method, maps:get(<<"params">>, Msg, #{}), Data),
    erlang:send_after(?MCP_RECV_POLL_INTERVAL, self(), recv_loop),
    {keep_state, Data};
process_decoded_message(_, Data) ->
    erlang:send_after(?MCP_RECV_POLL_INTERVAL, self(), recv_loop),
    {keep_state, Data}.

%% @private 处理通知
handle_notification(?MCP_NOTIFY_TOOLS_CHANGED, _Params, Data) ->
    %% 列表变了：缓存的分页全部失效
    cache_invalidate_method(?MCP_METHOD_TOOLS_LIST, Data);
handle_notification(?MCP_NOTIFY_RESOURCES_CHANGED, _Params, Data) ->
    %% skill 文件也是资源：清单与目录跟着失效
    lists:foreach(fun(M) -> cache_invalidate_method(M, Data) end,
                  [?MCP_METHOD_RESOURCES_LIST,
                   ?MCP_METHOD_RESOURCES_TEMPLATES_LIST,
                   ?MCP_METHOD_SKILLS_LIST,
                   ?MCP_METHOD_SKILLS_GET,
                   ?MCP_METHOD_RESOURCES_DIRECTORY_READ]);
handle_notification(?MCP_NOTIFY_RESOURCES_UPDATED, #{<<"uri">> := Uri},
                    #data{cache = Tab}) when Tab =/= undefined ->
    %% 只移除该 URI 的 read 缓存
    ets:delete(Tab, {?MCP_METHOD_RESOURCES_READ, #{<<"uri">> => Uri}}),
    ok;
handle_notification(?MCP_NOTIFY_PROMPTS_CHANGED, _Params, Data) ->
    cache_invalidate_method(?MCP_METHOD_PROMPTS_LIST, Data);
handle_notification(_Method, _Params, _Data) ->
    ok.

%% @private 提取结果
extract_result(#{<<"result">> := Result}) ->
    {ok, Result};
extract_result(#{<<"error">> := Error}) ->
    {error, Error};
extract_result(_) ->
    {error, invalid_response}.

%%====================================================================
%% 内部函数 - Skills 扩展
%%====================================================================

%% 翻页上限：nextCursor 由对面给，server 有 bug 就是无限循环。撞上了记 warning。
-define(SKILLS_MAX_PAGES, 100).

%% @private 双方都声明了扩展才发 skills/*（不声明服务端会回 -32021）。
ensure_skills(Pid) ->
    case skills_extension(Pid) of
        {ok, Settings} ->
            case get_client_capabilities(Pid) of
                {ok, Caps} ->
                    Declared = case maps:get(<<"extensions">>, Caps, #{}) of
                        E when is_map(E) -> maps:is_key(?MCP_EXTENSION_SKILLS, E);
                        _ -> false
                    end,
                    case Declared of
                        true -> {ok, Settings};
                        false -> {error, {extension_not_declared, client,
                                          ?MCP_EXTENSION_SKILLS}}
                    end;
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

paginate(Pid, Method, Params, Key) ->
    paginate(Pid, Method, Params, Key, undefined, [], 0).

paginate(Pid, Method, Params, Key, Cursor, Acc, Page) ->
    PageParams = case Cursor of
        undefined -> Params;
        _ -> Params#{<<"cursor">> => Cursor}
    end,
    case request(Pid, Method, PageParams) of
        {ok, Result} ->
            Items = case maps:get(Key, Result, []) of
                L when is_list(L) -> L;
                _ -> []
            end,
            All = Acc ++ Items,
            case maps:get(<<"nextCursor">>, Result, undefined) of
                Next when is_binary(Next), Page + 1 < ?SKILLS_MAX_PAGES ->
                    paginate(Pid, Method, Params, Key, Next, All, Page + 1);
                Next when is_binary(Next) ->
                    logger:warning("MCP ~ts: more than ~p pages, stopped paging",
                                   [Method, ?SKILLS_MAX_PAGES]),
                    {ok, All};
                _ ->
                    {ok, All}
            end;
        {error, _} = Error ->
            Error
    end.

valid_listed_entry(Entry) ->
    case beamai_mcp_skills:validate_entry(Entry) of
        {ok, Valid} ->
            {true, Valid};
        {error, {skill_verification_failed, _, Detail}} ->
            logger:warning("MCP dropping malformed skill entry ~p: ~p",
                           [maps:get(uri, Detail, undefined), Detail]),
            false
    end.

%% @private 清单外的文件：先在本地拒掉，不为它发请求。
listed_file(Entry, Uri) ->
    case beamai_mcp_skills:is_dynamic(Entry) of
        true ->
            %% dynamic 不核对字节，只看是否在 skill 目录之内
            beamai_mcp_skills:verify_file(Entry, Uri, <<>>);
        false ->
            Listed = [R || #{<<"uri">> := U} = R <- maps:get(<<"resources">>, Entry, []),
                           U =:= Uri],
            case Listed of
                [] -> {error, {skill_verification_failed, unlisted_file, #{uri => Uri}}};
                _ -> ok
            end
    end.

fetch_skill_file(Pid, Entry, Uri) ->
    Reply = gen_statem:call(Pid, {request_uncached, ?MCP_METHOD_RESOURCES_READ,
                                  #{<<"uri">> => Uri}}, ?MCP_DEFAULT_TIMEOUT),
    case Reply of
        {ok, #{<<"contents">> := Contents}} when is_list(Contents) ->
            Content = case [C || #{<<"uri">> := U} = C <- Contents, U =:= Uri] of
                [Match | _] -> Match;
                [] when Contents =/= [] -> hd(Contents);
                [] -> #{<<"uri">> => Uri}
            end,
            case beamai_mcp_skills:content_bytes(Content) of
                {ok, Bytes} ->
                    case beamai_mcp_skills:verify_file(Entry, Uri, Bytes) of
                        ok -> {ok, skill_file_result(Uri, Bytes, Content)};
                        {error, _} = Error -> Error
                    end;
                {error, _} = Error ->
                    Error
            end;
        {ok, _Other} ->
            {error, {skill_verification_failed, no_content, #{uri => Uri}}};
        {error, _} = Error ->
            Error
    end.

skill_file_result(Uri, Bytes, Content) ->
    Base = #{uri => Uri, bytes => Bytes,
             mime_type => maps:get(<<"mimeType">>, Content, undefined)},
    case Content of
        #{<<"text">> := Text} when is_binary(Text) -> Base#{text => Text};
        _ -> Base
    end.

load_valid_skill(Pid, Entry, Opts) ->
    Uri = maps:get(<<"uri">>, Entry),
    Dynamic = beamai_mcp_skills:is_dynamic(Entry),
    AllowDynamic = maps:get(allow_dynamic, Opts, false) =:= true,
    if
        Dynamic andalso not AllowDynamic ->
            {error, {skill_verification_failed, dynamic_not_allowed, #{uri => Uri}}};
        true ->
            case beamai_mcp_skills:check_limits(Entry, Opts) of
                ok ->
                    case read_skill_file(Pid, Entry, Uri) of
                        {ok, #{bytes := Md}} ->
                            case beamai_mcp_skills:verify_frontmatter(Entry, Md, Opts) of
                                {ok, Fm} ->
                                    {ok, #{entry => Entry, uri => Uri,
                                           skill_md => Md, frontmatter => Fm}};
                                {error, _} = Error ->
                                    Error
                            end;
                        {error, _} = Error ->
                            Error
                    end;
                {error, _} = Error ->
                    Error
            end
    end.
