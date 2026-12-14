%%%-------------------------------------------------------------------
%%% @doc MCP 头文件
%%%
%%% 定义 MCP 协议相关的宏、记录和类型。
%%% @end
%%%-------------------------------------------------------------------

-ifndef(AGENT_MCP_HRL).
-define(AGENT_MCP_HRL, true).

%%====================================================================
%% 协议版本
%%====================================================================

-define(MCP_PROTOCOL_VERSION, <<"2025-11-25">>).
-define(MCP_SUPPORTED_VERSIONS, [<<"2025-11-25">>, <<"2025-03-26">>]).

%% Modern (2026-07-28) protocol constants.
-define(MCP_MODERN_PROTOCOL_VERSION, <<"2026-07-28">>).
-define(MCP_MODERN_SUPPORTED_VERSIONS, [?MCP_MODERN_PROTOCOL_VERSION]).
-define(MCP_META_PROTOCOL_VERSION,
        <<"io.modelcontextprotocol/protocolVersion">>).
-define(MCP_META_CLIENT_INFO,
        <<"io.modelcontextprotocol/clientInfo">>).
-define(MCP_META_CLIENT_CAPABILITIES,
        <<"io.modelcontextprotocol/clientCapabilities">>).
-define(MCP_META_LOG_LEVEL,
        <<"io.modelcontextprotocol/logLevel">>).
-define(MCP_META_SERVER_INFO,
        <<"io.modelcontextprotocol/serverInfo">>).

%% MCP logging levels (SEP-2577 request-scoped metadata).
-define(MCP_LOG_LEVELS, [<<"debug">>, <<"info">>, <<"notice">>,
                         <<"warning">>, <<"error">>, <<"critical">>,
                         <<"alert">>, <<"emergency">>]).

%% Modern subscriptions/listen Cowboy loop state. Kept here for adapter test
%% hooks and other Cowboy-compatible transports that preserve cleanup order.
%% legacy 的 GET 推送流复用同一个状态（registry 里按 legacy 登记）；
%% heartbeat_ms 是 SSE 注释心跳间隔（infinity = 不发）。
-record(modern_subscription_state, {
    registry :: pid(),
    subscription_id :: binary(),
    heartbeat_ms = infinity :: pos_integer() | infinity
}).

%%====================================================================
%% 方法名
%%====================================================================

%% 生命周期
-define(MCP_METHOD_INITIALIZE, <<"initialize">>).
-define(MCP_METHOD_PING, <<"ping">>).
-define(MCP_METHOD_SERVER_DISCOVER, <<"server/discover">>).
-define(MCP_METHOD_SUBSCRIPTIONS_LISTEN, <<"subscriptions/listen">>).

%% Official 2026 extensions implemented in this release.
-define(MCP_EXTENSION_TASKS, <<"io.modelcontextprotocol/tasks">>).
-define(MCP_EXTENSION_SKILLS, <<"io.modelcontextprotocol/skills">>).
-define(MCP_METHOD_TASKS_GET, <<"tasks/get">>).
-define(MCP_METHOD_TASKS_UPDATE, <<"tasks/update">>).
-define(MCP_METHOD_TASKS_CANCEL, <<"tasks/cancel">>).
-define(MCP_METHOD_SKILLS_LIST, <<"skills/list">>).
-define(MCP_METHOD_SKILLS_GET, <<"skills/get">>).
-define(MCP_METHOD_RESOURCES_DIRECTORY_READ, <<"resources/directory/read">>).

%% Completion（核心特性，能力位 completions）
-define(MCP_METHOD_COMPLETION_COMPLETE, <<"completion/complete">>).

%% MRTR inputRequests 里允许的三种客户端方法
-define(MCP_METHOD_ELICITATION_CREATE, <<"elicitation/create">>).
-define(MCP_METHOD_ROOTS_LIST, <<"roots/list">>).

%% W3C Trace Context（SEP-414）：客户端可放进请求 _meta 的三个标准键
-define(MCP_TRACE_META_KEYS, [<<"traceparent">>, <<"tracestate">>, <<"baggage">>]).

%% Tools
-define(MCP_METHOD_TOOLS_LIST, <<"tools/list">>).
-define(MCP_METHOD_TOOLS_CALL, <<"tools/call">>).

%% Resources
-define(MCP_METHOD_RESOURCES_LIST, <<"resources/list">>).
-define(MCP_METHOD_RESOURCES_READ, <<"resources/read">>).
-define(MCP_METHOD_RESOURCES_SUBSCRIBE, <<"resources/subscribe">>).
-define(MCP_METHOD_RESOURCES_UNSUBSCRIBE, <<"resources/unsubscribe">>).
-define(MCP_METHOD_RESOURCES_TEMPLATES_LIST, <<"resources/templates/list">>).

%% Prompts
-define(MCP_METHOD_PROMPTS_LIST, <<"prompts/list">>).
-define(MCP_METHOD_PROMPTS_GET, <<"prompts/get">>).

%% Logging
-define(MCP_METHOD_LOGGING_SET_LEVEL, <<"logging/setLevel">>).

%% Sampling (Client -> Server)
-define(MCP_METHOD_SAMPLING_CREATE_MESSAGE, <<"sampling/createMessage">>).

%%====================================================================
%% 通知
%%====================================================================

-define(MCP_NOTIFY_INITIALIZED, <<"notifications/initialized">>).
-define(MCP_NOTIFY_CANCELLED, <<"notifications/cancelled">>).
-define(MCP_NOTIFY_PROGRESS, <<"notifications/progress">>).
-define(MCP_NOTIFY_TOOLS_CHANGED, <<"notifications/tools/list_changed">>).
-define(MCP_NOTIFY_RESOURCES_CHANGED, <<"notifications/resources/list_changed">>).
-define(MCP_NOTIFY_RESOURCES_UPDATED, <<"notifications/resources/updated">>).
-define(MCP_NOTIFY_PROMPTS_CHANGED, <<"notifications/prompts/list_changed">>).
-define(MCP_NOTIFY_LOGGING_MESSAGE, <<"notifications/message">>).

%%====================================================================
%% 错误码
%%====================================================================

%% 标准 JSON-RPC 错误码
-define(MCP_ERROR_PARSE, -32700).
-define(MCP_ERROR_INVALID_REQUEST, -32600).
-define(MCP_ERROR_METHOD_NOT_FOUND, -32601).
-define(MCP_ERROR_INVALID_PARAMS, -32602).
-define(MCP_ERROR_INTERNAL, -32603).

%% MCP 特定错误码 (-32000 ~ -32099)
-define(MCP_ERROR_RESOURCE_NOT_FOUND, -32002).
-define(MCP_ERROR_TOOL_NOT_FOUND, -32003).
-define(MCP_ERROR_PROMPT_NOT_FOUND, -32004).

%% Modern reserved error codes (2026-07-28).
-define(MCP_ERROR_HEADER_MISMATCH, -32020).
-define(MCP_ERROR_MISSING_CLIENT_CAPABILITY, -32021).
-define(MCP_ERROR_UNSUPPORTED_PROTOCOL_VERSION, -32022).

%%====================================================================
%% 超时配置
%%====================================================================

-define(MCP_DEFAULT_TIMEOUT, 30000).
-define(MCP_INIT_TIMEOUT, 10000).
-define(MCP_TOOL_CALL_TIMEOUT, 60000).

%%====================================================================
%% 记录定义
%%====================================================================

%% Tool 定义
%% title / annotations / icons / meta 只用于显示（原样直通 wire，见
%% beamai_mcp_types:with_display/2）；meta 编码为 `_meta'。
-record(mcp_tool, {
    name :: binary(),
    description :: binary(),
    input_schema :: map(),
    output_schema = undefined :: map() | undefined,
    handler :: fun((map()) -> {ok, term()} | {error, term()}),
    title = undefined :: binary() | undefined,
    annotations = undefined :: map() | undefined,
    icons = undefined :: [map()] | undefined,
    meta = undefined :: map() | undefined
}).

%% Resource 定义
-record(mcp_resource, {
    uri :: binary(),
    name :: binary(),
    title = undefined :: binary() | undefined,
    description = undefined :: binary() | undefined,
    mime_type = undefined :: binary() | undefined,
    handler :: fun(() -> {ok, binary() | map()} | {error, term()}),
    annotations = undefined :: map() | undefined,
    icons = undefined :: [map()] | undefined,
    size = undefined :: non_neg_integer() | undefined,
    meta = undefined :: map() | undefined
}).

%% Resource Template 定义
-record(mcp_resource_template, {
    uri_template :: binary(),
    name :: binary(),
    title = undefined :: binary() | undefined,
    description = undefined :: binary() | undefined,
    mime_type = undefined :: binary() | undefined,
    annotations = undefined :: map() | undefined,
    icons = undefined :: [map()] | undefined,
    meta = undefined :: map() | undefined
}).

%% Prompt 参数定义（必须在 mcp_prompt 之前定义）
-record(mcp_prompt_arg, {
    name :: binary(),
    description = undefined :: binary() | undefined,
    required = false :: boolean()
}).

%% Prompt 定义
-record(mcp_prompt, {
    name :: binary(),
    title = undefined :: binary() | undefined,
    description = undefined :: binary() | undefined,
    arguments = [] :: [#mcp_prompt_arg{}],
    handler :: fun((map()) -> {ok, [map()]} | {error, term()}),
    icons = undefined :: [map()] | undefined,
    meta = undefined :: map() | undefined
}).

%% Task extension record (process-local durable by the configured backend).
-record(mcp_task, {
    id :: binary(),
    status :: binary(),
    poll_ms = 1000 :: pos_integer(),
    ttl_ms = 300000 :: pos_integer(),
    created_at :: integer(),
    updated_at :: integer(),
    result = undefined :: term()
}).

%% Skills 扩展（SEP-2640）目录里的一个 skill（由 beamai_mcp_skills 规范化）。
%%
%% 前五个字段是旧版（只发 SKILL.md）的形状，含义不变：uri = SKILL.md 的 URI，
%% path = SKILL.md 在磁盘上的路径（内存定义的 skill 为 undefined），
%% size / sha256 = SKILL.md 的字节数与裸 64 位 hex 摘要。
%% files 是 skill 的完整文件表（SKILL.md 排第一），每项
%% #{uri, rel, mime_type, text, digest, size, sha256, source}。
-record(mcp_skill, {
    name :: binary(),
    uri :: binary(),
    path :: binary() | undefined,
    size :: non_neg_integer(),
    sha256 :: binary(),
    root = <<>> :: binary(),
    skill_path = <<>> :: binary(),
    frontmatter = #{} :: map(),
    files = [] :: [map()],
    dynamic = false :: boolean(),
    meta = undefined :: map() | undefined
}).

%% 服务器能力
-record(mcp_server_capabilities, {
    tools = false :: boolean() | #{list_changed => boolean()},
    resources = false :: boolean() | #{subscribe => boolean(), list_changed => boolean()},
    prompts = false :: boolean() | #{list_changed => boolean()},
    logging = false :: boolean(),
    extensions = #{} :: #{binary() => map()},
    completions = false :: boolean() | map()
}).

%% 客户端能力
-record(mcp_client_capabilities, {
    roots = false :: boolean() | #{list_changed => boolean()},
    sampling = false :: boolean(),
    elicitation = false :: boolean(),
    extensions = #{} :: #{binary() => map()}
}).

%% 会话状态
-record(mcp_session, {
    id :: binary(),
    client_info :: map(),
    client_capabilities :: #mcp_client_capabilities{} | map(),
    protocol_version :: binary(),
    created_at :: integer(),
    last_active :: integer(),
    subscriptions = [] :: [binary()]  %% 订阅的资源 URI
}).

-endif.
