# Agent MCP

[English](README_EN.md) | 中文

Model Context Protocol（MCP）实现，支持 MCP 服务端与客户端。

## 特性

- MCP 协议完整实现（modern `2026-07-28` 缺省，legacy 可显式启用）
- 客户端：连接外部 MCP 服务器（stdio / HTTP / SSE 三种传输）
- 服务端：暴露工具、资源、资源模板、提示
- 资源订阅与通知（推送 hub：modern `subscriptions/listen`、legacy GET 推送流）
- 分页查询支持（tools / resources / prompts / skills）
- **Skills 扩展（SEP-2640）**：`skills/list`、`skills/get`、`resources/directory/read`，
  skill 文件进标准的 `resources/list` / `resources/read`；客户端侧核对 digest / size /
  frontmatter
- 客户端能力声明：`client_capabilities` / `extensions` / `trace_context`（W3C Trace Context）、
  `-32021` 能力闸、扩展方法、completion、elicitation / sampling / roots 构造器、显示字段
- 客户端响应缓存（按服务端的 `ttlMs` / `cacheScope`）、`Mcp-Param-*` 头镜像
- 服务端：工具错误钩子（`on_tool_error`）、`{call_tool_result, Map}` 直通、Origin 放行策略

## 模块概览

### 核心模块

- **beamai_mcp_types** - 类型定义与构造器（工具、资源、资源模板、提示、能力）
- **beamai_mcp_jsonrpc** - JSON-RPC 编解码
- **beamai_mcp_protocol** - 协议常量与版本
- **beamai_mcp_param_headers** - `Mcp-Param-*` 头镜像
- **beamai_mcp_request_state** - 请求级状态

### 客户端

- **beamai_mcp_client** - MCP 客户端（gen_statem）
- **beamai_mcp_client_sup** - 客户端监督者
- **beamai_mcp_client_registry** - 客户端注册表 + 服务器池（懒连接、不可达冷却）

### 服务器

- **beamai_mcp_server** - MCP 服务器（gen_server）
- **beamai_mcp_server_sup** - 服务器监督者
- **beamai_mcp_handler** - 请求处理器
- **beamai_mcp_cowboy_handler** - Cowboy 适配器（可选）
- **beamai_mcp_subscriptions** - 推送广播 hub
- **beamai_mcp_task_store** - 工具任务的存储
- **beamai_mcp_skills** - Skills 扩展的数据层（两侧共用）
- **beamai_mcp_frontmatter** - `SKILL.md` 的 YAML frontmatter 子集解析
- **beamai_mcp_session_registry** - 会话注册表
- **beamai_mcp_origin** - 浏览器 Origin 放行判定

### 传输层

- **beamai_mcp_transport** - 传输层行为（`create/1`、`connect/2`、`send/3`、`recv/3`、`close/2`）
- **beamai_mcp_transport_stdio** - stdio 传输
- **beamai_mcp_transport_http_gun** - HTTP 传输（Gun 后端，HTTP/2）
- **beamai_mcp_transport_sse_gun** - SSE 传输（Gun 后端）

### 适配器

- **beamai_mcp_adapter** - MCP 工具 ↔ beamai 工具转换

## API 文档

### beamai_mcp_client

```erlang
%% 启动 / 停止
beamai_mcp_client:start_link(Config) -> {ok, Pid} | {error, Reason}.
beamai_mcp_client:stop(Pid) -> ok.
beamai_mcp_client:await_connected(Pid) -> {ok, Info} | {error, Reason}.
beamai_mcp_client:await_connected(Pid, Timeout) -> {ok, Info} | {error, Reason}.

%% 握手与心跳
beamai_mcp_client:initialize(Pid) -> {ok, ServerInfo} | {error, Reason}.
beamai_mcp_client:ping(Pid) -> ok | {error, Reason}.

%% 工具操作
beamai_mcp_client:list_tools(Pid) -> {ok, Tools} | {error, Reason}.
beamai_mcp_client:list_tools(Pid, Options) -> {ok, Tools} | {error, Reason}.
beamai_mcp_client:call_tool(Pid, Name, Args) -> {ok, Result} | {error, Reason}.
beamai_mcp_client:call_tool(Pid, Name, Args, Options) -> {ok, Result} | {error, Reason}.

%% 资源操作
beamai_mcp_client:list_resources(Pid) -> {ok, Resources} | {error, Reason}.
beamai_mcp_client:list_resources(Pid, Options) -> {ok, Resources} | {error, Reason}.
beamai_mcp_client:read_resource(Pid, Uri) -> {ok, Contents} | {error, Reason}.
beamai_mcp_client:read_resource(Pid, Uri, Options) -> {ok, Contents} | {error, Reason}.
beamai_mcp_client:subscribe_resource(Pid, Uri) -> ok | {error, Reason}.
beamai_mcp_client:unsubscribe_resource(Pid, Uri) -> ok | {error, Reason}.

%% 提示操作
beamai_mcp_client:list_prompts(Pid) -> {ok, Prompts} | {error, Reason}.
beamai_mcp_client:list_prompts(Pid, Options) -> {ok, Prompts} | {error, Reason}.
beamai_mcp_client:get_prompt(Pid, Name, Args) -> {ok, Prompt} | {error, Reason}.
beamai_mcp_client:get_prompt(Pid, Name, Args, Options) -> {ok, Prompt} | {error, Reason}.

%% Skills 扩展（SEP-2640）
beamai_mcp_client:skills_extension(Pid) -> {ok, Ext} | {error, Reason}.
beamai_mcp_client:list_skills(Pid) -> {ok, Skills} | {error, Reason}.
beamai_mcp_client:get_skill(Pid, Uri) -> {ok, Skill} | {error, Reason}.
beamai_mcp_client:read_skill_file(Pid, Uri, Options) -> {ok, Content} | {error, Reason}.
beamai_mcp_client:load_skill(Pid, Uri) -> {ok, Skill} | {error, Reason}.
beamai_mcp_client:load_skill(Pid, Uri, Options) -> {ok, Skill} | {error, Reason}.
beamai_mcp_client:read_resource_directory(Pid, Uri) -> {ok, Entries} | {error, Reason}.
beamai_mcp_client:get_client_capabilities(Pid) -> {ok, Capabilities} | {error, Reason}.

%% 扩展方法
beamai_mcp_client:request(Pid, Method, Params) -> {ok, Result} | {error, Reason}.
beamai_mcp_client:request(Pid, Method, Params, Options) -> {ok, Result} | {error, Reason}.

%% 状态查询
beamai_mcp_client:get_state(Pid) -> {ok, State}.
beamai_mcp_client:get_capabilities(Pid) -> {ok, Capabilities} | {error, Reason}.
```

### beamai_mcp_server

```erlang
%% 启动 / 停止
beamai_mcp_server:start_link(Config) -> {ok, Pid} | {error, Reason}.
beamai_mcp_server:stop(Pid) -> ok.

%% 处理请求
beamai_mcp_server:handle_request(Pid, Request) -> Response.
beamai_mcp_server:handle_notification(Pid, Notification) -> ok.

%% 注册 / 注销原语
beamai_mcp_server:register_tool(Pid, Tool) -> ok | {error, Reason}.
beamai_mcp_server:register_resource(Pid, Resource) -> ok | {error, Reason}.
beamai_mcp_server:register_prompt(Pid, Prompt) -> ok | {error, Reason}.
beamai_mcp_server:unregister_tool(Pid, Name) -> ok.
beamai_mcp_server:unregister_resource(Pid, Uri) -> ok.
beamai_mcp_server:unregister_prompt(Pid, Name) -> ok.
```

### beamai_mcp_types

```erlang
%% 创建工具（4 元：名 / 描述 / inputSchema / handler；5 元多一个 options）
beamai_mcp_types:make_tool(Name, Description, InputSchema, Handler) -> #mcp_tool{}.
beamai_mcp_types:make_tool(Name, Description, InputSchema, Handler, Options) -> #mcp_tool{}.

%% 创建资源 / 资源模板 / 提示
beamai_mcp_types:make_resource(Uri, Name, Description, MimeType) -> #mcp_resource{}.
beamai_mcp_types:make_resource_template(UriTemplate, Name, MimeType) -> #mcp_resource_template{}.
beamai_mcp_types:make_prompt(Name, Description, Arguments) -> #mcp_prompt{}.

%% 记录转 Map
beamai_mcp_types:tool_to_map(Tool) -> Map.
beamai_mcp_types:resource_to_map(Resource) -> Map.
beamai_mcp_types:resource_template_to_map(ResourceTemplate) -> Map.
beamai_mcp_types:prompt_to_map(Prompt) -> Map.
beamai_mcp_types:server_capabilities_to_map(Capabilities) -> Map.
beamai_mcp_types:client_capabilities_to_map(Capabilities) -> Map.

%% 显示字段（tool 的显示元数据）
beamai_mcp_types:with_display(Tool, Display) -> Tool.
```

### beamai_mcp_adapter

```erlang
%% MCP 工具 → beamai 工具（input_schema 原样透传；名字按 provider 规则清洗）
beamai_mcp_adapter:mcp_tool_to_beamai_tool(Tool) -> beamai_tool().
beamai_mcp_adapter:mcp_tools_to_beamai_tools(Tools) -> [beamai_tool()].
```

工具名会被清洗成 provider 认的名字（`^[a-zA-Z0-9_-]{1,64}$`，OpenAI 与 Anthropic 的交集）：
MCP server 的工具名常带 `.` `/` 等字符，原样发给模型会被 provider 400。清洗规则用
`beamai_tool:sanitize_name/1`（非法字符 → `_`，超 64 截断并补 6 位哈希），
同一批里清洗后撞名的再加哈希后缀。**原名保留在 `metadata => #{mcp_name => 原名}`**，
调 MCP server 时用的仍是原名。

⚠️ **Schema 转换风险**：`input_schema` 原样透传，同时 JSON Schema 会被近似转换成
`parameters` 参数 DSL。DSL 使用固定 atom 键（`type` / `required` / `description` /
`items` / `properties`）和有限的类型 atom；远端属性名、枚举值保持 binary，不会从外部输入
新建 atom。但这是近似投影，`oneOf` / `allOf` / `$ref` / `patternProperties` / 数值边界等
未支持关键字会被省略；上游执行路径优先生效的是原始 `input_schema`（lenient 校验）。
不要把该投影当作完整 schema 或安全边界；对高风险 MCP server，应先审查其 schema。

## 使用示例

### 使用 MCP 客户端（stdio 传输）

```erlang
%% 连接文件系统 MCP 服务器
{ok, Client} = beamai_mcp_client:start_link(#{
    transport => stdio,
    command => "npx",
    args => ["-y", "@modelcontextprotocol/server-filesystem", "/tmp"],
    client_info => #{name => <<"my-app">>, version => <<"1.0">>}
}),

%% 初始化连接
{ok, ServerInfo} = beamai_mcp_client:initialize(Client),

%% 列出可用工具
{ok, Tools} = beamai_mcp_client:list_tools(Client),
lists:foreach(fun(Tool) ->
    io:format("工具: ~s - ~s~n", [
        maps:get(name, Tool),
        maps:get(description, Tool)
    ])
end, Tools),

%% 调用工具
{ok, Result} = beamai_mcp_client:call_tool(Client,
    <<"read_file">>,
    #{<<"path">> => <<"/tmp/test.txt">>}
),

%% 关闭客户端
beamai_mcp_client:stop(Client).
```

### 创建 MCP 服务器

```erlang
%% 定义工具
EchoTool = beamai_mcp_types:make_tool(
    <<"echo">>,
    <<"Echo the input text">>,
    #{
        type => object,
        properties => #{
            text => #{type => string, description => <<"Text to echo">>}
        },
        required => [<<"text">>]
    },
    fun(#{<<"text">> := Text}) ->
        {ok, [#{type => text, text => <<"Echo: ", Text/binary>>}]}
    end
),

%% 启动服务器
{ok, Server} = beamai_mcp_server:start_link(#{
    tools => [EchoTool],
    resources => [],
    prompts => [],
    server_info => #{
        name => <<"my-mcp-server">>,
        version => <<"1.0.0">>
    }
}),

%% 处理请求
Response = beamai_mcp_server:handle_request(Server, #{
    <<"jsonrpc">> => <<"2.0">>, <<"id">> => 1, <<"method">> => <<"tools/list">>
}).
```

### 与 Cowboy 集成

```erlang
%% 路由配置（mode => sse_init / sse_message 开 SSE 端点）
Routes = [
    {"/mcp", beamai_mcp_cowboy_handler, McpConfig},
    {"/mcp/sse", beamai_mcp_cowboy_handler, McpConfig#{mode => sse_init}},
    {"/mcp/sse/message", beamai_mcp_cowboy_handler, McpConfig#{mode => sse_message}}
],

%% 启动 HTTP 服务器
{ok, _} = cowboy:start_clear(mcp_http,
    [{port, 8080}],
    #{env => #{dispatch => cowboy_router:compile([{'_', Routes}])}}
).
```

### 使用 HTTP 传输连接

```erlang
%% 连接 HTTP MCP 服务器
{ok, Client} = beamai_mcp_client:start_link(#{
    transport => http,
    url => <<"https://example.com/mcp">>,
    timeout => 30000,
    tls_opts => [{verify, verify_peer}, {cacerts, public_key:cacerts_get()}],
    client_info => #{<<"name">> => <<"http-client">>, <<"version">> => <<"1.0">>}
}),

{ok, Tools} = beamai_mcp_client:list_tools(Client).
```

### 分页查询

```erlang
%% 列出工具（分页）
{ok, Result1} = beamai_mcp_client:list_tools(Client, #{cursor => undefined}),
#{tools := Tools1, next_cursor := NextCursor} = Result1,

%% 获取下一页
case NextCursor of
    undefined ->
        ok;
    Cursor ->
        {ok, Result2} = beamai_mcp_client:list_tools(Client, #{cursor => Cursor}),
        #{tools := Tools2} = Result2
end.
```

### 资源订阅

```erlang
%% 订阅资源变更
ok = beamai_mcp_client:subscribe_resource(Client, <<"file:///tmp/config.json">>),

%% 处理通知（在客户端进程中）
handle_info({mcp_notification, <<"notifications/resources/updated">>, Params}, State) ->
    Uri = maps:get(uri, Params),
    io:format("资源已更新: ~s~n", [Uri]),
    {noreply, State};

%% 取消订阅
ok = beamai_mcp_client:unsubscribe_resource(Client, <<"file:///tmp/config.json">>).
```

### Skills 扩展（SEP-2640）

```erlang
%% 服务端：声明 skills（内存定义或磁盘目录），自动声明扩展与 resources 能力
{ok, Server} = beamai_mcp_server:start_link(#{
    tools => [EchoTool],
    skills_dir => "/srv/skills",              %% 或 skills => [beamai_mcp_skills:skill(...)]
    skills_options => #{parse_yaml => fun beamai_mcp_frontmatter:parse/1},
    server_info => #{name => <<"my-mcp-server">>, version => <<"1.0.0">>}
}),

%% 客户端：先声明扩展，再取清单
{ok, Client} = beamai_mcp_client:start_link(#{
    transport => http, url => <<"http://localhost:8080/mcp">>,
    client_capabilities => #{extensions => #{<<"io.modelcontextprotocol/skills">> => #{}}}
}),

{ok, Skills} = beamai_mcp_client:list_skills(Client),
{ok, Skill} = beamai_mcp_client:get_skill(Client, <<"skill://my-skill/SKILL.md">>),
{ok, Loaded} = beamai_mcp_client:load_skill(Client, <<"skill://my-skill/SKILL.md">>).
```

客户端侧会核对每个取回文件的 `digest` / `size`、`SKILL.md` frontmatter 与清单项逐字段相等、
拒绝清单外的文件；上限 512 文件 / 16 MiB；`"dynamic"` 的 skill 需要 `allow_dynamic => true` 才加载。
核对不过返回 `{error, {skill_verification_failed, Reason, Detail}}`。

### 客户端能力声明与扩展方法

```erlang
{ok, Client} = beamai_mcp_client:start_link(#{
    transport => http,
    url => <<"https://example.com/mcp">>,
    client_capabilities => #{roots => #{listChanged => true}, sampling => #{}},
    extensions => #{<<"io.modelcontextprotocol/skills">> => #{}},
    trace_context => fun() -> #{traceparent => <<"00-...">>} end,
    response_cache => true,
    cache_max_entries => 512
}),

%% 扩展方法（服务端用 methods 选项声明）
{ok, Result} = beamai_mcp_client:request(Client, <<"my/method">>, #{}).
```

## 配置选项

### 客户端配置

```erlang
Config = #{
    %% 传输层配置
    transport => stdio | http | sse,

    %% stdio 传输选项
    command => "npx",
    args => ["-y", "@modelcontextprotocol/server-xxx"],
    env => #{<<"KEY">> => <<"value">>},

    %% HTTP / SSE 传输选项
    url => <<"http://localhost:8080/mcp">>,
    headers => [{<<"Authorization">>, <<"Bearer xxx">>}],
    timeout => 30000,

    %% 客户端信息
    client_info => #{name => <<"client-name">>, version => <<"1.0.0">>},

    %% 能力声明（wire 形状的 map）
    client_capabilities => #{
        roots => #{listChanged => true},
        sampling => #{},
        elicitation => #{form => #{}, url => #{}}
    },
    extensions => #{<<"io.modelcontextprotocol/skills">> => #{}},
    trace_context => fun() -> #{traceparent => <<"...">>} end,

    %% 响应缓存
    response_cache => true,
    cache_max_entries => 512
}.
```

### 服务端配置

```erlang
Config = #{
    %% 原语列表
    tools => [Tool1, Tool2],
    resources => [Resource1, Resource2],
    prompts => [Prompt1, Prompt2],

    %% 服务器信息
    server_info => #{name => <<"server-name">>, version => <<"1.0.0">>},

    %% 能力声明
    capabilities => #{
        tools => #{listChanged => true},
        resources => #{subscribe => true, listChanged => true},
        prompts => #{listChanged => true}
    },

    %% 推送 hub（广播；不配就没有 listChanged 与推送流）
    subscription_registry => Pid,
    push => true,               %% 或 false 强制不报 listChanged
    heartbeat_ms => 15000,      %% 推送流心跳；infinity 关闭

    %% 工具错误钩子：fun(Info) -> binary() | map() | default
    on_tool_error => fun(Info) -> default end,

    %% 扩展方法与 completion
    methods => #{<<"my/method">> => fun(Params) -> {ok, #{}} end},
    complete => fun(#{ref, argument, context}) -> {ok, #{}} end,

    %% Skills 扩展（SEP-2640）
    skills => [SkillDef],
    skills_dir => "/srv/skills",
    skills_options => #{},
    skills_page_size => 100,

    %% 浏览器 Origin 放行（缺省不检查）
    origin_allowed => loopback
}.
```

## 依赖

- beamai_core
- gun（HTTP / SSE 传输的后端；仅用 stdio 传输时可不启动）
- cowboy（可选，仅 server 端 beamai_mcp_cowboy_handler 需要）

## 许可证

Apache-2.0
