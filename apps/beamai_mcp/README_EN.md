# Agent MCP

English | [中文](README.md)

Model Context Protocol (MCP) implementation — server and client.

## Features

- Full MCP implementation (modern `2026-07-28` by default, legacy can be enabled explicitly)
- Client: connect to external MCP servers (stdio / HTTP / SSE transports)
- Server: expose tools, resources, resource templates and prompts
- Resource subscriptions and notifications (push hub: modern `subscriptions/listen`, legacy GET push stream)
- Pagination for tools / resources / prompts / skills
- **Skills extension (SEP-2640)**: `skills/list`, `skills/get`, `resources/directory/read`;
  skill files also appear in the standard `resources/list` / `resources/read`. The client side
  verifies digest / size / frontmatter
- Client capabilities: `client_capabilities` / `extensions` / `trace_context` (W3C Trace Context),
  the `-32021` capability gate, extension methods, completion, elicitation / sampling / roots
  constructors, display fields
- Client response cache (honouring the server's `ttlMs` / `cacheScope`), `Mcp-Param-*` header mirroring
- Server: tool-error hook (`on_tool_error`), pass-through `{call_tool_result, Map}`, Origin policy

## Modules

### Core

- **beamai_mcp_types** - types and constructors (tools, resources, resource templates, prompts, capabilities)
- **beamai_mcp_jsonrpc** - JSON-RPC codec
- **beamai_mcp_protocol** - protocol constants and versions
- **beamai_mcp_param_headers** - `Mcp-Param-*` header mirroring
- **beamai_mcp_request_state** - per-request state

### Client

- **beamai_mcp_client** - MCP client (gen_statem)
- **beamai_mcp_client_sup** - client supervisor
- **beamai_mcp_client_registry** - client registry + server pool (lazy connect, unreachable cooldown)

### Server

- **beamai_mcp_server** - MCP server (gen_server)
- **beamai_mcp_server_sup** - server supervisor
- **beamai_mcp_handler** - request handler
- **beamai_mcp_cowboy_handler** - Cowboy adapter (optional)
- **beamai_mcp_subscriptions** - push broadcast hub
- **beamai_mcp_task_store** - storage for tool tasks
- **beamai_mcp_skills** - Skills extension data layer (shared by both sides)
- **beamai_mcp_frontmatter** - YAML-subset frontmatter parser for `SKILL.md`
- **beamai_mcp_session_registry** - session registry
- **beamai_mcp_origin** - browser Origin policy

### Transports

- **beamai_mcp_transport** - transport behaviour (`create/1`, `connect/2`, `send/3`, `recv/3`, `close/2`)
- **beamai_mcp_transport_stdio** - stdio transport
- **beamai_mcp_transport_http_gun** - HTTP transport (Gun backend, HTTP/2)
- **beamai_mcp_transport_sse_gun** - SSE transport (Gun backend)

### Adapter

- **beamai_mcp_adapter** - MCP tool ↔ beamai tool conversion

## API

### beamai_mcp_client

```erlang
%% Lifecycle
beamai_mcp_client:start_link(Config) -> {ok, Pid} | {error, Reason}.
beamai_mcp_client:stop(Pid) -> ok.
beamai_mcp_client:await_connected(Pid) -> {ok, Info} | {error, Reason}.
beamai_mcp_client:await_connected(Pid, Timeout) -> {ok, Info} | {error, Reason}.

%% Handshake and heartbeat
beamai_mcp_client:initialize(Pid) -> {ok, ServerInfo} | {error, Reason}.
beamai_mcp_client:ping(Pid) -> ok | {error, Reason}.

%% Tools
beamai_mcp_client:list_tools(Pid) -> {ok, Tools} | {error, Reason}.
beamai_mcp_client:list_tools(Pid, Options) -> {ok, Tools} | {error, Reason}.
beamai_mcp_client:call_tool(Pid, Name, Args) -> {ok, Result} | {error, Reason}.
beamai_mcp_client:call_tool(Pid, Name, Args, Options) -> {ok, Result} | {error, Reason}.

%% Resources
beamai_mcp_client:list_resources(Pid) -> {ok, Resources} | {error, Reason}.
beamai_mcp_client:list_resources(Pid, Options) -> {ok, Resources} | {error, Reason}.
beamai_mcp_client:read_resource(Pid, Uri) -> {ok, Contents} | {error, Reason}.
beamai_mcp_client:read_resource(Pid, Uri, Options) -> {ok, Contents} | {error, Reason}.
beamai_mcp_client:subscribe_resource(Pid, Uri) -> ok | {error, Reason}.
beamai_mcp_client:unsubscribe_resource(Pid, Uri) -> ok | {error, Reason}.

%% Prompts
beamai_mcp_client:list_prompts(Pid) -> {ok, Prompts} | {error, Reason}.
beamai_mcp_client:list_prompts(Pid, Options) -> {ok, Prompts} | {error, Reason}.
beamai_mcp_client:get_prompt(Pid, Name, Args) -> {ok, Prompt} | {error, Reason}.
beamai_mcp_client:get_prompt(Pid, Name, Args, Options) -> {ok, Prompt} | {error, Reason}.

%% Skills extension (SEP-2640)
beamai_mcp_client:skills_extension(Pid) -> {ok, Ext} | {error, Reason}.
beamai_mcp_client:list_skills(Pid) -> {ok, Skills} | {error, Reason}.
beamai_mcp_client:get_skill(Pid, Uri) -> {ok, Skill} | {error, Reason}.
beamai_mcp_client:read_skill_file(Pid, Uri, Options) -> {ok, Content} | {error, Reason}.
beamai_mcp_client:load_skill(Pid, Uri) -> {ok, Skill} | {error, Reason}.
beamai_mcp_client:load_skill(Pid, Uri, Options) -> {ok, Skill} | {error, Reason}.
beamai_mcp_client:read_resource_directory(Pid, Uri) -> {ok, Entries} | {error, Reason}.
beamai_mcp_client:get_client_capabilities(Pid) -> {ok, Capabilities} | {error, Reason}.

%% Extension methods
beamai_mcp_client:request(Pid, Method, Params) -> {ok, Result} | {error, Reason}.
beamai_mcp_client:request(Pid, Method, Params, Options) -> {ok, Result} | {error, Reason}.

%% State
beamai_mcp_client:get_state(Pid) -> {ok, State}.
beamai_mcp_client:get_capabilities(Pid) -> {ok, Capabilities} | {error, Reason}.
```

### beamai_mcp_server

```erlang
%% Lifecycle
beamai_mcp_server:start_link(Config) -> {ok, Pid} | {error, Reason}.
beamai_mcp_server:stop(Pid) -> ok.

%% Requests
beamai_mcp_server:handle_request(Pid, Request) -> Response.
beamai_mcp_server:handle_notification(Pid, Notification) -> ok.

%% Primitives
beamai_mcp_server:register_tool(Pid, Tool) -> ok | {error, Reason}.
beamai_mcp_server:register_resource(Pid, Resource) -> ok | {error, Reason}.
beamai_mcp_server:register_prompt(Pid, Prompt) -> ok | {error, Reason}.
beamai_mcp_server:unregister_tool(Pid, Name) -> ok.
beamai_mcp_server:unregister_resource(Pid, Uri) -> ok.
beamai_mcp_server:unregister_prompt(Pid, Name) -> ok.
```

### beamai_mcp_types

```erlang
beamai_mcp_types:make_tool(Name, Description, InputSchema, Handler) -> #mcp_tool{}.
beamai_mcp_types:make_tool(Name, Description, InputSchema, Handler, Options) -> #mcp_tool{}.
beamai_mcp_types:make_resource(Uri, Name, Description, MimeType) -> #mcp_resource{}.
beamai_mcp_types:make_resource_template(UriTemplate, Name, MimeType) -> #mcp_resource_template{}.
beamai_mcp_types:make_prompt(Name, Description, Arguments) -> #mcp_prompt{}.

beamai_mcp_types:tool_to_map(Tool) -> Map.
beamai_mcp_types:resource_to_map(Resource) -> Map.
beamai_mcp_types:resource_template_to_map(ResourceTemplate) -> Map.
beamai_mcp_types:prompt_to_map(Prompt) -> Map.
beamai_mcp_types:server_capabilities_to_map(Capabilities) -> Map.
beamai_mcp_types:client_capabilities_to_map(Capabilities) -> Map.
beamai_mcp_types:with_display(Tool, Display) -> Tool.
```

### beamai_mcp_adapter

```erlang
%% MCP tool -> beamai tool (input_schema is passed through verbatim; the name
%% is sanitized to a provider-legal name)
beamai_mcp_adapter:mcp_tool_to_beamai_tool(Tool) -> beamai_tool().
beamai_mcp_adapter:mcp_tools_to_beamai_tools(Tools) -> [beamai_tool()].
```

Tool names are sanitized to a provider-legal name (`^[a-zA-Z0-9_-]{1,64}$`, the
intersection of the OpenAI and Anthropic rules): MCP server tool names often
contain `.` or `/`, and sending them verbatim gets a 400 from the provider. The
cleanup uses `beamai_tool:sanitize_name/1` (illegal characters become `_`,
names longer than 64 are truncated and get a 6-character hash suffix); names
that still collide within one batch get an extra hash suffix. **The original
name is kept in `metadata => #{mcp_name => OriginalName}`**, and calls to the
MCP server still use the original name.

⚠️ **Schema conversion risk**: `input_schema` is passed through verbatim, while
JSON Schema is also approximated as the `parameters` DSL. That DSL uses fixed
atom keys (`type`, `required`, `description`, `items`, `properties`) and a small
set of type atoms; remote property names and enum values stay binaries and no
atoms are created from external input. However, this is an approximation:
unsupported keywords such as `oneOf`, `allOf`, `$ref`, `patternProperties`, and
numeric bounds are omitted. The original `input_schema` takes precedence in the
upstream execution path (lenient validation). Do not treat the projection as a
complete schema or security boundary; review the schema for high-risk MCP
servers.

## Examples

### Client over stdio

```erlang
{ok, Client} = beamai_mcp_client:start_link(#{
    transport => stdio,
    command => "npx",
    args => ["-y", "@modelcontextprotocol/server-filesystem", "/tmp"],
    client_info => #{name => <<"my-app">>, version => <<"1.0">>}
}),

{ok, ServerInfo} = beamai_mcp_client:initialize(Client),
{ok, Tools} = beamai_mcp_client:list_tools(Client),

{ok, Result} = beamai_mcp_client:call_tool(Client,
    <<"read_file">>,
    #{<<"path">> => <<"/tmp/test.txt">>}
),

beamai_mcp_client:stop(Client).
```

### Server

```erlang
EchoTool = beamai_mcp_types:make_tool(
    <<"echo">>,
    <<"Echo the input text">>,
    #{
        type => object,
        properties => #{text => #{type => string, description => <<"Text to echo">>}},
        required => [<<"text">>]
    },
    fun(#{<<"text">> := Text}) ->
        {ok, [#{type => text, text => <<"Echo: ", Text/binary>>}]}
    end
),

{ok, Server} = beamai_mcp_server:start_link(#{
    tools => [EchoTool],
    resources => [],
    prompts => [],
    server_info => #{name => <<"my-mcp-server">>, version => <<"1.0.0">>}
}),

Response = beamai_mcp_server:handle_request(Server, #{
    <<"jsonrpc">> => <<"2.0">>, <<"id">> => 1, <<"method">> => <<"tools/list">>
}).
```

### Cowboy

```erlang
Routes = [
    {"/mcp", beamai_mcp_cowboy_handler, McpConfig},
    {"/mcp/sse", beamai_mcp_cowboy_handler, McpConfig#{mode => sse_init}},
    {"/mcp/sse/message", beamai_mcp_cowboy_handler, McpConfig#{mode => sse_message}}
],

{ok, _} = cowboy:start_clear(mcp_http, [{port, 8080}],
    #{env => #{dispatch => cowboy_router:compile([{'_', Routes}])}}).
```

### Skills extension (SEP-2640)

```erlang
%% Server side: declare skills (in-memory definitions or a directory on disk)
{ok, Server} = beamai_mcp_server:start_link(#{
    tools => [EchoTool],
    skills_dir => "/srv/skills",      %% or skills => [beamai_mcp_skills:skill(...)]
    skills_options => #{parse_yaml => fun beamai_mcp_frontmatter:parse/1},
    server_info => #{name => <<"my-mcp-server">>, version => <<"1.0.0">>}
}),

%% Client side: declare the extension first, then read the catalog
{ok, Client} = beamai_mcp_client:start_link(#{
    transport => http, url => <<"http://localhost:8080/mcp">>,
    client_capabilities => #{extensions => #{<<"io.modelcontextprotocol/skills">> => #{}}}
}),

{ok, Skills} = beamai_mcp_client:list_skills(Client),
{ok, Skill} = beamai_mcp_client:get_skill(Client, <<"skill://my-skill/SKILL.md">>),
{ok, Loaded} = beamai_mcp_client:load_skill(Client, <<"skill://my-skill/SKILL.md">>).
```

The client verifies the `digest` / `size` of every fetched file, compares the `SKILL.md`
frontmatter field by field with the catalog entry, and refuses files outside the catalog. Limits are
512 files / 16 MiB; a `"dynamic"` skill only loads with `allow_dynamic => true`. A failed check
returns `{error, {skill_verification_failed, Reason, Detail}}`.

## Configuration

### Client

```erlang
Config = #{
    transport => stdio | http | sse,

    %% stdio
    command => "npx",
    args => ["-y", "@modelcontextprotocol/server-xxx"],
    env => #{<<"KEY">> => <<"value">>},

    %% http / sse
    url => <<"http://localhost:8080/mcp">>,
    headers => [{<<"Authorization">>, <<"Bearer xxx">>}],
    timeout => 30000,

    client_info => #{name => <<"client-name">>, version => <<"1.0.0">>},

    %% Capability declaration (wire shape)
    client_capabilities => #{
        roots => #{listChanged => true},
        sampling => #{},
        elicitation => #{form => #{}, url => #{}}
    },
    extensions => #{<<"io.modelcontextprotocol/skills">> => #{}},
    trace_context => fun() -> #{traceparent => <<"...">>} end,

    %% Response cache
    response_cache => true,
    cache_max_entries => 512
}.
```

### Server

```erlang
Config = #{
    tools => [Tool1, Tool2],
    resources => [Resource1, Resource2],
    prompts => [Prompt1, Prompt2],

    server_info => #{name => <<"server-name">>, version => <<"1.0.0">>},

    capabilities => #{
        tools => #{listChanged => true},
        resources => #{subscribe => true, listChanged => true},
        prompts => #{listChanged => true}
    },

    %% Push hub (broadcast; without it there is no listChanged and no push stream)
    subscription_registry => Pid,
    push => true,               %% or false to force listChanged off
    heartbeat_ms => 15000,      %% push-stream heartbeat; infinity disables it

    %% Tool error hook: fun(Info) -> binary() | map() | default
    on_tool_error => fun(Info) -> default end,

    %% Extension methods and completion
    methods => #{<<"my/method">> => fun(Params) -> {ok, #{}} end},
    complete => fun(#{ref, argument, context}) -> {ok, #{}} end,

    %% Skills extension (SEP-2640)
    skills => [SkillDef],
    skills_dir => "/srv/skills",
    skills_options => #{},
    skills_page_size => 100,

    %% Browser Origin policy (unchecked by default)
    origin_allowed => loopback
}.
```

## Dependencies

- beamai_core
- gun (backend for the HTTP / SSE transports; not needed for stdio only)
- cowboy (optional, only for the server-side `beamai_mcp_cowboy_handler`)

## License

Apache-2.0
