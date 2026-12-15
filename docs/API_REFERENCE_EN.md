# API Reference

English | [中文](API_REFERENCE.md)

This document provides the main API reference for each module of the BeamAI Framework.

## Table of Contents

- [beamai_agent - Simple Agent](#beamai_agent---simple-agent)
- [beamai_coordinator - Multi-Agent Coordinator](#beamai_coordinator---multi-agent-coordinator)
- [Middleware System](#middleware-system)
- [beamai_deepagent - Deep Agent](#beamai_deepagent---deep-agent)
- [beamai_llm - LLM Client](#beamai_llm---llm-client)
- [beamai_memory - Memory Management](#beamai_memory---memory-management)
- [beamai_tools - Tool Library](#beamai_tools---tool-library)
- [beamai_core - Core Module](#beamai_core---core-module)
  - [HTTP Client](#http-client)
  - [HTTP Backend Configuration](#http-backend-configuration)
- [beamai_a2a - A2A Protocol](#beamai_a2a---a2a-protocol)
- [beamai_mcp - MCP Protocol](#beamai_mcp---mcp-protocol)
- [beamai_rag - RAG Functionality](#beamai_rag---rag-functionality)
- [beamai_policy - Upper-layer Runtime Policies](#beamai_policy---upper-layer-runtime-policies)

---

## beamai_agent - Simple Agent

Pure functional ReAct Agent implementation using immutable state passing for multi-turn conversations.

### Creating Agent

```erlang
%% Create Agent (returns immutable state)
-spec new(map()) -> {ok, agent_state()} | {error, term()}.
beamai_agent:new(Config).
```

### Execution API

```erlang
%% Run one conversation turn (returns result and new state)
-spec run(agent_state(), binary()) ->
    {ok, run_result(), agent_state()} | {error, term()}.
beamai_agent:run(Agent, UserMessage).

%% Run with options
-spec run(agent_state(), binary(), map()) ->
    {ok, run_result(), agent_state()} | {error, term()}.
beamai_agent:run(Agent, UserMessage, Opts).

%% Streaming output
-spec stream(agent_state(), binary()) ->
    {ok, run_result(), agent_state()} | {error, term()}.
beamai_agent:stream(Agent, UserMessage).

-spec stream(agent_state(), binary(), map()) ->
    {ok, run_result(), agent_state()} | {error, term()}.
beamai_agent:stream(Agent, UserMessage, Opts).
```

### Interrupt and Resume (Human-in-the-Loop)

```erlang
%% Resume interrupted Agent
-spec resume(agent_state(), term()) ->
    {ok, run_result(), agent_state()} |
    {interrupt, interrupt_info(), agent_state()} |
    {error, term()}.
beamai_agent:resume(Agent, HumanInput).

%% Load from Memory and resume
-spec resume_from_memory(map(), term(), term()) ->
    {ok, run_result(), agent_state()} |
    {interrupt, interrupt_info(), agent_state()} |
    {error, term()}.
beamai_agent:resume_from_memory(Config, Memory, HumanInput).

%% Check interrupt status
-spec is_interrupted(agent_state()) -> boolean().
beamai_agent:is_interrupted(Agent).

-spec get_interrupt_info(agent_state()) -> interrupt_info() | undefined.
beamai_agent:get_interrupt_info(Agent).
```

### State Queries

```erlang
%% Get Agent ID
-spec id(agent_state()) -> binary().
beamai_agent:id(Agent).

%% Get Agent name
-spec name(agent_state()) -> binary().
beamai_agent:name(Agent).

%% Get conversation message history
-spec messages(agent_state()) -> [map()].
beamai_agent:messages(Agent).

%% Get last assistant response
-spec last_response(agent_state()) -> binary() | undefined.
beamai_agent:last_response(Agent).

%% Get completed conversation turn count
-spec turn_count(agent_state()) -> non_neg_integer().
beamai_agent:turn_count(Agent).

%% Get internal ChatClient instance
-spec ChatClient(agent_state()) -> beamai_chat_client:chat_client().
beamai_agent:ChatClient(Agent).
```

### State Modification

```erlang
%% Set system prompt
-spec set_system_prompt(agent_state(), binary()) -> agent_state().
beamai_agent:set_system_prompt(Agent, Prompt).

%% Manually add message to history
-spec add_message(agent_state(), map()) -> agent_state().
beamai_agent:add_message(Agent, Message).

%% Clear message history
-spec clear_messages(agent_state()) -> agent_state().
beamai_agent:clear_messages(Agent).

%% Update user metadata (merge mode)
-spec update_metadata(agent_state(), map()) -> agent_state().
beamai_agent:update_metadata(Agent, Updates).
```

### Persistence

```erlang
%% Save Agent state to Memory
-spec save(agent_state()) -> ok | {error, term()}.
beamai_agent:save(Agent).

%% Restore Agent state from Memory
-spec restore(map(), term()) -> {ok, agent_state()} | {error, term()}.
beamai_agent:restore(Config, Memory).
```

### Configuration Options

```erlang
Config = #{
    %% ChatClient construction (Method 1: pre-built ChatClient, mutually exclusive with llm/plugins)
    chat_client => beamai_chat_client:chat_client(),

    %% ChatClient construction (Method 2: auto-build from components)
    llm => beamai_chat_model:config(),  %% LLM configuration
    plugins => [module()],                   %% Plugin module list (e.g., beamai_tool_file)
    middlewares => [{module(), map()}],       %% Middleware configuration

    %% Agent configuration
    system_prompt => binary(),               %% System prompt
    max_tool_iterations => pos_integer(),    %% Tool loop max iterations, default 10
    callbacks => callbacks(),                %% Callback function map
    memory => term(),                        %% Persistence backend instance
    auto_save => boolean(),                  %% Auto-save after each turn, default false
    id => binary(),                          %% Agent ID (default auto-generated)
    name => binary(),                        %% Agent name (default <<"agent">>)
    metadata => map(),                       %% User-defined metadata
    chat_client_settings => map(),                %% ChatClient settings
    interrupt_tools => [map()]               %% Interrupt-related tool definitions
}.
```

### Callback System (8 Hooks)

```erlang
-type callbacks() :: #{
    on_turn_start  => fun((Meta :: map()) -> ok),
    on_turn_end    => fun((Meta :: map()) -> ok),
    on_turn_error  => fun((Reason :: term(), Meta :: map()) -> ok),
    on_llm_call    => fun((Messages :: [map()], Meta :: map()) -> ok),
    on_tool_call   => fun((Name :: binary(), Args :: map()) -> ok | {interrupt, term()}),
    on_token       => fun((Token :: binary(), Meta :: map()) -> ok),
    on_interrupt   => fun((InterruptState :: map(), Meta :: map()) -> ok),
    on_resume      => fun((InterruptState :: map(), Meta :: map()) -> ok)
}.
```

| Callback | Trigger | Special Behavior |
|----------|---------|------------------|
| `on_turn_start` | New turn begins | - |
| `on_turn_end` | Turn completes normally | - |
| `on_turn_error` | Turn error occurs | - |
| `on_llm_call` | Before each LLM call | Injected via pre_chat filter |
| `on_tool_call` | Before each tool call | Can return `{interrupt, Reason}` to trigger interrupt |
| `on_token` | Streaming mode receives token | Stream mode only |
| `on_interrupt` | Agent enters interrupted state | - |
| `on_resume` | Agent resumes from interrupt | - |

### Return Value Types

```erlang
-type run_result() :: #{
    content := binary(),               %% LLM final reply text
    tool_calls_made => [map()],        %% All tool call records from this turn
    finish_reason => binary(),         %% LLM stop reason
    usage => map(),                    %% Token usage of the last LLM call
    total_usage => map(),              %% Sum over every LLM call in this run / resume (beamai 2.2.0)
    iterations => non_neg_integer()    %% Tool loop iteration count
}.

-type interrupt_info() :: #{
    reason := term(),                  %% Interrupt reason
    interrupt_type := tool_request | tool_result | callback | env_retry | confirmation,
    interrupted_tool_call => map(),    %% for confirmation: only the first pending call
    completed_results => [map()],
    pending_tool_calls => [map()],     %% confirmation: pending calls #{id, name, arguments}
    tool_calls => [map()],             %% confirmation: the whole batch
    created_at := integer()
}.
```

Confirmation pauses (`interrupt_type = confirmation`, from tools with `requires_confirmation`
or the agent's `confirmation` config) are resumed with `beamai_agent:confirm(Agent,
#{CallId => approve | {approve, Args} | reject | {reject, Note}})` — every pending call needs a
decision, otherwise `{error, {missing_decisions, Ids}}` — or in bulk with
`resume(Agent, <<"approved">> | <<"rejected">>)`.

---

## beamai_coordinator - Multi-Agent Coordinator

The coordinator is used to manage multiple Agents working together, supporting two modes: Pipeline (sequential execution) and Orchestrator (orchestrated execution).

**Important Change (v2.1):** Coordinator API parameters changed from using `Id` to using `CoordinatorPid`. Coordinator metadata is now stored in the Agent's `meta` field, solving the original ETS table process ownership issue.

### Starting Coordinator

```erlang
%% Generic start interface
-spec start_link(binary(), map()) -> {ok, pid()} | {error, term()}.
beamai_coordinator:start_link(Id, Opts).

%% Pipeline mode: tasks are passed sequentially between workers
-spec start_pipeline(binary(), map()) -> {ok, pid()} | {error, term()}.
beamai_coordinator:start_pipeline(Id, Opts).

%% Orchestrator mode: coordinator orchestrates multiple workers
-spec start_orchestrator(binary(), map()) -> {ok, pid()} | {error, term()}.
beamai_coordinator:start_orchestrator(Id, Opts).
```

### Configuration Options

```erlang
Opts = #{
    agents => [agent_def()],           %% Worker Agent definition list
    llm => llm_config(),               %% LLM configuration
    system_prompt => binary(),         %% Optional: coordinator system prompt
    max_iterations => integer()        %% Optional: maximum iterations, default 10
}.

%% Agent definition
agent_def() = #{
    name := binary(),                  %% Worker name (required)
    system_prompt := binary()          %% Worker system prompt (required)
}.
```

### Stopping Coordinator

```erlang
%% Stop coordinator and all its workers
-spec stop(pid()) -> ok | {error, term()}.
beamai_coordinator:stop(CoordinatorPid).
```

### Workers Management

```erlang
%% Get all workers
-spec get_workers(pid()) -> {ok, #{binary() => pid()}} | {error, term()}.
beamai_coordinator:get_workers(CoordinatorPid).

%% Get specific worker
-spec get_worker(pid(), binary()) -> {ok, pid()} | {error, term()}.
beamai_coordinator:get_worker(CoordinatorPid, WorkerName).
```

### Task Delegation

```erlang
%% Delegate task to specific worker
-spec delegate(pid(), binary(), binary()) -> {ok, binary()} | {error, term()}.
beamai_coordinator:delegate(CoordinatorPid, WorkerName, Task).

%% Delegate task to multiple workers in parallel
-spec delegate_parallel(pid(), [binary()], binary()) -> {ok, map()} | {error, term()}.
beamai_coordinator:delegate_parallel(CoordinatorPid, WorkerNames, Task).
%% Returns: {ok, #{WorkerName => {ok, Result} | {error, Reason}}}
```

### Usage Examples

```erlang
%% Pipeline example: Translation pipeline
LLM = beamai_chat_model:create(dashscope, #{model => <<"qwen-plus">>, api_key => ApiKey}),

{ok, Pipeline} = beamai_coordinator:start_pipeline(<<"translator">>, #{
    agents => [
        #{name => <<"cn_to_en">>, system_prompt => <<"Translate to English">>},
        #{name => <<"polisher">>, system_prompt => <<"Polish the English">>}
    ],
    llm => LLM
}),

%% Call a specific worker directly
{ok, Result} = beamai_coordinator:delegate(Pipeline, <<"cn_to_en">>, <<"Hello World">>),

%% Stop
beamai_coordinator:stop(Pipeline).
```

```erlang
%% Orchestrator example: Multi-expert consultation
{ok, Panel} = beamai_coordinator:start_orchestrator(<<"experts">>, #{
    agents => [
        #{name => <<"tech">>, system_prompt => <<"Technical expert">>},
        #{name => <<"biz">>, system_prompt => <<"Business expert">>}
    ],
    llm => LLM
}),

%% Consult multiple experts in parallel
{ok, Results} = beamai_coordinator:delegate_parallel(
    Panel, [<<"tech">>, <<"biz">>], <<"Analyze AI trends">>
),

beamai_coordinator:stop(Panel).
```

---

## Middleware System

Interceptor mechanism during Agent execution. The Middleware system is located in the `beamai_tools` module and is shared by `beamai_agent` and `beamai_deepagent`.

Detailed documentation: [MIDDLEWARE.md](MIDDLEWARE.md)

### beamai_middleware Behavior

```erlang
%% All callbacks are optional
-callback init(Opts :: map()) -> middleware_state().
-callback before_agent(State, MwState) -> middleware_result().
-callback after_agent(State, MwState) -> middleware_result().
-callback before_model(State, MwState) -> middleware_result().
-callback after_model(State, MwState) -> middleware_result().
-callback before_tools(State, MwState) -> middleware_result().
-callback after_tools(State, MwState) -> middleware_result().
```

### Return Value Types

```erlang
-type middleware_result() ::
    ok |                              %% No modification
    {update, map()} |                 %% Update graph state
    {goto, model | tools | '__end__'} |  %% Jump
    {update_goto, map(), goto_target()} |  %% Update and jump
    {halt, term()} |                  %% Halt execution
    {interrupt, interrupt_action()}.  %% Interrupt waiting for confirmation
```

### beamai_middleware_runner

```erlang
%% Initialize Middleware chain
-spec init([middleware_spec()]) -> middleware_chain().
beamai_middleware_runner:init(Specs).

%% Middleware specification format
Specs = [
    {middleware_module, Opts},           %% Module + Options
    {middleware_module, Opts, Priority}, %% Module + Options + Priority
    middleware_module                    %% Module name only
].

%% Execute hook
-spec run_hook(hook_name(), graph_state(), middleware_chain()) -> run_result().
beamai_middleware_runner:run_hook(HookName, State, Middlewares).

%% Get Middleware state
-spec get_middleware_state(module(), middleware_chain()) -> {ok, state()} | {error, not_found}.
beamai_middleware_runner:get_middleware_state(Module, Chain).
```

### beamai_middleware_presets

```erlang
%% Preset configurations
-spec default() -> [middleware_spec()].
-spec minimal() -> [middleware_spec()].
-spec production() -> [middleware_spec()].
-spec development() -> [middleware_spec()].
-spec human_in_loop() -> [middleware_spec()].

%% Presets with options
-spec default(map()) -> [middleware_spec()].
beamai_middleware_presets:default(#{
    call_limit => #{max_model_calls => 30},
    summarization => #{window_size => 25}
}).

%% Individual Middleware configuration
-spec call_limit(map()) -> middleware_spec().
-spec summarization(map()) -> middleware_spec().
-spec human_approval(map()) -> middleware_spec().
-spec tool_retry(map()) -> middleware_spec().
```

### Built-in Middleware

| Middleware | Module | Main Configuration |
|------------|--------|-------------------|
| Call Limit | `middleware_call_limit` | `max_model_calls`, `max_iterations` |
| Context Summarization | `middleware_summarization` | `window_size`, `max_tokens`, `summarize` |
| Human Approval | `middleware_human_approval` | `mode`, `timeout`, `tools` |
| Tool Retry | `middleware_tool_retry` | `max_retries`, `backoff` |
| Model Retry | `middleware_model_retry` | `max_retries`, `retryable_errors` |
| Model Fallback | `middleware_model_fallback` | `fallback_models`, `trigger_errors` |
| PII Detection | `middleware_pii_detection` | `action`, `types` |
| Tool Selection | `middleware_tool_selector` | `strategy`, `whitelist` |

### Custom Middleware Example

```erlang
-module(my_logging_middleware).
-behaviour(beamai_middleware).

-export([init/1, before_model/2, after_model/2]).

init(Opts) ->
    #{log_level => maps:get(log_level, Opts, info)}.

before_model(State, #{log_level := Level}) ->
    Messages = graph_state:get(State, messages, []),
    log(Level, "LLM Request: ~p messages", [length(Messages)]),
    {update, #{request_start => erlang:system_time(millisecond)}}.

after_model(State, #{log_level := Level}) ->
    Start = graph_state:get(State, request_start, 0),
    Duration = erlang:system_time(millisecond) - Start,
    log(Level, "LLM Response: ~pms", [Duration]),
    ok.

log(info, Fmt, Args) -> logger:info(Fmt, Args);
log(debug, Fmt, Args) -> logger:debug(Fmt, Args).
```

---

## beamai_deepagent - Deep Agent

Deep Agent supporting planning and parallel execution.

### Creation and Execution

```erlang
%% Create configuration
-spec new() -> config().
-spec new(map()) -> config().
beamai_deepagent:new().
beamai_deepagent:new(Opts).

%% Run Agent
-spec run(config(), binary()) -> {ok, result()} | {error, term()}.
beamai_deepagent:run(Config, Task).
```

### Result Queries

```erlang
%% Get plan
-spec get_plan(result()) -> plan() | undefined.
beamai_deepagent:get_plan(Result).

%% Get execution trace
-spec get_trace(result()) -> trace().
beamai_deepagent:get_trace(Result).
```

### Configuration Options

```erlang
Config = #{
    llm => llm_config(),                 %% LLM configuration
    tools => [tool_def()],               %% Custom tools
    system_prompt => binary(),           %% System prompt
    max_depth => integer(),              %% Maximum recursion depth, default 3
    max_iterations => integer(),         %% Maximum iterations, default 50
    planning_enabled => boolean(),       %% Enable planning, default true
    planning_mode => full | simple,      %% Planning mode, default full
    reflection_enabled => boolean(),     %% Enable reflection, default true
    filesystem_enabled => boolean(),     %% Enable filesystem tools
    filesystem => filesystem_config(),   %% Filesystem configuration
    human_in_loop => #{enabled => boolean()}  %% Human-in-loop configuration
}.
```

### Tool Provider

DeepAgent provides tools through `beamai_deepagent_tool_provider`, implementing the `beamai_tool_provider` behavior.

```erlang
%% Get tools via beamai_tool_registry
Config = #{depth => 0, planning_mode => full},
Tools = beamai_tool_registry:from_config(#{
    providers => [{beamai_deepagent_tool_provider, Config}]
}).

%% Direct access to tool collections
beamai_deepagent_tool_provider:base_tools().       %% Base tools
beamai_deepagent_tool_provider:plan_tools().       %% Plan tools
beamai_deepagent_tool_provider:subtask_tools().    %% Subtask tools
beamai_deepagent_tool_provider:reflect_tools().    %% Reflect tools
beamai_deepagent_tool_provider:filesystem_tools(). %% Filesystem tools
beamai_deepagent_tool_provider:todo_tools().       %% TodoList tools
beamai_deepagent_tool_provider:human_tools().      %% Human interaction tools

%% Provider interface
beamai_deepagent_tool_provider:info().             %% Get Provider info
beamai_deepagent_tool_provider:available().        %% Check if available
beamai_deepagent_tool_provider:list_tools(Opts).   %% Get tool list
beamai_deepagent_tool_provider:find_tool(Name, Opts). %% Find tool
```

### Tool Condition Judgment

| Tool Set | Condition |
|----------|-----------|
| Base tools | Always available |
| Plan tools | `planning_mode=full` and `depth=0` |
| TodoList tools | `planning_mode=simple` |
| Subtask tools | `depth < max_depth` |
| Reflect tools | `reflection_enabled=true` |
| Filesystem tools | `filesystem_enabled=true` or has `filesystem` config |
| Human tools | `human_in_loop.enabled=true` |

---

## beamai_llm - LLM Client

LLM client with multi-provider support and unified chat completion interface.

### LLM Configuration Management

LLM configuration is created using `beamai_chat_model:create/2`:

```erlang
%% Create LLM configuration directly
LLM = beamai_chat_model:create(anthropic, #{
    model => <<"glm-4.7">>,
    api_key => list_to_binary(os:getenv("ZHIPU_API_KEY")),
    base_url => <<"https://open.bigmodel.cn/api/anthropic">>,
    max_tokens => 2048
}).

%% Use helper modules (auto-read from environment variables)
LLM = example_llm_config:anthropic().     %% Zhipu Anthropic-compatible API
LLM = example_llm_config:claude().        %% Anthropic native API
LLM = example_llm_config:zhipu().         %% Zhipu native API
LLM = example_llm_config:openai_glm().    %% Zhipu OpenAI-compatible API
LLM = example_llm_config:deepseek().      %% DeepSeek API
LLM = example_llm_config:openai().        %% OpenAI API

%% Supports ZHIPU_ANTHROPIC_BASE_URL env var for custom API endpoint
LLM = test_zhipu_anthropic:create_llm().

%% Configuration reuse: multiple Agents share the same configuration
{ok, Agent1} = beamai_agent:new(#{llm => LLM, system_prompt => <<"Assistant 1">>}),
{ok, Agent2} = beamai_agent:new(#{llm => LLM, system_prompt => <<"Assistant 2">>}).
```

**Environment Variables:**

| Variable | Description |
|----------|-------------|
| `ZHIPU_API_KEY` | Zhipu API Key |
| `ZHIPU_ANTHROPIC_BASE_URL` | Zhipu Anthropic-compatible API URL (default: `https://open.bigmodel.cn/api/anthropic`) |
| `ANTHROPIC_API_KEY` | Anthropic native API Key |
| `DEEPSEEK_API_KEY` | DeepSeek API Key |
| `OPENAI_API_KEY` | OpenAI API Key |

**Advantages:**
- Configuration reuse: multiple Agents share the same LLM configuration
- Centralized management: API Key, model parameters unified configuration
- Provider abstraction: 11 built-in providers + custom provider support
- Automatic retry: built-in exponential backoff retry mechanism

### Configuration and Chat

```erlang
%% Create configuration
-spec create(provider(), map()) -> config().
beamai_chat_model:create(Provider, Opts).

%% Chat completion
-spec chat(config(), [map()]) -> {ok, map()} | {error, term()}.
beamai_chat_model:chat(Config, Messages).

%% Chat completion with options (supports tools, tool_choice, max_retries, etc.)
-spec chat(config(), [map()], map()) -> {ok, map()} | {error, term()}.
beamai_chat_model:chat(Config, Messages, Opts).

%% Streaming chat
-spec stream_chat(config(), [map()], fun()) -> {ok, map()} | {error, term()}.
beamai_chat_model:stream_chat(Config, Messages, Callback).

-spec stream_chat(config(), [map()], fun(), map()) -> {ok, map()} | {error, term()}.
beamai_chat_model:stream_chat(Config, Messages, Callback, Opts).
```

### Chat Options

```erlang
Opts = #{
    tools => [tool_spec()],           %% Tool definition list
    tool_choice => auto | none | required, %% Tool selection strategy
    max_retries => integer(),         %% Retry count (default 3)
    retry_delay => integer(),         %% Base retry delay in ms (default 1000)
    on_retry => fun(RetryState) -> ok %% Retry callback
}.
```

### Supported Providers

| Provider | Module | API Mode | Features |
|----------|--------|----------|----------|
| `openai` | llm_provider_openai | OpenAI | Chat, streaming, tool calling |
| `openai_responses` | llm_provider_openai_responses | OpenAI Responses | Chat, streaming, tool calling |
| `anthropic` | llm_provider_anthropic | Anthropic | Chat, streaming, tool calling |
| `deepseek` | llm_provider_deepseek | OpenAI compatible | Chat, streaming, tool calling |
| `zhipu` | llm_provider_zhipu | OpenAI compatible | Chat, streaming, tool calling, async |
| `dashscope` | llm_provider_dashscope | DashScope native | Chat, streaming, tool calling, web search |
| `ollama` | llm_provider_ollama | OpenAI compatible | Chat, streaming |
| `xai` | llm_provider_xai | OpenAI compatible | Chat, streaming, tool calling |
| `moonshot` / `kimi` | llm_provider_moonshot | OpenAI compatible | Chat, streaming, tool calling |
| `openrouter` | llm_provider_openrouter | OpenAI compatible | Chat, streaming, tool calling |
| `siliconflow` | llm_provider_siliconflow | OpenAI compatible | Chat, streaming, tool calling |
| `mock` | llm_provider_mock | Built-in | Mock LLM for testing |
| `{custom, Module}` | Custom | Custom | User-defined provider |

### DeepSeek Detailed Description

DeepSeek Provider uses the OpenAI-compatible API and supports thinking mode and multimodal input.

**Supported Models:**
- `deepseek-flash`: V4.1-Flash (default; thinking and non-thinking modes)
- `deepseek-v4-pro`: V4-Pro (thinking mode only)

**Configuration Example:**
```erlang
LLM = beamai_chat_model:create(deepseek, #{
    model => <<"deepseek-flash">>,
    api_key => list_to_binary(os:getenv("DEEPSEEK_API_KEY")),
    max_tokens => 4096
}).
```

### Alibaba Cloud DashScope Detailed Description

DashScope Provider uses DashScope native API, automatically selecting endpoints based on model type:
- **Text generation models** (`qwen-plus`, `qwen-max`, `qwen-turbo`): Use `/api/v1/services/aigc/text-generation/generation`
- **Multimodal models** (`qwen-vl-plus`, `qwen-audio`, etc.): Use `/api/v1/services/aigc/multimodal-generation/generation`

**Unique Parameters:**
- `enable_search => true`: Enable web search functionality
- `tool_choice => <<"required">>`: Force tool calling

**Streaming Output:**
- Request header: `X-DashScope-SSE: enable`
- Parameter: `parameters.incremental_output: true`

### LLM Configuration Parameters

`beamai_chat_model:create/2` supports the following parameters:

```erlang
LLM = beamai_chat_model:create(Provider, #{
    model => binary(),                   %% Model name (required)
    api_key => binary(),                 %% API Key (required, except ollama/mock)
    base_url => binary(),                %% Optional: custom URL
    timeout => integer(),                %% Optional: timeout (milliseconds)
    max_tokens => integer(),             %% Optional: maximum tokens
    temperature => float()               %% Optional: temperature parameter (0.0 - 2.0)
}).
```

**Provider Types:** `openai | openai_responses | anthropic | deepseek | zhipu | dashscope | ollama | xai | moonshot | kimi | openrouter | siliconflow | mock | {custom, module()}`

**Config Type Marker:** The returned config map includes `'__llm_config__' => true` marker for internal validation.

---

## beamai_memory - Memory Management

Unified memory and checkpoint management system.

### Creating Memory

Memory is constructed by combining a storage backend with a snapshot manager:

```erlang
%% Step 1: Start storage backend (ETS or SQLite)
{ok, _} = beamai_store_ets:start_link(my_store, #{}).

%% Step 2: Create state store
StateStore = beamai_state_store:new({beamai_store_ets, my_store}).

%% Step 3: Create snapshot manager
Mgr = beamai_process_snapshot:new(StateStore).

%% Step 4: Build Memory tuple
Memory = {Mgr, #{thread_id => <<"my-session">>}}.
```

### Integration with Agent

```erlang
%% Create Agent with Memory (auto_save enables per-turn auto-save)
{ok, Agent0} = beamai_agent:new(#{
    llm => LLM,
    memory => Memory,
    auto_save => true
}).

%% Manual save
ok = beamai_agent:save(Agent).

%% Restore Agent from Memory
{ok, RestoredAgent} = beamai_agent:restore(#{llm => LLM}, Memory).
```

### Storage Backends

| Backend | Module | Features |
|---------|--------|----------|
| ETS | `beamai_store_ets` | In-memory, high performance, lost on process restart |
| SQLite | `beamai_store_sqlite` | Persistent storage, survives restarts |

---

## beamai_tools - Tool Library and Middleware System

Unified tool definition and management, as well as Agent execution middleware system.

beamai_tools contains two core functionalities:
- **Tool System**: Tool definition, registration, Provider mechanism
- **Middleware System**: Agent execution interception, enhancement, and control (see [Middleware System](#middleware-system))

### Tool Retrieval

```erlang
%% Get tools
-spec get_tools(category() | [category()]) -> [tool_def()].
-spec get_tools(category(), map()) -> [tool_def()].
beamai_tools:get_tools(Categories).
beamai_tools:get_tools(Categories, Opts).

%% Get all tools
-spec get_all_tools() -> [tool_def()].
beamai_tools:get_all_tools().

%% Find tool
-spec find_tool(binary()) -> {ok, tool_def()} | {error, not_found}.
beamai_tools:find_tool(Name).
```

### Tool Execution

```erlang
%% Execute tool
-spec execute(binary(), map()) -> {ok, term()} | {error, term()}.
-spec execute(binary(), map(), map()) -> {ok, term()} | {error, term()}.
beamai_tools:execute(ToolName, Args).
beamai_tools:execute(ToolName, Args, Opts).
```

### Tool Conversion

```erlang
%% Convert to LLM format
-spec to_llm_spec(tool_def()) -> map().
-spec to_llm_specs([tool_def()]) -> [map()].
beamai_tools:to_llm_spec(Tool).
beamai_tools:to_llm_specs(Tools).
```

### Tool Registry

```erlang
%% Build tool list
Registry = beamai_tool_registry:new(),
R1 = beamai_tool_registry:add_tools(Registry, Tools),
R2 = beamai_tool_registry:add_provider(R1, Provider),
Tools = beamai_tool_registry:build(R2).

%% Convenience function
Tools = beamai_tool_registry:from_config(#{
    tools => [Tool1, Tool2],
    providers => [Provider1, Provider2]
}).
```

⚠️ From upstream beamai 3.2.0 the registry validates tool names at
registration time: a name that does not match `^[a-zA-Z0-9_-]{1,64}$` raises
`error({invalid_tool_name, Name, Suggested})` (the suggestion is `undefined`
when the name is not a binary). `beamai_chat_client:add_tool/2`, `add_tools/2`
and `add_tool_module/2` all go through the registry and behave the same way.
External tools (MCP servers and friends) should be sanitized on ingestion, see
the [beamai_mcp adapter](#beamai_mcp---mcp-protocol).

---

## beamai_core - Core Module

### Graph Execution Engine

```erlang
%% Build Graph
Graph = graph_builder:new()
    |> graph_builder:add_node(NodeName, {Module, Opts})
    |> graph_builder:add_edge(From, To, Condition)
    |> graph_builder:set_entry(EntryNode)
    |> graph_builder:build().

%% Execute Graph
-spec run(graph(), state()) -> {ok, state()} | {error, term()}.
graph_runner:run(Graph, InitialState).

%% Graph DSL
Graph = graph_dsl:compile(#{
    nodes => #{...},
    edges => [...],
    entry => atom()
}).
```

### Graph State

```erlang
%% Create state
-spec new(map()) -> state().
graph_state:new(Data).

%% Read/Write state
-spec get(state(), key()) -> value().
-spec set(state(), key(), value()) -> state().
graph_state:get(State, Key).
graph_state:set(State, Key, Value).

%% User context operations
-spec get_context(state()) -> map().
-spec get_context(state(), key()) -> value() | undefined.
-spec set_context(state(), map()) -> state().
-spec update_context(state(), map()) -> state().
graph_state:get_context(State).
graph_state:get_context(State, Key).
graph_state:set_context(State, Context).
graph_state:update_context(State, Updates).
```

### Graph State Reducer

Field-level reducers for merging node-returned deltas into global state.

```erlang
%% Apply delta
-spec apply_delta(state(), delta(), field_reducers()) -> state().
-spec apply_deltas(state(), [delta()], field_reducers()) -> state().
graph_state_reducer:apply_delta(State, Delta, FieldReducers).
graph_state_reducer:apply_deltas(State, Deltas, FieldReducers).

%% Built-in Reducers
graph_state_reducer:append_reducer(Old, New) -> list().
graph_state_reducer:merge_reducer(Old, New) -> map().
graph_state_reducer:increment_reducer(Old, Delta) -> number().
graph_state_reducer:last_write_win_reducer(Old, New) -> term().
```

**Reducer Configuration Format:**

```erlang
FieldReducers = #{
    %% Normal reducer
    <<"messages">> => fun graph_state_reducer:append_reducer/2,

    %% Transform reducer: accumulate counter_incr to counter
    <<"counter_incr">> => {transform, <<"counter">>, fun graph_state_reducer:increment_reducer/2}
}.
```

### Pregel Distributed Computing

```erlang
%% Create Pregel graph
{ok, Graph} = pregel_graph:new(Config).

%% Add vertices and edges
pregel_graph:add_vertex(Graph, VertexId, Data).
pregel_graph:add_edge(Graph, From, To, Weight).

%% Run computation
{ok, Result} = pregel:run(Graph, ComputeFn, MaxIterations).
```

### HTTP Client

BeamAI provides a unified HTTP client interface, supporting both Gun and Hackney backends.

```erlang
%% Send request (automatically uses configured backend)
-spec request(method(), url(), headers(), body(), opts()) -> {ok, response()} | {error, term()}.
beamai_http:request(Method, Url, Headers, Body, Opts).

%% Convenience functions
-spec get(url(), headers()) -> {ok, response()} | {error, term()}.
-spec post(url(), headers(), body()) -> {ok, response()} | {error, term()}.
beamai_http:get(Url, Headers).
beamai_http:post(Url, Headers, Body).

%% Streaming request (SSE)
-spec stream_request(url(), headers(), body(), callback(), opts()) -> {ok, term()} | {error, term()}.
beamai_http:stream_request(Url, Headers, Body, Callback, Opts).
```

### HTTP Backend Configuration

```erlang
%% Application configuration (sys.config)
{beamai_core, [
    %% Select HTTP backend: beamai_http_gun (default) or beamai_http_hackney
    {http_backend, beamai_http_gun},

    %% Gun connection pool configuration
    {http_pool, #{
        max_connections => 100,        %% Maximum connections
        connection_timeout => 30000,   %% Connection timeout (milliseconds)
        idle_timeout => 60000          %% Idle timeout (milliseconds)
    }}
]}.
```

**Backend Comparison:**

| Feature | Gun (default) | Hackney |
|---------|---------------|---------|
| HTTP/2 | Supported | Not supported |
| Connection pool | beamai_http_pool | hackney built-in pool |
| TLS | Automatically uses system CA certificates (OTP 25+) | hackney default config |
| Dependency | gun 2.1.0 | hackney |
| Recommended scenario | Production, needs HTTP/2 | Legacy system compatibility |

### HTTP Connection Pool (Gun Backend)

When using the Gun backend, beamai_http_pool is automatically started as a child process of the beamai_core application.

```erlang
%% Connection pool API
-spec checkout(host(), port(), protocol()) -> {ok, connection()} | {error, term()}.
beamai_http_pool:checkout(Host, Port, Protocol).

-spec checkin(connection()) -> ok.
beamai_http_pool:checkin(Conn).

%% View connection pool status
-spec get_stats() -> map().
beamai_http_pool:get_stats().
```

---

## beamai_a2a - A2A Protocol

Agent-to-Agent communication protocol implementation.

### Server

```erlang
%% Start server
-spec start_link(map()) -> {ok, pid()}.
beamai_a2a_server:start_link(Config).

Config = #{
    handler => module(),                 %% Request handler
    port => integer(),                   %% HTTP port
    auth => auth_config()                %% Authentication configuration
}.
```

### Client

```erlang
%% Discover Agent
-spec discover(binary()) -> {ok, agent_card()} | {error, term()}.
beamai_a2a_client:discover(AgentUrl).

%% Send message
-spec send_message(binary(), message()) -> {ok, response()} | {error, term()}.
beamai_a2a_client:send_message(AgentUrl, Message).
```

### Agent Card

```erlang
%% Create Card
-spec new(map()) -> agent_card().
beamai_a2a_card:new(#{
    name => binary(),
    description => binary(),
    url => binary(),
    capabilities => [binary()]
}).

%% Validate Card
-spec validate(agent_card()) -> ok | {error, term()}.
beamai_a2a_card:validate(Card).
```

---

## beamai_mcp - MCP Protocol

Model Context Protocol implementation.

### Client

```erlang
%% Connect to MCP server
-spec start_link(config()) -> {ok, pid()} | {error, term()}.
beamai_mcp_client:start_link(Config).

Config = #{
    transport => stdio | http | sse,
    command => binary(),                 %% stdio: command
    url => binary()                      %% http/sse: URL
}.

%% List tools
-spec list_tools(client()) -> {ok, [tool()]} | {error, term()}.
beamai_mcp_client:list_tools(Client).

%% Call tool
-spec call_tool(client(), binary(), map()) -> {ok, result()} | {error, term()}.
beamai_mcp_client:call_tool(Client, ToolName, Args).

%% List resources
-spec list_resources(pid()) -> {ok, [resource()]} | {error, term()}.
beamai_mcp_client:list_resources(Client).

%% Skills extension (SEP-2640)
-spec list_skills(pid()) -> {ok, [map()]} | {error, term()}.
beamai_mcp_client:list_skills(Client).
```

### Server

```erlang
%% Start server
-spec start_link(config()) -> {ok, pid()}.
beamai_mcp_server:start_link(Config).

%% Register tool
-spec register_tool(pid(), tool_def()) -> ok.
beamai_mcp_server:register_tool(Server, Tool).

%% Register resource
-spec register_resource(pid(), resource_def()) -> ok.
beamai_mcp_server:register_resource(Server, Resource).
```

### Adapter

```erlang
%% MCP tool -> beamai tool (input_schema is passed through verbatim; the name
%% is sanitized to a provider-legal name)
-spec mcp_tool_to_beamai_tool(tool()) -> beamai_tool().
beamai_mcp_adapter:mcp_tool_to_beamai_tool(Tool).

-spec mcp_tools_to_beamai_tools([tool()]) -> [beamai_tool()].
beamai_mcp_adapter:mcp_tools_to_beamai_tools(Tools).
```

⚠️ Tool names are sanitized to a provider-legal name (`^[a-zA-Z0-9_-]{1,64}$`):
MCP server tool names often contain `.` or `/`, which gets a 400 from the
provider and also trips beamai 3.2.0's registration-time rejection
(`error({invalid_tool_name, Name, Suggested})`). The cleanup uses
`beamai_tool:sanitize_name/1`; names that still collide within one batch get
an extra hash suffix. **The original name is kept in
`metadata => #{mcp_name => OriginalName}`**, and calls to the MCP server still
use the original name.

⚠️ **JSON Schema -> atom-key DSL**: the adapter also approximates JSON Schema as
the BeamAI parameter DSL (`parameters`). Its structural keys and type values are
atoms (`type`, `required`, `object`, `string`, and friends). Remote property
names and enum values stay binaries, and no atoms are created from external
input. The original `input_schema` is still passed through and takes precedence
in upstream lenient validation; conversion omits unsupported keywords such as
`oneOf`, `allOf`, `$ref`, and `patternProperties`. Do not treat the projection
as a complete schema or security boundary.

---

## beamai_rag - RAG Functionality

Retrieval Augmented Generation module. Full details in
[apps/beamai_rag/README_EN.md](../apps/beamai_rag/README_EN.md).

The pipeline is an **immutable value**: indexing and generation return a new
pipeline that must be carried forward.

### RAG Workflow

```erlang
%% Create a pipeline (returns the pipeline directly, not {ok, _})
-spec new(map()) -> rag_pipeline().
Rag0 = beamai_rag:new(#{
    embeddings => #{provider => siliconflow, api_key => EmbKey},
    reranker => #{provider => siliconflow, api_key => RerankKey},  %% optional
    llm => #{provider => openai, model => <<"gpt-4o">>, api_key => LLMKey}
}),

%% Index a document (split -> embed -> store)
-spec index_document(rag_pipeline(), binary(), map()) ->
    {ok, binary(), rag_pipeline()} | {error, term()}.
{ok, DocId, Rag1} = beamai_rag:index_document(Rag0, Content, Metadata),

%% Bulk indexing: input is [{Content, Metadata}]
{ok, DocIds, Rag2} = beamai_rag:index_documents(Rag1, Documents, #{}),

%% Retrieval (two-stage automatically when a reranker is configured)
-spec retrieve(rag_pipeline(), binary(), map()) ->
    {ok, [search_result()]} | {error, term()}.
{ok, Results} = beamai_rag:retrieve(Rag2, Query, #{top_k => 5}),

%% Retrieval + generation
-spec query(rag_pipeline(), binary(), map()) ->
    {ok, binary(), rag_pipeline()} | {error, term()}.
{ok, Answer, Rag3} = beamai_rag:query(Rag2, Question, #{top_k => 3}).
```

Search result shape (the document is nested under `document`):

```erlang
#{document := #{id := _, content := _, embedding := _, metadata := _},
  score := float(),          %% rerank score once reranking is enabled
  rerank_score => float(),   %% present only after reranking
  vector_score => float()}   %% present only after reranking
```

### Vector Embeddings

```erlang
%% Model construction: provider (backed by beamai_embedding) / built-in OpenAI / local
-spec new_provider(atom() | {custom, module()}, map()) -> embedding_model().
Model = beamai_embeddings:new_provider(dashscope, #{api_key => Key}),

%% Embedding (provider mode batches automatically against the provider limit)
-spec embed_text(embedding_model(), binary()) -> {ok, vector()} | {error, term()}.
-spec embed_batch(embedding_model(), [binary()]) -> {ok, [vector()]} | {error, term()}.
beamai_embeddings:embed_text(Model, Text).
beamai_embeddings:embed_batch(Model, Texts).
```

### Vector Store (In-Memory)

```erlang
%% Create a store (options are currently ignored)
-spec new() -> vector_store().
Store = beamai_vector_store:new(),

%% Add a document (needs content and embedding; the store generates the id)
-spec add_document(vector_store(), map()) -> {ok, document_id(), vector_store()}.
{ok, DocId, Store1} = beamai_vector_store:add_document(Store, DocInput),

%% Similarity search: options are #{top_k, min_score, filter}
-spec search(vector_store(), vector(), map()) -> {ok, [search_result()]}.
{ok, Results} = beamai_vector_store:search(Store1, QueryVector, #{top_k => 5}).
```

### Reranking

```erlang
%% Called by the pipeline automatically; usable standalone too
-spec rerank(reranker(), binary(), [search_result()], map()) ->
    {ok, [search_result()]} | {error, term()}.
Reranker = beamai_rag_reranker:new(#{provider => cohere, api_key => Key}),
{ok, Ranked} = beamai_rag_reranker:rerank(Reranker, Query, Candidates, #{top_n => 5}).
```

---

## Common Types

### Tool Definition (tool_spec)

```erlang
-type tool_spec() :: #{
    name := binary(),                    % Required: tool name
    handler := handler(),                % Required: handler function
    description => binary(),             % Optional: description (for LLM understanding)
    parameters => parameters_schema(),   % Optional: parameter definitions
    tag => binary() | [binary()],        % Optional: classification tags
    timeout => pos_integer(),            % Optional: timeout (milliseconds)
    retry => #{max => integer(), delay => integer()},  % Optional: retry strategy
    metadata => map()                    % Optional: custom metadata
}.

-type handler() ::
    fun((args()) -> tool_result())                        % fun/1: args only
    | fun((args(), beamai_context:t()) -> tool_result())  % fun/2: args + context
    | {module(), atom()}                                  % {M, F}: module function
    | {module(), atom(), [term()]}.                       % {M, F, ExtraArgs}

-type tool_result() ::
    {ok, term()}                          % Success with result
    | {ok, term(), beamai_context:t()}    % Success with result and updated context
    | {error, term()}.                    % Failure
```

### Message Types

```erlang
-type message() :: #{
    role := user | assistant | system | tool,
    content := binary() | null,
    tool_calls => [tool_call()],
    tool_call_id => binary()
}.
```

### LLM Response

```erlang
-type llm_response() :: #{
    id := binary(),
    model := binary(),
    content := binary() | null,
    tool_calls := [tool_call()],
    finish_reason := binary(),
    usage => usage_info()
}.
```

---

## beamai_policy - Upper-layer Runtime Policies

Policy filters for agents. Full details in
[apps/beamai_policy/README_EN.md](../apps/beamai_policy/README_EN.md).

### Context compaction

```erlang
%% Compaction filter (mount it in the ChatClient's filters)
-spec filter(map()) -> beamai_filter().
beamai_policy_compaction:filter(Opts).

%% Summarizer backed by an LLM config
-spec chat_model_summarizer(map()) -> fun((binary()) -> binary() | undefined).
beamai_policy_compaction:chat_model_summarizer(LlmConfig).

%% Pure functions: safe cuts, micro-compaction, drop oldest
-spec forbidden_cuts([map()]) -> map().
beamai_policy_compaction:forbidden_cuts(Msgs).

-spec find_safe_cut([map()], non_neg_integer(), map()) -> non_neg_integer() | undefined.
beamai_policy_compaction:find_safe_cut(Msgs, 0, Budget).

-spec compact([map()], non_neg_integer(), map()) -> map().
beamai_policy_compaction:compact(Msgs, Threshold, Opts).
```

### Tool output truncation

```erlang
%% Truncation filter (around_tool)
-spec filter(map()) -> beamai_filter().
beamai_policy_tool_output:filter(Opts).

%% Tool that reads the full text back (mount it on the ChatClient)
-spec read_tool(map()) -> beamai_tool().
beamai_policy_tool_output:read_tool(KvHandle).

%% Pure function: keep head and tail, truncate the middle
-spec truncate_middle(binary(), pos_integer()) -> binary().
beamai_policy_tool_output:truncate_middle(Content, MaxChars).
```

### Admission control

```erlang
%% Start the permit pool (8 tickets per key by default); the host owns it
-spec start_link(map()) -> {ok, pid()} | {error, term()}.
beamai_policy_admission:start_link(#{permits => 8}).

%% Admission filter
-spec filter(pid(), map()) -> beamai_filter().
beamai_policy_admission:filter(Pool, #{timeout => 30000});

%% Acquire / release a permit
-spec acquire(pid(), binary(), timeout()) -> {ok, permit()} | {error, term()}.
beamai_policy_admission:acquire(Pool, Key, Timeout).

-spec release(pid(), permit()) -> ok.
beamai_policy_admission:release(Pool, Permit).

%% Rate-limit snapshot
-spec parse_rate_limit(map()) -> map() | undefined.
beamai_policy_admission:parse_rate_limit(ResponseMetadata).
```

### Approval and guards

```erlang
%% Approval filter (synchronous) / HITL confirmation / legacy entry point
-spec filter(map()) -> beamai_filter().
beamai_policy_approval:filter(#{policy => Policy, approver => Approver}).

-spec confirmation(map()) -> map().
beamai_policy_approval:confirmation(#{policy => Policy, scope => Scope}).

-spec approve_fun(map()) -> fun((map()) -> map()).
beamai_policy_approval:approve_fun(#{approver => Approver}).

%% Failure guard and dead-loop reminder
-spec filter(map()) -> beamai_filter().
beamai_policy_tool_guard:filter(#{repeat_limit => 3}).

-spec filter(map()) -> beamai_filter().
beamai_policy_dead_loop:filter(#{window => 6}).
```

---

## Error Handling

All APIs return `{ok, Result}` or `{error, Reason}` format. Common error types:

| Error | Description |
|-------|-------------|
| `{error, missing_api_key}` | API Key not configured |
| `{error, timeout}` | Request timeout |
| `{error, {http_error, Code, Body}}` | HTTP error |
| `{error, {api_error, Details}}` | API returned error |
| `{error, not_found}` | Resource not found |
| `{error, storage_not_enabled}` | Storage not enabled |

---

## More Documentation

- [README.md](../README.md) - Project overview
- [ARCHITECTURE.md](ARCHITECTURE.md) - Architecture design
- Module READMEs:
  - [beamai_core](../apps/beamai_core/README.md)
  - [beamai_llm](../apps/beamai_llm/README.md)
  - [beamai_agent](../apps/beamai_agent/README.md)
  - [beamai_deepagent](../apps/beamai_deepagent/README.md)
  - [beamai_memory](../apps/beamai_memory/README.md)
  - [beamai_tools](../apps/beamai_tools/README.md)
  - [beamai_a2a](../apps/beamai_a2a/README.md)
  - [beamai_mcp](../apps/beamai_mcp/README.md)
  - [beamai_rag](../apps/beamai_rag/README.md)
  - [beamai_policy](../apps/beamai_policy/README_EN.md)
