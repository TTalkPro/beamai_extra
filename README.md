# BeamAI Extra - Erlang Agent Framework 扩展

[![License](https://img.shields.io/badge/license-Apache%202.0-blue.svg)](LICENSE)
[![Erlang/OTP](https://img.shields.io/badge/Erlang%2FOTP-27%2B-red.svg)](https://www.erlang.org/)
[![Build](https://img.shields.io/badge/build-rebar3-brightgreen.svg)](https://rebar3.org/)

[English](README_EN.md) | 中文

基于 [BeamAI](https://github.com/TTalkPro/beamai) 的高性能 AI Agent 扩展框架，提供完整的 Agent 开发工具链。

本项目依赖 [BeamAI 核心库](https://github.com/TTalkPro/beamai) 的 v3.4.1 tag，包含以下扩展功能：

## 特性

- **ChatClient/Tool 架构**: 语义化的工具注册和调用系统
  - 基于 Semantic Kernel 理念的 ChatClient 核心
  - 统一的 Tool 定义和管理
  - Filter 过滤器和安全验证

- **Simple Agent（上游 BeamAI）**: 基于工具循环的 ReAct Agent
  - 纯函数式 API（`new/1` → `run/2` → 新状态）
  - 支持自定义工具、Plugin 加载、系统提示词
  - 8 个回调钩子（turn/llm/tool/token/interrupt/resume）
  - 流式输出（`stream/2`）
  - 中断和恢复支持（Human-in-the-Loop）
  - 可插拔跨轮 Memory（窗口 / 压缩 / ETS / DETS / 自定义 provider）
  - 子 Agent 委派与并行执行（SubAgent）

- **协议支持**: A2A、MCP 和 AG-UI
  - Agent-to-Agent 通信协议（A2A 1.0：JSON-RPC 与 HTTP+JSON 两种绑定、SSE 流式、
    任务中断续接、多份推送配置、扩展名片与 JWS 签名、任务与推送配置可插拔存储）
  - Model Context Protocol 集成（默认 `2026-07-28` modern era，legacy 可显式启用）
    - 外来工具名按 provider 规则清洗（`^[a-zA-Z0-9_-]{1,64}$`），原名留在
      `metadata.mcp_name`，调 MCP server 仍用原名
    - ⚠️ JSON Schema 会被近似转换成 BeamAI 参数 DSL（固定 atom 键 / 类型）；
      原始 `input_schema` 仍透传并优先用于 lenient 校验。未支持关键字会省略，
      不要把该投影当作完整 schema 或安全边界
  - Agent 事件流运行时：会话持久化、断线重连、状态差分、认证与限流、SubAgent lane、
    前端工具结果显式 `content` 多模态附件

- **安全扩展**: 隐私脱敏与命令沙盒
  - 发给模型前脱敏，返回文本与流式 token 中还原敏感信息
  - Linux bubblewrap 命令沙盒、文件路径守卫与审批编排

- **RAG**: 检索增强生成
  - 向量嵌入和相似度搜索
  - 文本分割

- **运行策略（beamai_policy）**: Agent 上层策略 filter
  - 摘要式上下文压缩（微压缩 → 安全切点摘要 → 丢最老 → 超长重发）
  - 工具结果头尾截断 + 全文另存 + `read_tool_output` 读回
  - 并发准入（按键票据池、FIFO 排队可超时、限流头快照）
  - 审批策略（声明式规则、会话缓存、审批者链、拒绝熔断）
  - 失败保护与死循环提醒

## 快速开始

### 1. 启动 Shell

```bash
export ZHIPU_API_KEY=your_key_here
# 可选：自定义 Anthropic 兼容 API 地址（默认: https://open.bigmodel.cn/api/anthropic）
export ZHIPU_ANTHROPIC_BASE_URL=https://open.bigmodel.cn/api/anthropic
rebar3 shell
```

### 2. Simple Agent（基本用法）

```erlang
%% 创建 LLM 配置（使用 beamai_chat_model:create/2）
LLM = beamai_chat_model:create(anthropic, #{
    model => <<"glm-4.7">>,
    api_key => list_to_binary(os:getenv("ZHIPU_API_KEY")),
    base_url => <<"https://open.bigmodel.cn/api/anthropic">>
}),

%% 创建 Agent（纯函数 API，返回不可变状态）
{ok, Agent0} = beamai_agent:new(#{
    system_prompt => <<"你是一个有帮助的助手。"/utf8>>,
    llm => LLM
}),

%% 运行 Agent（返回结果和新状态）
{ok, Result, _Agent1} = beamai_agent:run(Agent0, <<"你好！"/utf8>>),

%% 查看结果
Content = maps:get(content, Result).
```

### 3. Simple Agent（多轮对话）

```erlang
%% 多轮对话通过状态传递实现，消息历史自动累积
{ok, Agent0} = beamai_agent:new(#{
    llm => LLM,
    system_prompt => <<"你是一个记忆助手。"/utf8>>
}),
{ok, _, Agent1} = beamai_agent:run(Agent0, <<"我叫张三"/utf8>>),
{ok, Result, _Agent2} = beamai_agent:run(Agent1, <<"我叫什么名字？"/utf8>>).
%% Agent 会记得用户叫张三

%% 查看对话状态
beamai_agent:turn_count(Agent1).    %% => 1
beamai_agent:messages(Agent1).      %% => 消息历史列表
beamai_agent:last_response(Agent1). %% => 上一次助手回复
```

### 4. Simple Agent（使用 ChatClient + Tool 注册工具）

```erlang
%% 方式一：直接在 Agent 中定义工具（通过 ChatClient 自动构建）
ChatClient0 = beamai_chat_client:new(),
LlmConfig = beamai_chat_model:create(anthropic, #{
    api_key => list_to_binary(os:getenv("ZHIPU_API_KEY")),
    base_url => <<"https://open.bigmodel.cn/api/anthropic">>,
    model => <<"glm-4.7">>
}),
K1 = beamai_chat_client:add_chat_model(ChatClient0, LlmConfig),
K2 = beamai_chat_client:add_tool(K1, #{
    name => <<"get_weather">>,
    description => <<"获取城市天气"/utf8>>,
    parameters => #{
        <<"city">> => #{type => string, required => true, description => <<"城市名称"/utf8>>}
    },
    handler => fun(#{<<"city">> := City}, _Ctx) ->
        {ok, #{city => City, temp => 25, condition => <<"Sunny">>}}
    end
}),

%% 使用预构建 ChatClient 创建 Agent
{ok, Agent0} = beamai_agent:new(#{
    chat_client => K2,
    system_prompt => <<"你是天气助手。"/utf8>>
}),
{ok, Result, _} = beamai_agent:run(Agent0, <<"北京天气怎么样？"/utf8>>).

%% 方式二：使用 plugins 加载内置工具模块
{ok, Agent0} = beamai_agent:new(#{
    llm => LlmConfig,
    plugins => [beamai_tool_file],
    system_prompt => <<"你是文件助手。"/utf8>>
}),
{ok, Result, _} = beamai_agent:run(Agent0, <<"列出 src 目录下的文件"/utf8>>).
```

### 5. Simple Agent（带跨轮 Memory）

```erlang
%% 创建可控生命周期的 ETS 记忆后端
{ok, _} = beamai_chat_memory_ets:start_link(my_store),
Memory = {store, beamai_chat_memory_ets:handle(my_store)},

%% conversation_id 相同的 Agent 会从同一后端载入跨轮历史
{ok, Agent0} = beamai_agent:new(#{
    llm => LLM,
    system_prompt => <<"你是持久化助手。"/utf8>>,
    memory => Memory,
    conversation_id => <<"my-session">>
}),

%% 每轮结束后的 user/assistant/tool 消息会持久化
{ok, _, Agent1} = beamai_agent:run(Agent0, <<"记住：密码是 12345"/utf8>>),

%% 新建 Agent 并指向同一会话
{ok, Agent2} = beamai_agent:new(#{
    llm => LLM,
    system_prompt => <<"你是持久化助手。"/utf8>>,
    memory => Memory,
    conversation_id => <<"my-session">>
}),
{ok, Result, _Agent3} = beamai_agent:run(Agent2, <<"密码是多少？"/utf8>>).
%% Agent 会记得密码是 12345
```

## 架构

### 应用结构

**核心依赖（来自 [BeamAI](https://github.com/TTalkPro/beamai)）：**

```
beamai (外部依赖)
├── beamai_core/        # 核心框架
│   ├── ChatClient         # beamai_chat_client, beamai_tool, beamai_context,
│   │                  # beamai_filter, beamai_prompt, beamai_result
│   ├── LLM            # beamai_chat_response (统一 LLM 响应访问器)
│   ├── HTTP           # beamai_http, beamai_http_gun, beamai_http_pool
│   ├── Memory         # beamai_chat_memory, beamai_memory_provider,
│   │                  # beamai_chat_memory_ets, beamai_memory_provider_default
│   ├── Behaviours     # beamai_chat_behaviour, beamai_http_behaviour,
│   │                  # beamai_chat_memory, beamai_memory_provider
│   └── Utils          # beamai_id, beamai_jsonrpc, beamai_sse, beamai_utils
│
├── beamai_llm/         # LLM 客户端
│   ├── Chat           # beamai_chat_model
│   ├── Parser         # beamai_output_parser, beamai_parser_json
│   ├── Adapters       # llm_message_adapter, llm_response_adapter, llm_tool_adapter
│   └── Providers      # OpenAI, OpenAI Responses, Anthropic, DeepSeek, Zhipu,
│                      # DashScope, Ollama, xAI, Moonshot/Kimi, OpenRouter,
│                      # SiliconFlow
│
├── beamai_agent/       # SimpleAgent（ReAct 循环、回调、中断/恢复、SubAgent）
│   ├── Core           # beamai_agent, beamai_agent_state, beamai_agent_callbacks,
│   │                  # beamai_agent_event, beamai_agent_interrupt
│   ├── Memory         # 分支 / 时间线与暂停快照存储
│   ├── Execution      # beamai_agent_tool_loop, beamai_tool_calling_manager,
│   │                  # beamai_tool_batch_worker
│   └── SubAgents      # beamai_agent_delegate, beamai_subagent_manager
```

**本项目扩展：**

```
apps/
├── beamai_tools/       # 工具和中间件系统
│   ├── Core           # beamai_tools, beamai_tool_behaviour
│   ├── Middleware     # beamai_middleware, beamai_middleware_runner,
│   │                  # middleware_call_limit, middleware_tool_retry
│   ├── Security       # beamai_tool_security
│   └── Tools          # beamai_tool_file, beamai_tool_shell,
│                      # beamai_tool_human, beamai_tool_todo
│
├── beamai_a2a/         # A2A 协议实现
│   ├── Server         # 注册表、任务进程、执行器、推送
│   ├── Bindings       # JSON-RPC 与 HTTP+JSON（REST）绑定
│   ├── Store          # 存储接口与内存实现（可换持久化）
│   └── Client         # A2A 客户端
│
├── beamai_mcp/         # MCP 协议实现
│   ├── Server         # MCP 服务端
│   └── Client         # MCP 客户端
│
├── beamai_agui/        # AG-UI 协议实现
│   ├── Runtime        # 会话、注册表、事件编排
│   └── HTTP           # 框架无关 HTTP 层与 Cowboy 适配
│
├── beamai_rag/         # RAG 功能
│   ├── Embeddings     # 向量嵌入
│   └── Vector Store   # 向量存储
│
├── beamai_privacy/     # 隐私脱敏
│   ├── Rules          # 规则 / 用户词 / 中文人名
│   ├── llama.cpp      # 模型识别器（HTTP）
│   └── Filter         # around_chat 遮 / 还原 + token 流还原
│
├── beamai_sandbox/     # 命令沙盒
│   ├── bwrap          # Linux bubblewrap
│   ├── Orchestrator   # 审批 → 沙盒 → 拒判 → 重跑
│   └── Tools          # 沙盒版 shell_execute、文件工具路径守卫
│
└── beamai_policy/      # 上层运行策略
    ├── Compaction     # 摘要式上下文压缩
    ├── Tool Output    # 工具结果截断 + 读回
    ├── Admission      # 并发准入 + 限流快照
    ├── Approval       # 审批规则 / 会话缓存 / 拒绝熔断
    └── Guard          # 失败保护与死循环提醒
```

### 依赖关系

```
┌─────────────────────────────────────────────────────┐
│   Agent 实现层 (上游 BeamAI)                         │
│  (beamai_agent)                                     │
└────────────────┬────────────────────────────────────┘
                 │
┌────────────────┴────────────────────────────────────┐
│   服务层 (本项目扩展)                               │
│  (beamai_tools, beamai_rag, beamai_a2a,             │
│   beamai_mcp, beamai_agui, beamai_privacy,          │
│   beamai_sandbox, beamai_policy)                    │
└────────────────┬────────────────────────────────────┘
                 │
┌────────────────┴────────────────────────────────────┐
│   核心层 (来自 BeamAI 外部依赖)                     │
│  (beamai_core, beamai_llm, beamai_agent)            │
│       https://github.com/TTalkPro/beamai            │
└─────────────────────────────────────────────────────┘
```

**依赖说明：**
- 本项目通过 `rebar.config` 依赖 [BeamAI](https://github.com/TTalkPro/beamai) 的 v3.4.1 tag
- 核心功能（ChatClient、LLM、SimpleAgent）由 BeamAI 提供
- 本项目专注于协议支持（A2A、MCP、AG-UI）、工具系统和 RAG 功能

详见 [DEPENDENCIES.md](docs/DEPENDENCIES.md)

## 核心概念

### 1. ChatClient 架构

ChatClient 是 BeamAI 的核心抽象，管理 Tool 的注册与调用：

```erlang
%% 创建 ChatClient 实例
ChatClient = beamai_chat_client:new(),

%% 从 Tool 模块加载工具
ChatClient1 = beamai_chat_client:add_tool_module(ChatClient, beamai_tool_file),

%% 或添加单个工具
Tool = #{
    name => <<"read_file">>,
    description => <<"读取文件内容"/utf8>>,
    parameters => #{
        <<"path">> => #{type => string, required => true}
    },
    handler => fun(#{<<"path">> := Path}, _Ctx) ->
        file:read_file(Path)
    end
},
ChatClient2 = beamai_chat_client:add_tool(ChatClient1, Tool),

%% 调用注册的工具
{ok, Result, _NewCtx} = beamai_tool_executor:invoke(ChatClient2, <<"read_file">>, #{
    <<"path">> => <<"/tmp/test.txt">>
}, beamai_context:new()).
```

### 2. Memory 持久化

使用存储后端实现跨轮会话持久化：

```erlang
%% 创建 Memory（使用 ETS 存储后端）
{ok, _} = beamai_chat_memory_ets:start_link(my_store),
Memory = {store, beamai_chat_memory_ets:handle(my_store)},

%% 相同 conversation_id 的 Agent 会自动载入并写入同一历史
{ok, Agent0} = beamai_agent:new(#{
    llm => LLM,
    memory => Memory,
    conversation_id => <<"my-session">>
}),
{ok, _, Agent1} = beamai_agent:run(Agent0, <<"你好"/utf8>>),

%% 新会话进程/实例指向同一 conversation_id 即可继续
{ok, RestoredAgent} = beamai_agent:new(#{
    llm => LLM,
    memory => Memory,
    conversation_id => <<"my-session">>
}).
```

### 3. Callbacks（回调系统）

监听 Agent 执行过程中的 8 个事件：

```erlang
{ok, Agent0} = beamai_agent:new(#{
    llm => LLM,
    system_prompt => <<"你是助手"/utf8>>,
    callbacks => #{
        on_turn_start => fun(Meta) ->
            io:format("Turn 开始: ~p~n", [maps:get(turn_count, Meta)])
        end,
        on_turn_end => fun(Meta) ->
            io:format("Turn 结束~n")
        end,
        on_turn_error => fun(Reason, Meta) ->
            io:format("Turn 出错: ~p~n", [Reason])
        end,
        on_llm_call => fun(Messages, Meta) ->
            io:format("LLM 调用: ~B 条消息~n", [length(Messages)])
        end,
        on_tool_call => fun(Name, Args) ->
            io:format("工具调用: ~s~n", [Name])
            %% 返回 {interrupt, Reason} 可触发中断
        end,
        on_token => fun(Token, Meta) ->
            io:format("~s", [Token])  %% 流式 token
        end,
        on_interrupt => fun(InterruptState, Meta) ->
            io:format("Agent 中断~n")
        end,
        on_resume => fun(InterruptState, Meta) ->
            io:format("Agent 恢复~n")
        end
    }
}).
```

## 配置

### LLM 配置

LLM 配置使用 `beamai_chat_model:create/2` 创建：

```erlang
%% 方式一：直接创建 LLM 配置
LLM = beamai_chat_model:create(anthropic, #{
    model => <<"glm-4.7">>,
    api_key => list_to_binary(os:getenv("ZHIPU_API_KEY")),
    base_url => <<"https://open.bigmodel.cn/api/anthropic">>,
    max_tokens => 2048
}),

%% 方式二：使用 example_llm_config 辅助模块（从环境变量自动读取配置）
LLM = example_llm_config:anthropic().     %% Zhipu Anthropic 兼容 API（ZHIPU_API_KEY）
LLM = example_llm_config:claude().        %% Anthropic 原生 API（ANTHROPIC_API_KEY）
LLM = example_llm_config:zhipu().         %% Zhipu 原生 API（ZHIPU_API_KEY）
LLM = example_llm_config:openai_glm().    %% Zhipu OpenAI 兼容 API（ZHIPU_API_KEY）
LLM = example_llm_config:deepseek().      %% DeepSeek API（DEEPSEEK_API_KEY）
LLM = example_llm_config:openai().        %% OpenAI API（OPENAI_API_KEY）

%% 方式三：使用 test_zhipu_anthropic 模块（支持 ZHIPU_ANTHROPIC_BASE_URL 环境变量）
LLM = test_zhipu_anthropic:create_llm().  %% 从 ZHIPU_API_KEY + ZHIPU_ANTHROPIC_BASE_URL 构建

%% 配置可在多个 Agent 间复用
{ok, Agent1} = beamai_agent:new(#{llm => LLM, system_prompt => <<"研究助手"/utf8>>}),
{ok, Agent2} = beamai_agent:new(#{llm => LLM, system_prompt => <<"写作助手"/utf8>>}).
```

**环境变量：**

| 环境变量 | 说明 | 必填 |
|----------|------|------|
| `ZHIPU_API_KEY` | 智谱 API Key | 使用智谱相关 Provider 时必填 |
| `ZHIPU_ANTHROPIC_BASE_URL` | Zhipu Anthropic 兼容 API 地址（默认 `https://open.bigmodel.cn/api/anthropic`） | 可选 |
| `ANTHROPIC_API_KEY` | Anthropic 原生 API Key | 使用 Claude 时必填 |
| `DEEPSEEK_API_KEY` | DeepSeek API Key | 使用 DeepSeek 时必填 |
| `OPENAI_API_KEY` | OpenAI API Key | 使用 OpenAI 时必填 |

**支持的 Provider：**

| Provider | 模块 | API 模式 | 说明 |
|----------|------|----------|------|
| `anthropic` | llm_provider_anthropic | Anthropic | Anthropic Claude API |
| `openai` | llm_provider_openai | OpenAI | OpenAI API |
| `openai_responses` | llm_provider_openai_responses | OpenAI Responses | OpenAI Responses API |
| `deepseek` | llm_provider_deepseek | OpenAI 兼容 | DeepSeek API（默认 `deepseek-flash`） |
| `zhipu` | llm_provider_zhipu | OpenAI 兼容 | 智谱 AI (GLM 系列) |
| `dashscope` | llm_provider_dashscope | DashScope 原生 | 阿里云百炼 (通义千问系列) |
| `ollama` | llm_provider_ollama | OpenAI 兼容 | Ollama 本地模型 |
| `xai` | llm_provider_xai | OpenAI 兼容 | xAI (Grok 系列) |
| `moonshot` / `kimi` | llm_provider_moonshot | OpenAI 兼容 | Moonshot (Kimi 系列) |
| `openrouter` | llm_provider_openrouter | OpenAI 兼容 | OpenRouter 网关 |
| `siliconflow` | llm_provider_siliconflow | OpenAI 兼容 | SiliconFlow 托管模型 |
| `mock` | llm_provider_mock | 内置 | 测试用 Mock LLM |

### HTTP 后端配置

BeamAI 使用 Gun 作为唯一 HTTP 后端（支持 HTTP/2）。

```erlang
%% 在 sys.config 中配置（可选）
{beamai_core, [
    {http_backend, beamai_http_gun},
    {http_pool, #{
        max_connections => 100,
        connection_timeout => 30000
    }}
]}.
```

| 特性 | Gun |
|------|-----|
| HTTP/2 | 支持 |
| 连接池 | 内置 beamai_http_pool |
| TLS | 自动使用系统 CA 证书 |
| 适用场景 | 推荐生产环境 |

## 文档

### 核心文档

- **[docs/API_REFERENCE.md](docs/API_REFERENCE.md)** - API 参考文档
- **[docs/MIDDLEWARE.md](docs/MIDDLEWARE.md)** - Middleware 系统文档
- **[docs/CALLBACKS.md](docs/CALLBACKS.md)** - Callback 回调系统文档
- **[docs/ARCHITECTURE.md](docs/ARCHITECTURE.md)** - 架构设计
- **[docs/DEPENDENCIES.md](docs/DEPENDENCIES.md)** - 依赖关系详解

### 模块文档

| 模块 | 说明 | 来源 | 文档 |
|------|------|------|------|
| **beamai_core** | 核心框架：ChatClient、Filter、Memory、HTTP、工具 | BeamAI | [外部文档](https://github.com/TTalkPro/beamai) |
| **beamai_llm** | LLM 客户端：支持 OpenAI、OpenAI Responses、Anthropic、DeepSeek、Zhipu、DashScope、Ollama、xAI、Moonshot/Kimi、OpenRouter、SiliconFlow | BeamAI | [外部文档](https://github.com/TTalkPro/beamai) |
| **beamai_agent** | Agent 实现：ReAct 模式、回调系统、中断/恢复、SubAgent | BeamAI | [外部文档](https://github.com/TTalkPro/beamai) |
| **beamai_tools** | 工具和中间件系统：Tool 模块、Middleware、安全验证 | 本项目 | [README](apps/beamai_tools/README.md) |
| **beamai_a2a** | A2A 1.0 协议：Agent 间通信、服务端/客户端，JSON-RPC 与 HTTP+JSON 两种绑定、SSE 流式、推送、扩展名片与 JWS 签名、可插拔存储、执行器可只回 Message | 本项目 | [README](apps/beamai_a2a/README.md)、[设计](designs/a2a_v1.md)、[存储与只回 Message](designs/a2a_v1_store_message.md) |
| **beamai_mcp** | MCP 协议：Model Context Protocol 实现 | 本项目 | [README](apps/beamai_mcp/README.md) |
| **beamai_agui** | AG-UI Runtime：事件编排、会话、HTTP/SSE、插件 | 本项目 | [README](apps/beamai_agui/README.md) |
| **beamai_rag** | RAG 功能：文档分割、向量嵌入、相似度搜索、重排序、上下文生成 | 本项目 | [README](apps/beamai_rag/README.md) |
| **beamai_privacy** | 隐私脱敏：发给模型前把密钥 / 个人信息换成占位符、回来后还原；22 类内置类型与类型目录、提示词规则、形状替身；llama.cpp 识别器 | 本项目 | [设计](designs/privacy_sandbox.md)、[2.5.0](designs/privacy_catalog_cues.md) |
| **beamai_sandbox** | 命令沙盒：Linux bubblewrap、审批编排、路径守卫、沙盒版 shell 工具 | 本项目 | [设计](designs/privacy_sandbox.md) |
| **beamai_policy** | 上层运行策略：上下文压缩、工具结果截断、并发准入、审批策略、失败保护与死循环提醒 | 本项目 | [README](apps/beamai_policy/README.md)、[设计](designs/clj_agent_borrow.md) |

## 运行示例

```bash
# 编译
rebar3 compile

# 启动 Shell
rebar3 shell

# 在 examples 目录中编译并启动示例 Shell
cd examples
make compile
make shell
```

### 示例文件

| 文件 | 说明 | 需要 LLM |
|------|------|----------|
| `example_llm_config.erl` | LLM 配置辅助模块 | 否 |
| `example_agent.erl` | Agent 基本用法：单轮、多轮、Plugin 和文件工具 | 部分函数需要 |
| `example_agent_scenarios.erl` | Agent 场景：跨轮 Memory 与 Plugin | 部分函数需要 |
| `example_agui_full.erl` | AG-UI 九个场景走查；`run/0` 离线，`live/0` 使用 MiniMax | `run/0` 不需要 |
| `example_agui_scripted.erl` | 脚本化 LLM，让 AG-UI 事件形状离线可验证 | 否 |
| `example_agui_live.erl` | AG-UI 真 LLM、HTTP、SSE 和共享状态联调 | 是 |
| `example_agui_server.erl` | 供 CopilotKit / AG-UI 前端连接的联调服务 | 是 |
| `example_agui_durable.erl` | 暂停态与聊天历史落 DETS，跨 BEAM 重启恢复 | 是 |
| `example_agui_genui.erl` | Open Generative UI 活动插件示例 | 否 |
| `test_anthropic_agent.erl` | Anthropic 兼容 API 的 Agent 集成测试 | 是 |
| `test_zhipu_anthropic.erl` | Zhipu Anthropic 兼容 API 集成测试 | 是 |
| `live_minimax.erl` | MiniMax API、Agent 和工具循环 live 测试 | 是 |
| `live_embedding.erl` | OpenAI 兼容 embedding 服务 live 测试 | 否 |

### 集成测试

使用 `test_zhipu_anthropic` 模块对 Agent 进行端到端测试：

```bash
export ZHIPU_API_KEY=your_key_here
# 可选：自定义 Anthropic 兼容 API 地址
export ZHIPU_ANTHROPIC_BASE_URL=https://open.bigmodel.cn/api/anthropic
rebar3 shell
```

```erlang
%% 运行所有集成测试（5 个测试用例）
test_zhipu_anthropic:run_all().

%% 或单独运行
test_zhipu_anthropic:test_agent_simple().       %% Agent 单轮对话
test_zhipu_anthropic:test_agent_multi_turn().   %% Agent 多轮对话（上下文记忆）
test_zhipu_anthropic:test_agent_with_tools().   %% Agent 工具调用
```

## 项目统计

| 指标 | 数量 |
|------|------|
| **OTP 应用（本项目）** | 8 个 |
| **核心依赖（BeamAI）** | 3 个 |
| **源代码模块（本项目）** | 133 个 |

**本项目应用：**
- beamai_tools
- beamai_a2a
- beamai_mcp
- beamai_agui
- beamai_rag
- beamai_privacy
- beamai_sandbox
- beamai_policy

**核心依赖（来自 BeamAI）：**
- beamai_core
- beamai_llm
- beamai_agent

### 测试运行

```bash
# 运行所有测试
rebar3 eunit

# 运行特定应用的测试
rebar3 eunit --app=beamai_tools

# 运行代码检查
rebar3 dialyzer
```

## 性能

- 基于 Erlang/OTP 轻量级进程
- 并发工具调用
- HTTP 连接池（Gun，支持 HTTP/2）
- ETS 高速存储

## 设计原则

- **简单**: 清晰的 API，易于理解
- **模块化**: 每个模块职责单一
- **可扩展**: Behaviour 设计，易于自定义
- **高性能**: 利用 Erlang 并发特性
- **可观测**: 完善的日志、追踪、监控

## 许可证

Apache-2.0

## 变更记录

版本变更与破坏性 API 说明见 [CHANGELOG.md](CHANGELOG.md)。

## 贡献

欢迎提交 Issue 和 Pull Request！

公共 API 的新增、测试 helper 放置位置和删除说明见
[docs/API_GUIDELINES.md](docs/API_GUIDELINES.md)。
