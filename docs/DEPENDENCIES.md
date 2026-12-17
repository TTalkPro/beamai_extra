# BeamAI Framework Dependencies

[English](DEPENDENCIES_EN.md) | 中文

本文档描述 beamai_extra 当前版本的运行时依赖和应用依赖方向。

## 上游 BeamAI

上游依赖通过 `git_subdir` 引入，`rebar.config` 声明 `{tag, "v3.4.1"}`；
实际构建以提交过的 `rebar.lock` 为准。当前三个上游应用都锁定在：

```text
19d00bf165dc8158b63da3c5d52e447306be5bdb
```

v3.4.0 让 agent 恢复载荷支持显式多模态 `content`，并提供可选的
`beamai_filters:image_retention_filter` 控制看图闭环的历史成本；`beamai_agui` 把这条能力
接到 AG-UI `resume[].payload.content` 与工具结果模态能力声明上。

v3.3.0 内置 `beamai_memory_provider_compaction` 压缩记忆 provider，并把只读种子 provider 规范命名为
`beamai_memory_provider_seed`（旧名 `beamai_agent_seed_memory` 保留为 deprecated 别名）。

v3.2.1 的工具参数强转使用精确十进制解析：integer 不经浮点、不截断，数字串 / JSON 浮点
超出可安全表示范围时拒绝；强转与校验不从输入新建 atom。注意，本仓 MCP adapter 会把
MCP JSON Schema 近似投影成固定 atom 键的参数 DSL，远端属性名 / 枚举值保持 binary；原始
`input_schema` 仍透传且优先做 lenient 校验，未支持 schema 关键字会被省略。

只读校验：

```bash
escript scripts/check_dependency_lock.escript rebar.lock
```

升级上游时必须刷新 `rebar.lock`，并运行根项目与 examples 的编译、xref、dialyzer 和测试。

## 运行时依赖

| 依赖 | 版本 | 用途 |
|------|------|------|
| [gun](https://github.com/ninenines/gun) | 2.7.0 | HTTP/SSE 传输（HTTP/2） |
| [cowboy](https://github.com/ninenines/cowboy) | 2.12.0 | 可选 HTTP 服务端适配 |
| [uuid_erl](https://github.com/okeuday/uuid) | 2.0.6 | UUID 生成 |

传递依赖由 `rebar.lock` 锁定；当前包含 cowlib、quickrand、ranch。

## 测试与插件

| 依赖/插件 | 版本 | 用途 |
|-----------|------|------|
| [meck](https://github.com/eproxus/meck) | 1.2.0 | 测试 mock |
| rebar3_proper | 0.12.1 | 属性测试 |
| rebar3_ex_doc | 0.3.0 | 文档生成 |

examples 测试同样使用 Meck 1.2.0。

## 上游应用依赖

| 应用 | 说明 |
|------|------|
| `beamai_core` | ChatClient、Tool、Filter、Memory、Gun HTTP、协议工具 |
| `beamai_llm` | LLM 配置、provider 适配、output parser |
| `beamai_agent` | SimpleAgent、tool loop、中断/恢复、SubAgent |

依赖方向：`beamai_agent` 和 `beamai_llm` 构建/运行在 `beamai_core` 之上。

## 本项目应用依赖

| 应用 | 必需依赖 | 可选依赖 |
|------|----------|----------|
| `beamai_tools` | `beamai_core`, `beamai_llm` | — |
| `beamai_rag` | `beamai_core` | `beamai_llm`（provider embedding/rerank/generation） |
| `beamai_a2a` | `beamai_core`, `beamai_agent` | `cowboy`（Cowboy HTTP 适配） |
| `beamai_mcp` | `beamai_core` | `cowboy`（server HTTP）, `gun`（HTTP/SSE transport） |
| `beamai_agui` | `beamai_core`, `beamai_agent` | `cowboy`（Cowboy HTTP 适配） |
| `beamai_privacy` | `beamai_core` | —（脱敏内核可脱离 beamai 单独用） |
| `beamai_sandbox` | —（只用 kernel / stdlib） | — |
| `beamai_policy` | `beamai_core` | `beamai_llm`（摘要器调 chat model） |

`optional_applications` 只表示可选运行时功能；构建发布时如需对应模块，应包含可选应用。
