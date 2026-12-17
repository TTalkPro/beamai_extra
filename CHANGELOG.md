# Changelog

## [3.2.1] - 2026-12-17

### Changed

- 上游 BeamAI 依赖升级到 `v3.4.1` tag（commit
  `19d00bf165dc8158b63da3c5d52e447306be5bdb`），`beamai_core` / `beamai_llm` / `beamai_agent`
  同步；`rebar.lock`、`scripts/check_dependency_lock.escript` 与依赖文档随之更新。
  上游 3.4.1 新增多轮 HITL 回归判据 `resume_then_ask_again_test`（续跑仍带中断工具
  specs、再调一次仍走暂停）——本仓 AG-UI runner 的续跑路径核过一遍，`with_agent`
  对新跑与续跑统一挂 `with_frontend_tools`，原实现即正确；补回归判据
  `called_again_after_resume`（第 1、2 轮都调前端工具、都挂起且 kind=frontend-tool）。
- 本仓库各应用版本号与 relx release 版本统一升到 `3.2.1`。

## [3.2.0] - 2026-12-17

### Added

- **AG-UI 前端工具结果可带显式 `content`**（借鉴 clj-agent 1.2.0）：`resume[].payload.content`
  接受 AG-UI `InputContent` 数组，`text` / `image`（data 或 URL source）会被转换成
  beamai 中立部件并交给 agent 恢复路径；`result` 仍是文本结果。`/info` 的
  `capabilities.custom.toolResultModalities` 声明当前支持 `["image"]`；前端工具
  interrupt 的 `responseSchema.properties.content` 同步声明这一可选字段。

### Changed

- 上游 BeamAI 依赖升级到 `v3.4.0` tag（commit
  `13654681b5b82152109376ec353ff754395fd464`），`beamai_core` / `beamai_llm` / `beamai_agent`
  同步；`rebar.lock`、`scripts/check_dependency_lock.escript` 与依赖文档随之更新。上游恢复载荷
  支持显式多模态 `content`，并新增可选 `beamai_filters:image_retention_filter`。
- 本仓库各应用版本号与 relx release 版本统一升到 `3.2.0`。

## [3.1.0] - 2026-12-16

上游依赖升到 beamai v3.3.0（内置 compaction memory provider，种子 provider 改名）。

### Changed

- 本仓库各应用版本号与 relx release 版本统一升到 `3.1.0`。
- 上游 BeamAI 依赖升级到 `v3.3.0` tag（commit `203c85d4af3f51cdaed86bade1c492dc9376d9c8`），`beamai_core` /
  `beamai_llm` / `beamai_agent` 同步。上游新增内置压缩记忆 provider
  `beamai_memory_provider_compaction`（Agent memory 可用 `{compaction, Opts}` 或 `{compaction, Threshold}`），
  并把只读种子 provider 规范命名为 `beamai_memory_provider_seed`；旧模块 `beamai_agent_seed_memory`
  保留为 deprecated 别名。窗口裁剪和委派 fork 现在会护住最后一条用户消息。

### Fixed

- MCP subscriptions HTTP 测试不再假设收到 SSE 首帧时已经完成 registry 注册；改为等待订阅计数，
  消除全量 EUnit 下的时序竞态。
- `beamai_mcp_client` 在 connecting 状态补上兜底 info 子句：传输层的超时 / 连接失败通知
  （如 `{beamai_mcp_http, Pid, Ref, timeout}`）不再让客户端 function_clause 崩溃，
  连接改由 init_timeout 正常收尾。

## [3.0.0] - 2026-12-15

上游依赖升到 beamai v3.2.1，同步其工具 schema 强转修复；上游 v3.1.0 / v3.2.0 起的
注册期工具名校验（不合 `^[a-zA-Z0-9_-]{1,64}$` 抛 `error({invalid_tool_name, Name, 建议名})`）
也已由本仓 MCP adapter 清洗外来工具名来适配。

### Changed

- 本仓库各应用版本号与 relx release 版本统一升到 `3.0.0`。
- 上游 BeamAI 依赖升级到 `v3.2.1` tag（commit `ef6b12f701ab5a62ae8e186eaa1966e6b0ece0e3`），`beamai_core` /
  `beamai_llm` / `beamai_agent` 同步；`rebar.lock`、`scripts/check_dependency_lock.escript` 与依赖文档随之更新。
  v3.2.0：注册期工具名校验（`beamai_tool_registry:add/2` 遇非法名抛 `error({invalid_tool_name, Name, Suggested})`，
  `beamai_chat_client:add_tool/2` / `add_tools/2` / `add_tool_module/2` 同一路径）。
  v3.2.1：数字串按精确十进制解析（integer 不经浮点、不截断，`"1e3"` 可用于数字字段，
  超过 ±2^53 的 JSON 浮点整数拒绝），并且强转 / 校验不从输入新建 atom。

  上游 v3.1.0 还引入 provider 感知的 strict（工具 `strict` / provider `strict_tools`，适配器按 provider 选
  `openai_strict` / `anthropic_strict`）、嵌套可选参数给 null 视同没给、工具名校验、`input_examples` /
  `wire_extra`（beamai designs/tool_schema_wire.md）。

### Fixed

- **不再从外部输入新建 atom**（外部反馈，见 beamai feedbacks/2026-12-14-coercion-atoms-and-integer-forms.md）：
  `beamai_mcp_param_headers` 的 `direct_value/2` 用 `binary_to_atom/2` 取带 `x-mcp-header` 注解的属性——作为 MCP 客户端时这些属性名
  来自远端 server 的 `tools/list`，server 每换一批名字 atom 表就涨一批（atom 不回收；旧代码 2000 次调用漏 4000 个）。改为先 binary 键、
  再**已存在的** atom 键；同样改了 `value_key/2`、`beamai_mcp_client` 的 trace context 取值、`beamai_policy_tool_output` 的参数取值
  （这三处键是字面量，有界，一并改掉）。回归测试 `beamai_mcp_param_header_tests:no_atom_growth_from_remote_schema_test`（变异验证过）。

  **MCP adapter 的 schema 投影会生成 BeamAI 参数 DSL 的固定 atom 键与有限类型 atom**
  （`type` / `required` / `description` / `items` / `properties` 等），但远端属性名、枚举值
  保持 binary，不从外部输入新建 atom。注意这是近似投影：未支持的 JSON Schema 关键字会被
  省略；原始 `input_schema` 仍原样透传，并在上游执行路径优先生效（lenient 校验）。不要把
  该投影当作完整 schema 或安全边界。

- `beamai_mcp_adapter`：MCP 工具名清洗成 provider 认的工具名（`^[a-zA-Z0-9_-]{1,64}$`，OpenAI 与 Anthropic 的交集；
  原来 `a.b/c` 这类名字原样发出去会被 provider 400）：非法字符 → `_`，超 64 截断 + 6 位哈希，`mcp_tools_to_beamai_tools/1`
  同一批撞名的再加哈希；原名记在 `metadata => #{mcp_name => 原名}`，handler 调 server 仍用原名。清洗规则直接用 beamai 3.1 的
  `beamai_tool:sanitize_name/1`（beamai designs/tool_schema_wire.md §4），撞名加哈希在本仓做。
  这样接入 MCP 工具时不再撞上 beamai 3.2.0 的注册期报错。

## [2.10.0] - 2026-12-14

借鉴 clj-agent 0.7～1.0，设计见 [designs/clj_agent_borrow.md](designs/clj_agent_borrow.md)，
清单见 [tasks/clj_agent_borrow.md](tasks/clj_agent_borrow.md)。上游依赖升到 beamai v3.0.0（工具参数 schema 统一，参数校验缺省开）。

### Added

- 新应用 `beamai_policy`：`beamai_policy_compaction`（摘要式压缩，缺省不改写记忆）、`beamai_policy_tool_output`
  （超长工具输出截断 + 全文另存 + `read_tool_output`）、`beamai_policy_admission`（并发准入 + 限流头快照）、
  `beamai_policy_approval`（规则 / 会话缓存 / 超时 / 拒绝熔断）、`beamai_policy_tool_guard`（两本账）、
  `beamai_policy_dead_loop`、可插拔 KV `beamai_policy_kv`。
- `beamai_mcp`：广播 hub（legacy 会话也收 list_changed / updated）、推送流心跳 `heartbeat_ms` 与优雅收尾、
  legacy GET 推送流、自动 `listChanged`（`push`）、`beamai_mcp_origin` + `origin_allowed`、`{call_tool_result, Map}`、
  `on_tool_error`、client `client_capabilities` / `extensions` / `trace_context`、-32021 能力闸、扩展方法 `methods`
  + `method_error/2,3` + client `request/3,4`、`completion/complete`、elicitation / sampling / roots 构造器、
  显示字段（`with_display/2`）、client 响应缓存（`response_cache`、`cache_max_entries`）、`Mcp-Param-*` 镜像、
  registry server 池冷却（`register_server/2,3`、`call_server_tool/3,4`、`server_status/1` 等）。
- `beamai_mcp` Skills 扩展（SEP-2640）补全：server 选项 `skills`（定义 list 或零参函数）/ `skills_options`，与 `skills_dir`
  并用（没有 `skills.json` 时自动发现含 `SKILL.md` 的子目录，附属文件一并发）；自动声明扩展（`directoryRead`）与
  `resources`；新方法 `skills/get`、`resources/directory/read`，skill 文件进 `resources/list`；SEP-2640 清单项
  `{uri, frontmatter, resources}`；legacy 会话按 initialize 的声明也能用。新模块 `beamai_mcp_frontmatter`（YAML 子集）；
  `beamai_mcp_skills` 新增规范化 / 结果 / 宿主侧校验函数。client 新增 `skills_extension/1`、`list_skills/1`、`get_skill/2`、
  `read_skill_file/3`、`load_skill/2,3`、`read_resource_directory/2`、`get_client_capabilities/1`：核对 digest / size、
  frontmatter 逐字段相等、清单外文件本地拒、上限 512 文件 / 16 MiB、`dynamic` 需显式同意。
- `beamai_a2a`：`beamai_a2a_pause` 与 `default_executor/2`（`pause_store` / `decision` / `pause_text`），审批挂起按
  task 存取、跨进程续跑（approval / confirmation / env_retry）。

### Changed

- 本仓库各应用版本号与 relx release 版本统一升到 `2.10.0`（新增应用 `beamai_policy`）。
- 上游 BeamAI 依赖升级到 `v3.0.0` tag（commit `9bbb3d03355844e840384606f426d91170b8521f`），`beamai_core` /
  `beamai_llm` / `beamai_agent` 同步；`rebar.lock`、`scripts/check_dependency_lock.escript` 与依赖文档随之更新。
  v3.0.0 起工具参数校验缺省开（handler 收到强转后的值，缺参 / 类型错时不调用 handler、错误回模型自纠）。
- `beamai_policy_compaction:default_overflow/1` 先认 beamai 3.0 的 `context_overflow` 错误类型。
- MCP 工具转成 beamai 工具时原样带 `input_schema`：模型看到完整的 inputSchema，调用前放行优先地校验。
- ⚠️ A2A 缺省执行器遇中断回 `TASK_STATE_INPUT_REQUIRED`（原来 FAILED + `{agent_interrupted, Type}`）；
  `pause_store => none` 恢复旧行为。
- AG-UI：run 已发终态事件、进程未退出时 `stop_run` 回 `false`。
- `add_capability` 把 `list_changed` 映射成 `listChanged`，值为 `false` 的子能力不再发出；server 读 `resource_templates` 选项。
- MCP Skills：`skills_page_size` 改为 `skills/list` 的分页大小（原来是目录上限，超了 server 起不来）；没有 frontmatter 的旧
  `SKILL.md` 照发但记 warning（按规范核对的客户端会拒绝加载）；modern 下读不存在的 `skill://` 资源回 -32602（原 -32002）。

### Fixed

- AG-UI 终态事件先于会话状态发出：订阅者收到 RUN_FINISHED 立刻起下一轮会被判 busy / 读到 running。
- MCP adapter 有损转换读错 map，嵌套对象的 properties 一律丢失。
- MCP client：gun 2.x 的 5 元 `gun_down` 让 client 崩溃；4xx 且正文是 JSON-RPC 错误（如 -32020）时整个 client 断开。
- MCP server：legacy 会话里工具返回 task 时对 `legacy` 做 `maps:get` 崩溃（现在按 initialize 声明的扩展过 -32021 闸）。

## [2.9.0] - 2026-12-07

### Changed

- 上游 BeamAI 依赖升级到 `v2.2.1` tag（commit `7cd2455c165918ce3e15aae6213f8441c6b61189`），
  `beamai_core` / `beamai_llm` / `beamai_agent` 三个应用同步；`rebar.lock`、
  `scripts/check_dependency_lock.escript` 与依赖文档随之更新。v2.2.1 修了上游拒绝语等中文缺 `/utf8`
  的乱码：AG-UI 被拒调用的 `TOOL_CALL_RESULT` 与模型收到的工具结果现在是同一段文字
  （`beamai_agui_confirmation_tests` 加了两侧一致的断言）。
- 本仓库各应用版本号与 relx release 版本统一升到 `2.9.0`。
- **随上游继承的新缺省**：agent 的工具调用限额缺省开启 —— `max_tool_calls` 150、
  `max_tool_calls_per_tool` 40，`tool_call_limit_mode` 缺省 `tell_model`（超限的调用不执行，
  合成"已达上限"结果交给模型，run 继续，**不再**返回 `{error, {max_tool_calls, _}}`；要旧的
  报错行为请显式配 `tool_call_limit_mode => error`，要不设限请配 `infinity`）。拒答不再被
  校验 filter 重试；Anthropic 不认识的内容块以 `#{type := unknown, raw := map()}` 留在
  `content_blocks` 里并原样回放。`middleware_call_limit` 模块说明、
  `docs/MIDDLEWARE(_EN).md`、`docs/API_REFERENCE(_EN).md` 已按此更新（中间件文档里早已删除的
  `max_tool_calls` / `max_tool_calls_per_turn` 一并去掉）。
- **AG-UI 确认暂停**（`beamai_agui`）：上游 2.2.0 新增的 `confirmation` 中断（工具标了
  `requires_confirmation` 或命中 agent 的 `confirmation` 配置，整批停下）现在按**每个待确认
  调用一条** interrupt 发进 `RUN_FINISHED.outcome.interrupts[]`（`id` = tool-call id，
  `metadata.interruptType = "confirmation"`，带工具名与参数）；续跑把 `resume[]` 逐条翻成
  决策 map，走 `beamai_agent:stream_resume(Agent, confirm, #{decisions => ...})`。批准可带
  `payload.args` 换参数，拒绝的 `payload.message` 作为理由；被拒调用的 `TOOL_CALL_RESULT`
  由 runtime 补发。少答一条回 `RUN_ERROR`（`code: "missing_decisions"`，消息列出缺的
  interrupt id），某条既非批准也非拒绝回 `code: "invalid_decisions"`，两种都不执行任何调用、
  暂停保留。一条不带 id 的整批 `approved` / `rejected` 照旧可用。单个调用的暂停（审批 /
  前端工具 / ask-user）行为不变。新增 `beamai_agui_thread:confirmation_calls/1`、
  `beamai_agui_types:confirmation_resume/2`、`beamai_agui_emitter:run_error/3`；
  `beamai_agui_session:status/1` 的 `awaiting` 在确认暂停时另带 `pending_tool_calls`。
  格式见 `apps/beamai_agui/README.md`「确认暂停」。
- **AG-UI 用量**：`RUN_FINISHED.usage` 改报整个 run 的累计（上游 `total_usage`），老上游没有
  时退回 `usage`（只是最后一次 LLM 调用）。

### Fixed

- `beamai_a2a` 缺省执行器遇到 `beamai_agent:run/2` 返回 `{interrupt, Info, Agent}` 时不再
  case_clause 崩溃，改为 `{error, {agent_interrupted, InterruptType}}`（任务 `FAILED`）。
  缺省执行器无状态、续不了跑，故意不伪装成 `INPUT_REQUIRED`；需要人在回路的 agent 请写自定义
  执行器（见 `apps/beamai_a2a/README(_EN).md`）。
- `beamai_privacy_filter`：补测试确认 `type := unknown` 的内容块在请求侧与响应侧都原样通过。

## [2.8.0] - 2026-12-04

### Changed

- 上游 BeamAI 依赖升级到 `v2.1.0` tag（commit `cec929539bc67923d1da3006670c68104244d94e`），
  `beamai_core` / `beamai_llm` / `beamai_agent` 三个应用同步；`rebar.lock`、
  `scripts/check_dependency_lock.escript` 与依赖文档随之更新。
- 本仓库各应用版本号与 relx release 版本统一升到 `2.8.0`。

## [2.7.0] - 2026-12-03

接 [2.6.0](designs/a2a_v1.md) 的 A2A 1.0 重写，本版给 `beamai_a2a` 补上**存储接口**
与**只回 Message** 两件事（设计见
[designs/a2a_v1_store_message.md](designs/a2a_v1_store_message.md)）。

### Added

- **存储接口** `beamai_a2a_store`（behaviour）与缺省内存实现 `beamai_a2a_store_memory`
  （可选 `ttl`、`max_tasks`）：任务与推送配置都经它读写；server 选项 `store`。
  任务进程每次变化整条写穿；终态 / 空闲的进程会退休（`task_retention` 缺省 60 s、
  `task_idle_timeout` 缺省 5 min），之后按记录重建；停在 SUBMITTED / WORKING 的孤儿记录
  重建时置 FAILED。设计见 [designs/a2a_v1_store_message.md](designs/a2a_v1_store_message.md)。
- **只回 Message**：执行器返回 `{message, Content}` 时 `SendMessage` 结果为
  `{"message": ...}`（流式为单个 message 事件），不留任务。新任务在阻塞 / 流式下以临时任务
  起跑，首个对外可见动作才提交。

### Changed

- 缺 `A2A-Version` 头或空值按 1.0 处理；删除 `default_version` 选项。明确写了不支持的版本
  仍返回 VersionNotSupported。
- `beamai_a2a_push` 只负责投递（配置在存储里，由任务进程缓存后交给它）；
  `beamai_a2a_server` 只记活着的任务进程，新增 `lookup/3`、`activate/3`。
- `task_retention` 缺省由 `infinity` 改为 60 s（只影响进程驻留，记录仍在存储）。

## [2.6.0] - 2026-12-03

本版把 `beamai_a2a` 整体重写为 **A2A 1.0.0** 实现（设计见
[designs/a2a_v1.md](designs/a2a_v1.md)，任务清单见 [tasks/a2a_v1.md](tasks/a2a_v1.md)）。

### Added

- **1.0 数据模型**：Task / Message / Part（`text`、`raw`、`url`、`data` 四选一）/ Artifact，
  枚举 `TASK_STATE_*`、`ROLE_*`，ISO 8601 UTC 毫秒时间戳；`beamai_a2a_convert`
  负责 proto JSON 编解码与字段校验。
- **11 个操作**（`beamai_a2a_handler`，绑定无关）：`SendMessage`、`SendStreamingMessage`、
  `GetTask`、`ListTasks`（筛选 + 游标分页）、`CancelTask`、`SubscribeToTask`、
  推送配置的增删查列、`GetExtendedAgentCard`。
- **两种绑定**：JSON-RPC 2.0（PascalCase 方法名）与 HTTP+JSON（REST，
  `application/a2a+json`）；新增 `beamai_a2a_rest` 做路径与方法路由。
- **SSE 流式**：`SendStreamingMessage` 与 `SubscribeToTask` 输出 `StreamResponse`
  （`task` / `message` / `statusUpdate` / `artifactUpdate`），流关闭即结束，无 `final` 字段。
- **任务中断续接**：状态机含 `INPUT_REQUIRED` / `AUTH_REQUIRED`，支持多轮继续。
- **推送通知**：每任务可挂多份配置，投递 `StreamResponse`，带认证头与 token、
  失败重试、SSRF 闸。
- **名片 1.0**：`/.well-known/agent-card.json`、`supportedInterfaces`、扩展名片、
  ETag / 304；新增 `beamai_a2a_card_sign`（JCS 规范化 + JWS，支持 ES256 / RS256 / EdDSA）。
- **版本与扩展协商**：`A2A-Version`、`A2A-Extensions`（含必需扩展）。
- **多租户与调用者隔离**：任务按认证主体 + `tenant` 划分，越权访问一律 TaskNotFound。
- **错误表**（新增 `beamai_a2a_errors`）：-32001～-32009 + `google.rpc.ErrorInfo`；
  REST 错误体为 `google.rpc.Status`。
- **执行器契约**（新增 `beamai_a2a_executor`）：`fun` 或 `{M, A}`，缺省走 `beamai_agent`。
- **客户端**：`beamai_a2a_client` 支持两种绑定、接口选择、SSE 流式与全部 11 个操作。
- **测试**：协议单测 `beamai_a2a_protocol_tests`、真 Cowboy 端到端
  `beamai_a2a_e2e_tests`、名片签名 `beamai_a2a_card_sign_tests`。

### Changed

- Cowboy 适配器不再「每请求新起一个 server」，任务跨请求可查；`routes/2` 挂到常驻 server。
- `beamai_a2a_http_handler` 框架无关化：入参 `#{method, path, query, headers, body}`，
  返回 `{reply, ...}` 或 `{stream, ...}` + `next_chunk/1`。
- `beamai_a2a_server` 变为注册表（按名字查找 / 注册），`beamai_a2a_task` 为每任务一进程。
- 同步中文与英文 README 到 A2A 1.0 的用法与限制。

### Removed

- **Breaking**：A2A 0.2/0.3 线协议写法（小写方法名 `message/send`、`kind` 判别、
  小写状态串、`/.well-known/agent.json`）全部移除，不提供兼容层。
- gRPC 绑定、任务持久化不在本次范围内。

## [2.5.0] - 2026-12-01

本版聚焦 beamai_privacy 的类型目录与提示词规则（设计见
designs/privacy_catalog_cues.md，供 LiteGate 的脱敏中心使用）。

### Added

- **类型目录** `beamai_privacy_rules:catalog/0`：22 个内置类型的代码、分组（secret / pii / network）、
  开关分组、缺省、中英文显示名与说明、样例、识别方式（rule / cue / heuristic / model）。
  规则与目录由同一张表生成；每个样例都必须被认成该类型（单测）。
- **六类新内置类型**：
  - SSN（美国社会安全号，排除无效号段）
  - SERIAL（「序列号 / S/N / Serial」后的值）
  - HOME_USER（主目录里的用户名，缺省关）
  - USER_HOST（命令行里的「用户@主机」，缺省关）
  - BUCKET（云存储桶名，缺省关）
  - CRYPTO（WIF / 扩展私钥 / BIP-39 助记词 / 以太坊私钥，都要过校验）
- 开关映射多认一个分组键 `network`（只管新增的网络类类型；MAC、IP 为兼容仍归 pii）。
- **提示词规则**：用户规则可写 `#{cues, value, min, max, kind}`，认「提示词 + 分隔 + 值」、只遮值；
  值形状 digits / alnum / word / until_punct / {regex, P}。
- 正则规则可用 `group` 只遮某一组。
- `beamai_privacy_words:compile/2`（`max_rules` 至多 2048）。脱敏器 `beamai_privacy:new/1` 的 `max_rules` 选项透传给它。
- **形状替身** `beamai_privacy_shape:fake/3`：同格式、确定性的假值（保留前缀、长度、字符类别；
  有校验的格式故意不通过），给「保留密钥格式」用。
- 校验函数：`base58_decode/1`、`base58check/1`、`wif/1`、`xprv/1`、`bip39/1`、`bip39_index/1`。
  BIP-39 英文词表放在 `priv/bip39_english.txt`（2048 词，2-clause BSD）。

### Compatibility

- 现有类型的代码、缺省、开关分组不变；`builtin/0` 的每条规则多了 `default` 字段，可能还有 `find`（自定义查找函数）。

## [2.4.1] - 2026-12-01

### Added

- `beamai_privacy_llama:detect/3` 的第三个参数可以是选项 map：
  `#{deadline_ms => 毫秒 | default, on_timeout => empty | error}`。`on_timeout => error`
  时到点还有没读完的段 ⇒ `{error, {timeout, 段数}}`，调用方能区分「超时」与「确实没有」
  （LiteGate 据此实现「超时按规则放行 / 拦下请求」的开关）。缺省 `empty` 与旧行为相同；
  没读完的段照样在后台续读、进缓存。

## [2.4.0] - 2026-12-01

### Added

- `beamai_privacy_llama` 支持并发识别（`concurrency` 选项，与 llama-server 的
  `-np` 槽数对齐），一次最多并行 `concurrency` 段文本。
- `beamai_privacy_llama:detect/3` 支持按次指定时限（`default` = 启动时的
  `deadline_ms`），宿主的时限可热改。
- `beamai_privacy_llama` 导出 `chat_body/2` 与 `chat_content/1`，宿主可用自己的
  HTTP 客户端发请求、再交给本模块解码回复。

### Changed

- 同步中文与英文 README 到当前 7 个 OTP 应用：补充 `beamai_agui` 文档入口、
  `beamai_privacy` / `beamai_sandbox` 安全扩展说明，以及 MCP modern era 默认
  行为。
- 修正示例清单：移除上游已删除的 DeepAgent 示例和集成用例，补齐实际存在的
  Agent 与 AG-UI 示例及其运行要求。
- 修正本地源码模块统计，并补充英文 README 中缺失的隐私脱敏 / 命令沙盒应用
  结构与依赖关系。
- `beamai_core` 在 `beamai_privacy` 中改为可选依赖：只用脱敏内核的宿主（如
  LiteGate）不再被迫引入。

## [2.3.0] - 2026-12-01

### Added

- 新增 `beamai_privacy`：发给模型前把密钥 / 个人信息换成占位符、回来后还原。
  内置识别规则与校验位（Luhn、身份证、IBAN、日期）、用户词 / 用户规则 / 从不脱敏、
  中文人名启发式；占位符为 `{{KIND_xxxxxxxx}}`，由 HMAC-SHA256 派生，钥匙跨重启
  稳定，历史消息每轮重遮字节不变。
- `beamai_privacy_llama`：经 llama.cpp 服务（OpenAI 兼容端点）做模型识别，JSON
  Schema 语法约束、分块、误报过滤、单槽排队、SHA-256 缓存、时限后台续读；服务
  不可用即拦（`detector_failed`）。
- `beamai_privacy_filter`：接入 `beamai_filter` 的 `around_chat` 与
  `token_transform` 两个扩展点——请求侧遮蔽（消息文本、工具调用参数、工具结果）、
  响应侧还原、token 流流式还原；按位置豁免 id、工具名、图片 / 音频部件等。
- `beamai_privacy_restore`：容错还原（括号变形、`{{ X }}` 带空格、大小写、URL /
  HTML / JSON 转义）与流式扣留（手写 partial 状态机）。
- 新增 `beamai_sandbox`：Linux bubblewrap 命令沙盒。词法路径与 git 风格 glob、
  条目式文件系统 / 网络策略、可写根与受保护名、bwrap 参数生成与探测、执行
  （stdin EOF、合流输出、超时杀进程树）。
- `beamai_sandbox_approval` 与 `beamai_sandbox_orchestrator`：审批策略 / 要求 /
  会话缓存 / 拒判，编排流程为审批 → 选沙盒 → 尝试 → 拒判 → 再审批 → 裸跑重跑
  （有 deny 条目时永不裸跑）。
- `beamai_sandbox_path_policy` 与 `beamai_sandbox_tool`：进程内路径守卫（与子进程
  沙盒同一份策略）、沙盒版 `shell_execute`、给文件工具包路径守卫。
- 设计与任务文档：`designs/privacy_sandbox.md`、`tasks/privacy_sandbox.md`。

## [2.2.0] - 2026-11-29

### Added

- 升级 MCP 运行时到 `2026-07-28` modern era，并默认启用最新协议行为；
  legacy `2025-11-25` 通过 `protocol_mode => legacy` 显式保留。
- 新增无 initialize/session 的 per-request 协议核心、`server/discover`、
  标准 modern HTTP 头与无状态 Streamable HTTP。
- 新增 MRTR request state、`subscriptions/listen` SSE 订阅、可缓存结果、
  确定性列表，以及 tasks / skills 扩展协商。
- 新增 SEP-2243 `Mcp-Param-*` 工具参数头 schema 扫描、编解码与校验。
- 新增请求级 `_meta.io.modelcontextprotocol/logLevel` 解析与日志过滤器，
  并透传到 tool / MRTR handler 上下文。

### Fixed

- `Mcp-Param-*` 缺失、不匹配或编码非法时返回 `HTTP 400` 和 JSON-RPC `-32020`；
  工具参数头 schema 非法时返回 `-32602`。
- 订阅连接终止时同步执行确定性清理；legacy HTTP 回归套件显式选择 legacy，
  不受 modern-first 默认行为影响。

## [2.1.1] - 2026-10-27

### Fixed

- MCP streamable-HTTP 传输在 `recv(0, _)` 非阻塞轮询超时时会丢掉本轮已经收到
  的响应体分块，分多块到达的大响应（下游实测约 40 KB 的 `tools/call`）永远拼不
  完整，调用方干等到超时。传输层 `recv/2` 契约新增 `{wait, NewState}`：本轮没有
  完整消息但 state 已推进（body 片段、半个 SSE 事件、半行 stdio、响应头里的
  session_id）时交回新 state，`beamai_mcp_client` 的两处轮询都保存后继续。
  Stdio 与 SSE 传输的同类丢数据路径一并修正。
- HTTP 传输按 `stream_ref` 过滤 gun 事件：不属于当前请求的迟到事件（上一个请求
  被取消后的响应、`initialized` 通知的 HTTP 确认）被丢弃，不再冒充当前请求的回复。
- `initialized` 通知的传输 state 不再被丢弃：握手进入 connected 时带上排空确认
  后的 state，避免下一个请求读到通知的 HTTP 确认。

## [2.1.0] - 2026-10-26

### Added

- `beamai_mcp_client:await_connected/1,2`：保持 `start_link/1` 异步语义的同时，
  显式等待 initialize 完成并直接拿到连接/握手失败原因。
- `beamai_mcp_transport` 新增可选 `set_protocol_version/2` 回调；HTTP 传输在
  initialize 协商后为后续请求携带 `mcp-protocol-version`。

### Fixed

- MCP client 保留连接、initialize 和传输读取失败的原始原因；disconnected 后的调用
  返回 `{error, {not_connected, Reason}}`，不再把具体错误降级成日志。
- `connected` 下传输读取失败时，先回复所有 pending 调用方
  `{error, {connection_failed, Reason}}`，再降级到 disconnected，避免调用方等满超时。
- Streamable HTTP 非 2xx 响应在 `max_body` 保护下读取 body，错误返回
  `{http_error, Status, Body}`；超过上限仍立即返回 `response_too_large`。
- Gun owner 在嵌套等待中响应调用方退出和 close 请求，被取消的调用不再占住连接
  直到响应或请求超时。

## [2.0.1] - 2026-10-23

### Fixed

- MCP streamable HTTP 传输改用专用 Gun owner 转发连接事件；`recv(0)` 不再取消在途请求，
  并按请求级截止时间管理超时，修复远端 MCP initialize 阶段崩溃/无法连接。
- HTTP 与 SSE Gun 传输支持 `tls_opts`；未配置 HTTPS TLS 时显式启用系统 CA、`verify_peer`、
  SNI 与 HTTPS hostname 校验，并启用 HTTP/2 协商。
- 消费 Streamable HTTP 通知的 HTTP 确认，避免下一个请求与通知响应竞争；JSON-RPC 请求
  在无参数时省略可选 `params`，兼容严格校验的远端 MCP 服务器。
- Streamable HTTP 响应增加 `max_body` 上限，并兼容远端常见的 CRLF SSE 帧。
- `beamai_mcp_adapter` 将 MCP JSON Schema 转为 beamai 参数 DSL，handler 统一返回
  `{ok, Text}` / `{error, Message}`，可直接通过 `beamai_tool` schema 与 executor。

## [2.0.0] - 2026-10-19

### Changed

- 上游 BeamAI 依赖锁定到 `v2.0.0` tag（commit `08aa844a11791fabc20ff2dab19ea82a71343881`）。
- `beamai_extra` 及全部本地 OTP 应用版本统一升级到 `2.0.0`。
- 跟随上游依赖调整：Gun 升级到 `2.7.0`（Cowlib `2.21.0`），Meck 升级到 `1.2.0`，
  并固定 `rebar3_proper` 和 `rebar3_ex_doc` 插件版本。
- 文档改用 v2.0.0 的 SimpleAgent Memory API 和 11 个内置 LLM provider，
  移除已从上游删除的 Process / DeepAgent 示例与说明。
