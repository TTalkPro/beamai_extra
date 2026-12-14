# 借鉴 clj-agent 0.7～1.0（MCP 0.8/0.10 补齐、AG-UI 收场次序、A2A 跨进程续跑、上层策略）

> 任务清单：[`tasks/clj_agent_borrow.md`](../tasks/clj_agent_borrow.md)
> 创建日期：2026-12-14
> 同轮上游：beamai [`designs/tool_schema_unify.md`](https://github.com/TTalkPro/beamai/blob/main/designs/tool_schema_unify.md)
> （工具参数 schema 统一 + provider 层借鉴）

## 1. 背景与分层

clj-agent 从 0.7 到 1.0 新增了工具参数 schema 统一、MCP 第二轮（Skills / 扩展方法 / completion / 推送）、
AG-UI 与 A2A 的若干修复，以及 0.4 借鉴 Keelson 时加的一批上层策略（压缩、工具守卫、审批策略、准入）。
按分层原则（beamai 只做底层：模型调用、工具循环、filter 链、记忆挂点）：

- 工具 schema、provider 可靠性、`tool_availability_filter` → **beamai**（上游，同轮完成）；
- MCP / AG-UI / A2A 协议层、会话与策略类 → **本仓库**。

0.7 的 MCP 核心（modern 信封、server/discover、MRTR、subscriptions、cache hints、`MCP-*` 头）在 2.2.0 已有，本轮不重做。

## 2. 差距表与决定

| # | clj-agent | 本仓库现状 | 决定 |
|---|---|---|---|
| 1 | 工具 schema 统一：MCP 工具走外来 schema 的放行优先校验 | MCP adapter 把 inputSchema **有损**转成参数声明；且读错 map，**嵌套 properties 全丢** | **做**：adapter 原样给 `input_schema`（beamai 新键：原样上 wire、lenient 校验），保留修好的有损 `parameters` 给旧 beamai |
| 2 | AG-UI 先落状态再发终态事件（0.8 修复） | **同一个 bug**：RUN_FINISHED 发给订阅者时 `run` 仍在，清理在之后的 `'EXIT'` | **做**（§3） |
| 3 | AG-UI `start-run!` 立刻返回 | `launch/4` 本就 `spawn_link` 后回 `{started, …}` | 不适用 |
| 4 | A2A 审批挂起存 PauseStore、跨进程续跑（含 env-retry） | 执行器遇中断回 `{error, {agent_interrupted, _}}` | **做**（§4） |
| 5 | 推送：心跳、广播 hub（含 legacy）、legacy GET 推送流、自动 `listChanged` | 只推 modern 监听者；无心跳；GET 405 | **做** |
| 6 | `origin-loopback` | 不查 Origin，CORS `*` | **做**，opt-in（缺省不变，见 §6） |
| 7 | `call-tool-result` 原样回、`:on-tool-error` | 任何 map 都被包成一条 content | **做** |
| 8 | client 声明 capabilities / extensions、-32021 能力闸、扩展方法、completion、URL elicitation、显示字段、trace context | 都没有（clientCapabilities 恒空） | **做** |
| 9 | client 响应缓存、`Mcp-Param-*` 镜像、server 池冷却 | 无 | **做**；顺修 gun 2.x 5 元 `gun_down` 崩溃、4xx JSON-RPC 错误断开整个 client |
| 10 | Skills SEP-2640 补全（skills/get、directory/read、client 校验加载） | 只有 skills/list + skill:// 读 | **做**（§5 Skills） |
| 11 | stdio server 推送 | stdio 只有 client | 不做（本轮范围外） |
| 12 | 摘要式压缩（CompactionStore + write-back） | 只有滑动窗口 | **做**（新 app `beamai_policy`） |
| 13 | 工具输出截断 + 全文另存 | `max_result_bytes` 超限即报错 | **做** |
| 14 | 并发准入 + 限流头快照 | 无 | **做** |
| 15 | 通用审批策略（规则 / 会话缓存 / 超时 / 熔断） | 只在 sandbox 里有 `approve_for_session` | **做** |
| 16 | 工具守卫两本账 + 死循环提醒 | 无 | **做** |

## 3. AG-UI：终态事件前先落状态

`beamai_agui_session` 新增状态槽 `draining => #{Pid => Run}`。`publish/3` 先 `track/3` 再扇出；
跟踪到当前 run 的终态事件时 `settle_run/1`：清 `run`、挪进 `draining`、从 pause store 重载 `awaiting`、
有排队的 supersede 启动则立刻起。之后同一 pid 的 `'EXIT'` 只从 `draining` 删掉，不再补终态事件；
崩溃 / 被杀（没有终态事件）仍由 `finish_run/2` 补合成终态事件，也走同一个 settle。

行为细节：run 已发终态事件、进程还没退出时 `stop_run` 回 `false`（原来会 kill）。

## 4. A2A：审批挂起跨进程续跑

新模块 `beamai_a2a_pause`：`task_handle/2` 把 pause store 句柄包成按 `a2a-task:<taskId>` 存取 / 认领快照
（`conversation_id` 仍只管对话历史，认领仍原子）；`decision/1` 解析后续消息（data part `{"approve": bool}`、
`{"decision": "approve"|"reject"|"reply", "reason", "args", "reply"}`、`{"decisions": {toolCallId: …}}`；
文本 approve / yes / ok / 同意 / 批准… 为批准，其余文本为拒绝且文本作理由）；`pause_content/2` 生成
input-required 消息（英文文本 + data part `{"interruptType", "pendingToolCalls"}`）。

`beamai_a2a_executor:default_executor/2` 选项 `pause_store`（句柄或 `none`）/ `decision` / `pause_text`；
store 取用次序：选项 → `agent_config.pause_store` → 新的进程内 ETS store `beamai_a2a_pause_store`
（`beamai_a2a_sup` 启动）。续跑按中断类型：approval（批准可带 args / 拒绝带理由 / reply）、confirmation
（`confirm/2` 逐调用，缺项回落整体决定）、env_retry（批准 ⇒ retry，否则 proceed）。没有快照 ⇒ 当新输入；
快照已被并发认领 ⇒ `{error, {pause_already_claimed, TaskId}}`。

⚠️ 缺省行为变化：beamai_a2a 应用在跑且上下文有 task id（经 server 恒有）时，中断回 `TASK_STATE_INPUT_REQUIRED`，
不再 FAILED + `{agent_interrupted, Type}`；`pause_store => none` 恢复旧行为。同 clj-agent：暂停中的任务收到
任何后续消息都算决定，不是批准词的文本即拒绝。

## 5. MCP

推送：`beamai_mcp_subscriptions` 兼任广播 hub（`subscribe_legacy/3`、`notify/3`、`close_all/1`，`count/1` 含 legacy）；
legacy 监听者以 SSE `message` 收四类 list_changed / updated。cowboy handler：推送流心跳（`heartbeat_ms`，缺省 15000，
`infinity` 关）、`close_all` / registry 停机或被杀（monitor）时以 fin 收尾；非 modern 且配了 registry 时 GET 开 legacy
推送流（不收 SSE ⇒ 406，未知 session ⇒ 404，否则仍 405）；OPTIONS 只在可推送时列 GET。可推送时 `initialize` 与
`server/discover` 报 `listChanged`（选项 `push => auto | true | false`）；`add_capability` 把 `list_changed` 映射成
`listChanged`，值为 `false` 的子能力不再发出。

Origin：新模块 `beamai_mcp_origin`（`check/2`、`is_loopback/1`、`allow_origin_header/2`），路由选项
`origin_allowed => loopback | [Origin] | fun | any`；设了策略：不允许的 Origin ⇒ 403、允许的回显 + `vary: origin`、
无 Origin 头放行。CORS 头在请求上统一设置（错误与 405 响应也带）。

工具结果：handler 可返回 `{call_tool_result, Map}`（`beamai_mcp_types:call_tool_result/1`）原样回；server 选项
`on_tool_error`（异常与 `{error, _}` 都走；binary ⇒ isError 文本，map ⇒ 原样补 isError，其它 / 钩子崩溃 ⇒ 原文案）。

0.8：client 选项 `client_capabilities` / `extensions`（未给时 legacy 照旧 roots + sampling；modern 有
`input_required_handler` 时声明 elicitation(form + url) / sampling / roots，否则不声明）；-32021 能力闸（只查带
`method` 的规范形 inputRequests，带 `data.requiredCapabilities`）；扩展方法 `methods` + `method_error/2,3` +
client `request/3,4`；completion `complete`（上限 100、`hasMore`、声明 `completions`）+ client `complete/3,4`；
构造器 `elicitation_request/1`、`url_elicitation_request/2`、`sampling_request/1`、`roots_request/1`；显示字段
（hrl 新 record 字段，`beamai_mcp_types:with_display/2`）；server 现在读 `resource_templates` 选项（原来被忽略）；
client `trace_context`（map 或 0 元 fun，只拷三个标准键进 `_meta`）。

client：每 client 私有 ETS 响应缓存（`response_cache` 缺省开、`cache_max_entries` 缺省 512；只缓存可缓存方法且
`ttlMs > 0`、scope 合法；list_changed / updated 通知与 `invalidate_cache/1` 清空）；`tools/list` 后记住 schema，
`tools/call` 带 `Mcp-Param-*` 头（transport 新可选回调 `send_with_headers/3`，gun HTTP 已实现）；registry server 池
`register_server/2,3`（`cooldown_ms` 缺省 30000、`client_scope => shared | per_call`、`connect_timeout`）、
`with_server/2`、`call_server_tool/3,4`、`unregister_server/1`、`server_status/1`——传输失败进冷却、JSON-RPC 错误不进，
冷却中快速失败 `{cooling_down, Name, RemainingMs, LastError}`。冷却状态可接 beamai 的
`beamai_filters:tool_availability_filter/1` 当谓词。

Skills（SEP-2640，以 ext-skills 的 `skills.mdx` / `schema.ts` 为准）：新模块 `beamai_mcp_frontmatter`（`SKILL.md`
frontmatter：写一律 JSON 值；读用内置 YAML 子集——嵌套 map、块 list、`|` / `>` 块标量、引号标量、JSON 流式值，
子集之外报错不猜，`parse_yaml` 可换真解析器）。`beamai_mcp_skills` 扩成两侧共用的数据层：`skill/1,2`、`catalog/1,2`
（内存定义：`name` / `description` / `body` 或现成 `skill_md`，`path` 多段且末段 = name，`files` 附属文件，`dynamic`，
`meta`）、`load_dir/2`（有 `skills.json` 按旧格式、URI 仍是 `skill://<name>/SKILL.md`；没有则每个含 `SKILL.md` 的子目录是
一个 skill；子目录文件全发，隐藏文件与符号链接不发，每次读重新核对 digest / size）、清单项 `entry/1`
（`{uri, frontmatter, resources | "dynamic"}`，digest = `sha256:` + 64 hex）、`list_result/3`、`get_result/2`、
`read_result/2`（文本 `text`、二进制 base64 `blob`）、`directory_result/2`（只列直接子项，子目录 `inode/directory`）、
宿主侧校验 `validate_entry/1`、`check_limits/1,2`（512 文件 / 16 MiB）、`verify_file/3`、`verify_frontmatter/2,3`
（逐字段相等）、`content_bytes/1`；校验失败一律 `{skill_verification_failed, Reason, Detail}`。

server：选项 `skills`（定义 list 或零参函数，每次请求现取）与 `skills_dir` 可并用，`skills_options` 传给装配；配了就自动
声明扩展 `{"directoryRead": true}`（`extensions` 里显式写的优先）与 `resources`，答 `skills/list`（`skills_page_size` 分页）、
`skills/get`、`resources/directory/read`，skill 文件进 `resources/list` / `resources/read`；三个方法结果带规范必填的
`ttlMs` / `cacheScope`（`cache_policy` 的 `skills_list` / `skills_get` / `resources_directory` 可覆盖）。都要双方声明扩展，
否则 -32021；legacy 会话看 initialize 声明的 capabilities（顺带修了 legacy 下 task 结果对 `Era` 做 `maps:get` 的 badmap）。
没配 skills、也没声明扩展时 `skills/*` 落到 `methods` / -32601。

client：`skills_extension/1`、`list_skills/1`（翻页取全，坏项丢掉记 warning）、`get_skill/2`、`read_skill_file/3`
（清单外 / 往上跳的 URI 本地拒；读取绕过结果缓存）、`load_skill/2,3`（只取 `SKILL.md`；`max_files` / `max_bytes` /
`parse_yaml` / `allow_dynamic`）、`read_resource_directory/2`（server 没声明 `directoryRead` 本地拒）、
`get_client_capabilities/1`。server 没声明扩展 ⇒ `{extension_not_declared, server, Ext}`；本端没在 `extensions` 里声明 ⇒
`{extension_not_declared, client, Ext}`（本仓库 server 要求双方声明，规范本身不要求客户端声明）。`resources/list_changed`
同时失效 skills 三个方法的缓存。

兼容：旧清单（`skills.json`）与 `load/2`、`list/2`、`read/2` 照旧；`skills/list` 的项仍带 `name` / `size` / `sha256` / `path`，
`resources/read` 仍带 `size` / `sha256`（裸 hex）。变化：没有 frontmatter 的旧 `SKILL.md` 照发但记 warning、清单里合成
frontmatter（规范的客户端会拒绝加载）；`skills_page_size` 改为分页大小，不再是目录上限（原来超了就起不来）；modern 下读不存在的
`skill://` 资源回 -32602（原 -32002，与其它资源一致）；不是目录里的 `skill://` URI 交回普通资源处理。

规范里有意不做的：宿主策略（标注来源 server、按 (server, uri) 记身份、审批与清单绑定、忽略 `allowed-tools`）、核对过的文件的
磁盘缓存、把 MCP skill 接进 agent 的 skill 工具。

## 6. 上层策略：新 app `beamai_policy`

全部是 `beamai_filter` 构造器加一个 gen_server，无 supervisor（同 beamai_privacy，宿主起、宿主管）；
共用一个可插拔 KV（`beamai_policy_kv`，缺省 `beamai_policy_kv_ets`，LRU）。

| 模块 | 内容 |
|---|---|
| `beamai_policy_compaction` | around_chat：先微压缩，再在不拆开 tool_call / tool_result 的切点做摘要，仍超再丢最老的；上下文超长错误时加压重发一次。三档阈值、按前缀哈希的摘要缓存、连续 3 次失败停用摘要器、按 provider 报的输入 token 校准。缺省**不改写**记忆，`write_back` 可选 |
| `beamai_policy_tool_output` | 超长结果保头保尾截断（按码点、可重复套用），全文进 KV；`read_tool/1,2` 提供 `read_tool_output`（id / offset / limit）。缺省接管 beamai 的 `max_result_bytes`（先去掉上限再按更紧者截断），`take_over_max_result_bytes => false` 保持旧行为 |
| `beamai_policy_admission` | 按 key（缺省 provider/model，8 个）发许可、FIFO 排队可超时、持有进程死了自动归还；`parse_rate_limit/1` 解析 response `metadata.rate_limit`（OpenAI / Anthropic），`on_rate_limit` 回调 |
| `beamai_policy_approval` | allow / prompt / forbid 取最严；规则按工具名 glob + 参数条件（equals / in / regex / exists / prefix），构造时用规则自带例子自检；MCP hint 策略、按 conversation 的「本会话已批」缓存、审批者链、`timeout_approver`、拒绝熔断（停本轮，新一轮重置）；接法 `filter/1`（同步）、`confirmation/1`（HITL）、`approve_fun/1`（旧 approval_filter） |
| `beamai_policy_tool_guard` | 两本账：系统错误计入、触发封禁；工具在结果里报告的失败只在每 5 次时提醒；同参数重复失败第 3 次提醒、第 4 次停 |
| `beamai_policy_dead_loop` | 窗口 6 / 最近 4 / 至多 2 种不同轮次，`writes` 或 `progress` 视为有进展 |

结构约束（beamai 的 filter 模型）：tool filter 返回的 context 会被丢弃、没有 clj 的 `:loop/stop`，所以计数在
around_step 里按 `tool_calls_made` 的新条目记在 filter 私有状态（跨一个 turn、跨暂停），around_tool 只读；
停轮靠把 step 的 `continue` 改成 `final` 并给出说明；提醒在 around_chat 注入、不入记忆。

已知限制：beamai 的重试在 filter 链之下，一次调用在重试与退避期间一直占着准入许可；工具守卫的提醒替换的是发给
模型的工具结果，记忆里仍是原错误；agent 结果不带 response metadata，宿主只能经 `on_stop` 区分「被停的轮」与正常回答。

## 7. 依赖与发布

- 上游依赖升到 beamai **v3.0.0**（commit `9bbb3d03355844e840384606f426d91170b8521f`）：`rebar.config` tag、`rebar.lock`、
  `scripts/check_dependency_lock.escript`、README / docs/DEPENDENCIES 同步。MCP adapter 的 `input_schema` 透传与参数校验、
  `beamai_policy_compaction:default_overflow/1` 认 `context_overflow` 错误类型都依赖它。
- v3.0.0 起工具参数校验缺省开（beamai 的破坏性变更）：本仓库各 app 的工具在 v3.0.0 下全量测试通过。

## 8. 决定 / 余项

1. Origin 检查缺省（2026-12-14 用户定）：保持现状——不查、CORS `*`，`origin_allowed` 只作 opt-in。
2. A2A 中断缺省改为 input-required（§4）：2026-12-14 用户定，接受。
3. `beamai_policy_compaction:default_overflow/1` 先认 beamai 3.0 的 `context_overflow` 错误类型，再退回文案启发（已做）。
4. 余项：stdio server 推送。
5. `check_api_rules` 有既有违规（request_state、task_store、sandbox 等早先几轮的导出缺 spec/doc），本轮新增导出无新增违规。
