# TASK: 借鉴 clj-agent 0.7～1.0

> 设计文档：[`designs/clj_agent_borrow.md`](../designs/clj_agent_borrow.md)
> 状态：实施完成（未提交）；§8 已定（Origin 保持现状、A2A 缺省 input-required）
> 依赖：beamai v3.0.0（tool_schema_unify）

## 基线（2026-12-14，HEAD bbf1a2b = v2.9.0）

- [x] 根 eunit 1118 / 0；xref、dialyzer 干净。

## 批次 S：工具 schema（MCP adapter）

- [x] S1 `beamai_mcp_adapter`：原样给 `input_schema`；修有损转换读错 map 丢嵌套 properties。
- [x] S2 测试：`beamai_mcp_adapter_test`（input_schema 透传、带必需参数的 MCP 工具执行、嵌套缺参点路径、不强转）。

## 批次 G：AG-UI / A2A

- [x] G1 `beamai_agui_session`：终态事件前 settle（`draining` 槽）；测试 `state_settled_before_terminal_event`、
      `awaiting_settled_before_interrupt_event`（变异验证过）。
- [x] G2 `beamai_a2a_pause` + `default_executor/2`（pause_store / decision / pause_text）+ `beamai_a2a_pause_store`；
      测试 `beamai_a2a_pause_tests`（两个 DETS store 进程共享文件模拟两进程：批准 / 拒绝 / args / confirmation /
      env_retry / 缺快照 / 已认领 / none / 端到端）。

## 批次 M：MCP

- [x] M1 推送：广播 hub（含 legacy）、心跳、优雅收尾、legacy GET 推送流、自动 listChanged、能力键映射。
- [x] M2 `beamai_mcp_origin` + `origin_allowed`（opt-in）。
- [x] M3 `{call_tool_result, Map}`、`on_tool_error`。
- [x] M4 client capabilities / extensions、-32021、扩展方法、completion、elicitation 构造器、显示字段、trace context、resource_templates。
- [x] M5 client 响应缓存、`Mcp-Param-*`、server 池冷却；修 gun_down 5 元组、4xx JSON-RPC 错误。
- [x] M6 Skills SEP-2640 补全（skills/get、resources/directory/read、frontmatter、client 校验加载）：
      `beamai_mcp_frontmatter`、`beamai_mcp_skills` 扩成两侧共用的数据层、server `skills` / `skills_options`、
      client `list_skills` 等；测试 `beamai_mcp_frontmatter_tests`（写读往返、手写子集、子集之外报错、BOM / CRLF / 换解析器）、
      `beamai_mcp_skills_tests`（规范化与装配期拒绝、清单项 / 分页 / 目录、宿主侧校验每种失败、坏清单项、磁盘目录自动发现 /
      旧清单 / 不安全路径、服务端分派 modern + legacy + 函数来源 + 覆盖）、`beamai_mcp_client_tests` 的 skills 组
      （`skills_round_trip`、`skills_tampered_content_is_refused`、`skills_refused_without_declaration`、
      `skills_malformed_entries`）；旧的 `beamai_mcp_extension_tests:skills_round_trip` 不改照过。
- [x] M7 测试：`beamai_mcp_subscriptions_tests`、`beamai_mcp_origin_tests`、`beamai_mcp_server_features_tests`、`beamai_mcp_client_tests`。

## 批次 P：新 app beamai_policy

- [x] P1 `beamai_policy_compaction`（+ `chat_model_summarizer/1,2`）。
- [x] P2 `beamai_policy_tool_output`（+ `read_tool/1,2`）。
- [x] P3 `beamai_policy_admission`。
- [x] P4 `beamai_policy_approval`。
- [x] P5 `beamai_policy_tool_guard`、`beamai_policy_dead_loop`。
- [x] P6 `beamai_policy_kv` / `beamai_policy_kv_ets`；测试 81 个（含真 `beamai_agent` + 脚本化假 LLM 端到端）。

## 验证（2026-12-14，`_checkouts` 指向 beamai 新工作树）

- [x] 根 `rebar3 eunit` 1253 / 0（机器高负载时首跑偶发 1 个失败，复跑全过）；`rebar3 xref`、`rebar3 dialyzer` 干净。
- [x] M6 之后（2026-12-14）：根 `rebar3 eunit` 1308 / 0（同上，首跑偶发 1 个失败，复跑全过）；`--app=beamai_mcp` 163 / 0，
      另跑不随 `--app` 的 11 个模块 71 / 0；`rebar3 xref`、`rebar3 dialyzer` 干净；`check_api_rules` 新导出都有 spec + @doc。
- [x] 依赖改指 beamai v3.0.0（rebar.config tag、rebar.lock `9bbb3d0`、check_dependency_lock、README / DEPENDENCIES），
      删 `_checkouts`；`default_overflow/1` 认 `context_overflow`（`default_overflow_llm_error_type_test`）。
      根 `rebar3 eunit` 1309 / 0，`rebar3 xref`、`rebar3 dialyzer` 干净，examples 9 / 0，`check_dependency_lock` 通过。
