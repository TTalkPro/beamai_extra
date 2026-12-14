# BeamAI Policy

[English](README_EN.md) | 中文

Agent **上层运行策略**：上下文压缩、工具结果截断、并发准入、审批策略、失败保护与死循环提醒。

本应用提供的是**策略**，不是运行时：所有模块要么是 `beamai_filter` 构造器（挂到 ChatClient 的
`filters` 里），要么是一个由**宿主**启动、自己持有的 gen_server（票据池）。本应用没有
supervisor —— 与 `beamai_privacy` 一样，谁用谁起。

设计背景见 [designs/clj_agent_borrow.md](../../designs/clj_agent_borrow.md) §6。

## 模块概览

| 模块 | 作用 | 出口 |
|---|---|---|
| **beamai_policy_compaction** | 摘要式上下文压缩：微压缩 → 安全切点摘要 → 丢最老 → 超长重发 | `filter/1` |
| **beamai_policy_tool_output** | 工具结果头尾截断 + 全文另存 + `read_tool_output` 读回 | `filter/1`、`read_tool/1,2` |
| **beamai_policy_admission** | 按键发许可、FIFO 排队可超时、限流头快照 | `filter/1,2` + `start_link/1` |
| **beamai_policy_approval** | 声明式规则、会话审批缓存、审批者链、审批超时、拒绝熔断 | `filter/1`、`confirmation/1`、`approve_fun/1` |
| **beamai_policy_tool_guard** | 两本账：系统错误触发封禁、业务失败每 N 次提醒、同参重复失败停回合 | `filter/0,1` |
| **beamai_policy_dead_loop** | 打转检测：窗口指纹相同则提醒模型 | `filter/0,1` |
| **beamai_policy_tokens** | 近似 token 估算（码点感知） | 纯函数 |
| **beamai_policy_loop** | 内部工具：参数规范化、调用指纹、轮次记账 | 内部 |
| **beamai_policy_kv** | 可插拔 KV 契约（`get/2`、`put/3`、`delete/2`） | 契约 |
| **beamai_policy_kv_ets** | 缺省 KV：进程内 ETS + LRU 淘汰 | 实现 |

## 快速上手

```erlang
%% 1) 工具结果截断（全文进 KV，模型可按 id 读回）
Store = beamai_policy_kv_ets:new(#{max => 200}),
ToolFilter = beamai_policy_tool_output:filter(#{max_tokens => 10000, store => Store}),

%% 2) 上下文压缩（要摘要器就给一个 LLM 配置）
Summarizer = beamai_policy_compaction:chat_model_summarizer(LlmConfig),
CompactFilter = beamai_policy_compaction:filter(#{
    budget => #{context_window => 128000},
    summarizer => Summarizer,
    store => Store
}),

%% 3) 并发准入（票据池由宿主起、自己持有）
{ok, Pool} = beamai_policy_admission:start_link(#{permits => 8}),
AdmissionFilter = beamai_policy_admission:filter(Pool, #{timeout => 30000}),

%% 4) 审批 + 失败保护 + 死循环提醒
ApprovalFilter = beamai_policy_approval:filter(#{
    policy => beamai_policy_approval:sensitive_policy(),
    cache => Store
}),
GuardFilter = beamai_policy_tool_guard:filter(),
DeadLoopFilter = beamai_policy_dead_loop:filter(),

%% 5) 挂上去（顺序有讲究：纯计算的在外层，占票的靠内）
CC = beamai_chat_client:new(#{}, [
    CompactFilter, ApprovalFilter, GuardFilter, DeadLoopFilter, ToolFilter, AdmissionFilter
]),
CC1 = beamai_chat_client:add_tool(CC, beamai_policy_tool_output:read_tool(Store)).
```

## 上下文压缩（beamai_policy_compaction）

长会话迟早撞窗。本 filter 按预算比例触发，四步退让：

1. **微压缩**：更早的工具结果正文换成「[旧工具结果已清理]」，保留的截到上限（不调模型）；
2. **仍超 → 摘要**：在**安全切点**（不劈开 assistant 的工具调用与它的结果）把前缀换成一条摘要；
3. **没有摘要器 / 无可摘前缀 / 摘要失败 → 丢最老**（按安全段丢）；
4. **provider 报上下文超长** → 阈值压到 `min(正常阈值, 本次送出量 × overflow_recovery_ratio)`
   后重发**一次**；压不动则原错照抛。

```erlang
%% 纯函数各步也可单独用（自己编排压缩时）
B = beamai_policy_compaction:default_budget(),
Forbidden = beamai_policy_compaction:forbidden_cuts(Msgs),
Cut = beamai_policy_compaction:find_safe_cut(Msgs, 0, B),
Micro = beamai_policy_compaction:micro_compact(Msgs, 5, 8000),
Dropped = beamai_policy_compaction:drop_oldest(Msgs, 50000, #{}),
#{kind := K} = beamai_policy_compaction:compact(Msgs, 50000, #{summarizer => S}).
```

**与记忆的关系（缺省不写回）**：记忆后端仍是完整历史的唯一真相（AG-UI 的消息快照、审计都读它）。
压缩只改**这一次发给模型的视图**；为了不每轮重摘，按会话记一份摘要缓存
`#{prefix_n, prefix_hash, summary_msg, head}`：历史前 n 条没变就直接换成缓存的摘要（零 LLM 调用）。
要「有界存储」就挂 `write_back`：

```erlang
WB = beamai_policy_compaction:store_write_back(MemoryStoreHandle),
F2 = beamai_policy_compaction:filter(#{summarizer => S, write_back => WB}).
```

⚠ 与 `memory => {window, N}` 之类的窗口裁剪同用时，窗口每轮挪动会让摘要缓存对不上 ——
要压缩就别再开窗口。

## 工具结果截断（beamai_policy_tool_output）

一次 `cat` 大文件、一次大 JSON 查询，几十 KB 进历史，之后**每一轮**都要为它付费。
这里做两件事：**头尾保留、中段截断**（报错信息常在尾部，只留头会把它截掉），中间放
「…N chars truncated…」标记；结果连同标记不超预算，所以再截一次不变（幂等）。按 Unicode
码点计数，不劈多字节字符。

```erlang
Short  = beamai_policy_tool_output:truncate_middle(Long, 2000),
Short2 = beamai_policy_tool_output:truncate_middle_tokens(Long, 500),
Short3 = beamai_policy_tool_output:truncate_middle_bytes(Long, 4096),
Text   = beamai_policy_tool_output:format_truncated(Long, #{max_chars => 2000}).
```

给了 `store` 就先把全文存进去（id 写进结果末尾），模型要细节时用 `read_tool/1` 给出的
`read_tool_output` 工具按 id 分段读回（`id` / `offset` / `limit`）。

**与 beamai 自带 `max_result_bytes` 的关系**：beamai 的工具声明可带 `max_result_bytes`，超了在
工具链最内层直接**报错**，模型只知道「太大了」。本 filter 缺省**接管**这个上限
（`take_over_max_result_bytes => true`）：调用内层前把它摘掉，拿到结果后截到「filter 预算」与
「工具字节上限」两者更紧的那个 —— 超限从失败变成「看得到头尾 + 能读回全文」。设 `false` 保持
beamai 原语义。

## 并发准入（beamai_policy_admission）

- **按键分池**：每个键 `permits` 张票（缺省 8），键通常是 `<<"provider/model">>`；
- **排队可设时限**：没票就排队（先来先得），超时 → `{error, timeout}`（filter 里抛
  `{admission_timeout, Key}`）；
- **还票移交**：还票时直接交给队首等待者（防插队）；
- **持票进程挂了自动还票**（票据池 monitor 每个持票 / 排队进程）。

```erlang
{ok, Pool} = beamai_policy_admission:start_link(#{permits => 4}),
F = beamai_policy_admission:filter(Pool, #{timeout => 30000}),
{ok, Permit} = beamai_policy_admission:acquire(Pool, <<"anthropic/claude">>, 5000),
ok = beamai_policy_admission:release(Pool, Permit),
R = beamai_policy_admission:with_permit(Pool, <<"k">>, infinity, fun() -> work end),
Snap = beamai_policy_admission:rate_limit(Pool, <<"anthropic/claude">>),
#{requests_remaining := 99} =
    beamai_policy_admission:parse_rate_limit(#{<<"remaining-requests">> => <<"99">>}).
```

⚠ beamai 的重试在 provider 内部（filter 栈之下），filter 包不进去，所以**一次逻辑调用
（含它的重试与退避）占一张票**。

## 审批策略（beamai_policy_approval）

决策是 `#{decision := allow | prompt | forbid, reason => binary(), allow_session => boolean()}`，
多条取最严（forbid > prompt > allow）。策略是 `fun(Req) -> 决策'`，Req =
`#{name, args, sensitive, hints, spec, context}`（hints 取自工具声明的 MCP 注解）。

| 出口 | 给谁 | 场景 |
|---|---|---|
| `filter/1` | ChatClient filters（tool 链） | 同步审批（CLI / 审批服务 / 模型审阅） |
| `confirmation/1` | beamai_agent 的 `confirmation` 选项 | HITL：要问就**暂停**等人 |
| `approve_fun/1` | `beamai_filters:approval_filter/1` | 兼容旧接口 |

```erlang
Policy = beamai_policy_approval:rule_policy([
    #{tool => <<"shell*">>,
      where => [#{path => <<"$.argv">>, prefix => [<<"git">>, [<<"status">>, <<"log">>]]}],
      decision => allow, justification => <<"只读 git 命令"/utf8>>,
      match => [#{<<"argv">> => [<<"git">>, <<"status">>]}],
      not_match => [#{<<"argv">> => [<<"git">>, <<"push">>]}]},
    #{tool => <<"shell*">>, where => [#{path => <<"$.argv[0]">>, equals => <<"rm">>}],
      decision => forbid, justification => <<"禁止删除"/utf8>>}]),
Approver = beamai_policy_approval:chain_approver([
    beamai_policy_approval:timeout_approver(AskHuman, 60000)]),
F = beamai_policy_approval:filter(#{policy => Policy, approver => Approver,
                                   cache => Cache, breaker => #{max_consecutive => 3}}),
Conf = beamai_policy_approval:confirmation(#{policy => Policy, cache => Cache,
                                              scope => <<"conv-1">>}).
```

规则：工具名 glob + 参数谓词（`equals` / `in` / `regex` / `exists` / `prefix`），**多条命中取最严**；
一条都没命中 → `fallback`（缺省 `sensitive_policy/1`）。规则在构造时用规则自带例子自检，
不合格报 `error({invalid_rule, Why, Rule})`。

**会话缓存**：审批者回 `remember => session` 时记账，同会话同审批键（工具名 + 规范化参数）不再问。
**拒绝熔断**：连拒 `max_consecutive`（3）次、或最近 `window`（50）次里拒了 `max_recent`（10）次
⇒ 跳闸一次，该轮 step 改判 final 停回合（`metadata.stopped_by => denial_breaker`）。

## 失败保护与死循环提醒

```erlang
%% 工具守卫：两本账 —— 系统错误计入、触发封禁；业务失败每 5 次提醒；
%% 同参数重复失败第 3 次提醒、第 4 次停回合
Guard = beamai_policy_tool_guard:filter(#{repeat_limit => 3, disable_threshold => 3}),

%% 死循环：窗口 6 轮 / 看最近 4 轮 / 至多 2 种不同轮次算打转
Dead = beamai_policy_dead_loop:filter(#{window => 6, recent => 4, distinct => 2}).
```

结构约束（beamai 的 filter 模型）：tool filter 返回的 context 会被丢弃、没有 clj 的
`:loop/stop`，所以计数在 `around_step` 里按 `tool_calls_made` 的新条目记在 filter 私有状态
（跨一个 turn、跨暂停），`around_tool` 只读；停轮靠把 step 的 `continue` 改成 `final` 并给出
说明；提醒在 `around_chat` 注入、**不入记忆**。

## 已知限制

- beamai 的重试在 filter 链之下，一次调用在重试与退避期间一直占着准入许可；
- 工具守卫的提醒替换的是发给模型的工具结果，记忆里仍是原错误；
- agent 结果不带 response metadata，宿主只能经 `on_stop` 区分「被停的轮」与正常回答。

## 依赖

- beamai_core（filter 契约 / context / 工具）
- beamai_llm（摘要器调 chat model；`beamai_llm` 是可选依赖，不用摘要器就不需要它）

## 许可证

Apache-2.0
