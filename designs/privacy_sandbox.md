# 隐私脱敏与命令沙盒

## 1. 目标与范围

把隐私脱敏与命令沙盒两组能力做进 beamai_extra，作为两个新的 OTP 应用：

| 应用 | 来源模块 | 作用 |
|------|----------------------|------|
| `beamai_privacy` | privacy 系列模块的纯函数部分 | 发给模型前把密钥 / 个人信息换成占位符，回来后还原 |
| `beamai_sandbox` | sandbox 系列模块（Linux 部分）、sandbox-agent | 模型发起的命令在 bubblewrap 里跑；审批编排；进程内的路径守卫 |

**取舍（已定）**

- 模型识别器**不内嵌**：这里只经 HTTP 调
  宿主自己起的 llama.cpp 服务（`llama-server`，OpenAI 兼容端点）。提示词、示例、
  误报过滤、分块、缓存、时限这些都按既有实验结论定。
- 沙盒只做 **Linux bubblewrap**。不移植：Windows AppContainer / 受限令牌（Java FFM）、
  Landlock 与网络代理（都依赖原生 `.so`）、进程加固（prctl / setrlimit）。
  因此网络策略只有 `restricted` / `enabled` 两档（没有 `proxied`）。
- **不改 beamai 上游**：脱敏全在 `beamai_filter` 现有的 `around_chat` 与
  `token_transform` 两个扩展点上做；沙盒以工具形式接入（替换 `shell_execute`，
  给文件工具包路径守卫），不改 beamai_tools。

## 2. beamai_privacy

### 2.1 模块

| 模块 | 内容 |
|------|------|
| `beamai_privacy` | 门面：`new/1` `mask_text/2` `mask_texts/2` `restore/2,3` `stream/1,2` `push/2` `finish/1` `summarize/1` `preview/2` |
| `beamai_privacy_key` | 32 字节 HMAC 钥匙的来处（文件 0600 或宿主给的读写函数）；**读失败不重新生成** |
| `beamai_privacy_placeholder` | 占位符生成与识别 |
| `beamai_privacy_store` | 占位符 ⇒ 原值的内存映射（LRU，满了淘汰一半）；「已知值」多模式匹配 |
| `beamai_privacy_rules` / `_checks` | 内置规则与校验位（magpie 口径） |
| `beamai_privacy_words` | 用户词 / 用户规则（≤32）/ 从不脱敏 |
| `beamai_privacy_zhname` | 中文人名启发式（提示词后、姓 + 称谓） |
| `beamai_privacy_mask` | 识别 → 合并去重叠 → 按动作替换 → 记映射 |
| `beamai_privacy_restore` | 容错还原 + 流式扣留 |
| `beamai_privacy_llama` | llama.cpp 识别器（gen_server） |
| `beamai_privacy_filter` | beamai filter |

### 2.2 占位符

`{{KIND_xxxxxxxx}}`，后缀 = HMAC-SHA256(key, kind ‖ 0x00 ‖ value) 前 40 位的 base32
（小写，`a–z 2–7`）。确定性：历史消息每轮重新脱敏，字节不变，provider 的 prompt
cache 前缀照样命中。钥匙跨重启稳定（存在宿主给的存处里）。

### 2.3 识别与合并

来源：用户词 / 用户规则（`user`）、内置规则（`builtin`）、中文人名（`zhname`）、
模型识别器（`model`）、已知值（`known`，遮过一次的 ≥8 字节原值处处都遮）。

合并：起点最早 → 最长 → 来源优先级 user > builtin > zhname > model > known，贪心取
不重叠的；已有占位符里面不再找；从不脱敏名单里的值丢掉（user 命中、厂商 key 除外）。

动作：`mask`（默认）/ `warn`（原样留、只记）/ `block`（替换并标记，filter 拦下请求）。

**下标一律是 UTF-8 字节偏移**（`re` 带 unicode、`binary:matches` 都回字节偏移）；
只有「前后看 N 个字」的上下文判断按字符数，在 `beamai_privacy_text` 里换算。识别器回
的偏移落在多字节字符中间的直接丢掉。

### 2.4 还原

容错：括号 0–3 个、带空格、大小写变了、括号写成 `%7B` `&#123;` `&#x7B;` `&lbrace;`
`\{`；按规范形查映射，查不到的原样留。值按出现的位置转义：URL 编码 / HTML 转义 /
JSON 字符串内转义（工具调用的 `raw_arguments`）。

流式：`push/2` 扣住末尾**可能是占位符开头**的部分。Erlang 的 `re` 没有 Java 的
`hitEnd`，这里用一个按同一文法写的小状态机（`partial/1`）判断「再来几个字符匹配
结果会不会变」。判据：任意切分逐段喂 ≡ 一次性还原（随机 200 次）。

### 2.5 llama.cpp 识别器

- 宿主起服务：`llama-server -m Qwen3-0.6B-Q8_0.gguf --port 8090 --jinja -c 4096`。
- 请求：`POST /v1/chat/completions`，`temperature 0`、`top_k 1`、`max_tokens 256`、
  `response_format: {type: json_schema, json_schema: {schema}}`（服务端编成语法约束）、
  `chat_template_kwargs: {enable_thinking: false}`；正文前若残留空的 `<think>` 块会剥掉。
- 模型只**摘录**原文片段（`{"entities":[{"text","type"}]}`，类型只有 PERSON / ADDRESS），
  片段回原文找全部出现；原文里找不到的、时间词 / 代词、整块都当成实体的丢掉。
- 长文按句子 / 段落边界切成 ≤800 字的块，块间重叠 80 字。
- 单槽排队；同一段文字只排一次；按正文 SHA-256 缓存片段（不存正文，先进先出 2 万段）。
- 时限：一批等 `deadline_ms`（缺省 2 秒），没读完的这一次回 []（只靠规则），后台接着
  读进缓存，下一轮就有。
- **坏了即拦**：连不上 / HTTP 错误 ⇒ `{error, _}` ⇒ 脱敏器回 `detector_failed` ⇒ filter
  抛 `{privacy_failed, _}`，请求不发出。
- `api_key` 选项对应 `llama-server --api-key`，宿主从环境变量读了再传。

### 2.6 Agent 接入（`beamai_privacy_filter`）

```erlang
{ok, Key} = beamai_privacy_key:load_or_create(beamai_privacy_key:file(KeyPath)),
{ok, L} = beamai_privacy_llama:start_link(#{url => <<"http://127.0.0.1:8090">>}),
{ok, M} = beamai_privacy:new(#{key => Key, detectors => [beamai_privacy_llama:detector(L)]}),
Filters = [MemoryFilter, ..., beamai_privacy_filter:new(M)].   %% 放在最后
```

- 请求侧遮：消息文本（二进制 content、text 部件）、工具调用参数的字符串值（JSON 文本
  参数解开遍历，没变就保留原字节）、工具结果、content_blocks 里的 text 块与 tool_use
  输入。一次调用的全部字符串一起交给脱敏器（识别器只调一次）。
- 响应侧还原：content、tool_calls（arguments 与 raw_arguments）、content_blocks 的
  text / tool_use、`metadata.reasoning_content` ⇒ 本地执行工具拿到的是原值。
- 不碰（按位置）：id、工具名、tool_call_id、图片 / 音频 / 文档部件、thinking /
  redacted_thinking / reasoning 块（签过名，原样回放）。
- token 流：每个流一个流式还原器，完流放出扣住的。
- **已知限制**：`invoke_chat` 的 `system_prompts` 选项由 beamai_chat_client 作为临时
  最内层 filter 注入，在本 filter 之内，不经脱敏——要遮的系统提示请作为 system 消息
  放进 messages。工具定义不遮。

## 3. beamai_sandbox

### 3.1 模块

| 模块 | 内容 |
|------|------|
| `beamai_sandbox` | behaviour（`probe/1` `wrap/3`）与门面；`bwrap/0,1` |
| `beamai_sandbox_policy` | 条目式策略与判定、matcher、可写根 / 受保护名 |
| `beamai_sandbox_paths` / `_glob` / `_fs` | 词法路径、git 风格 glob、stat / realpath / access 近似 |
| `beamai_sandbox_bwrap_args` | 策略 ⇒ bwrap 参数（挂载次序、遮罩、合成挂载点） |
| `beamai_sandbox_bwrap` | 找 bwrap、探 user namespace / 挂 proc、WSL1；改写执行请求 |
| `beamai_sandbox_registry` | 合成挂载点计数、遮罩文件、探测缓存（应用里唯一的进程） |
| `beamai_sandbox_exec` | 端口起进程：stdin 立即 EOF、合流输出头尾截断、超时杀整棵进程树 |
| `beamai_sandbox_approval` | 审批策略 / 要求 / 会话缓存 / 拒判 / 环境标记 |
| `beamai_sandbox_orchestrator` | 审批 → 选沙盒 → 尝试 → 拒判 → 再审批 → 裸跑重试 |
| `beamai_sandbox_path_policy` | 进程内路径守卫（与子进程沙盒同一份策略） |
| `beamai_sandbox_tool` | 沙盒版 `shell_execute`；给文件工具包路径守卫 |

### 3.2 策略

`#{file_system, entries, network, protected_names, host_metadata_names}`，条目
`#{path, access}`，路径是字面路径 / glob（只配 deny）/ 特殊路径（root、minimal、
project_roots、tmpdir、slash_tmp）。按最具体条目定级别；可写根下的受保护名
（`.git` `.agents` `.aws`）仍只读，不存在的挂成只读空目录、跑完删掉。有 deny 条目 ⇒
只有沙盒能兑现 ⇒ 永不裸跑。

### 3.3 编排

审批策略 `never | on_request | unless_trusted | granular(Bool)`；审批者
`fun(Req) -> approve | approve_for_session | deny | abort`。沙盒拒判（关键字 / seccomp
退出码）后，策略许可且审批通过 ⇒ 不带沙盒重跑（`escalated`）。沙盒不可用时缺省拒绝
（`run_unsandboxed_when_unavailable` 可放开，但有 deny 条目时仍拒）。

### 3.4 工具接入

- `beamai_sandbox_tool:shell_tool(#{policy, context, ...})`：与 beamai_tool_shell 同名同参，
  缺省审批策略 `never`（不问人，沙盒兜底，拒了不升级）。
- `beamai_sandbox_tool:guard_file_tools(Tools, Policy, Context)`：文件工具调用前查路径
  并改写成绝对路径。glob / grep / list 只查起点目录（起点之下的 deny glob 管不到）。

### 3.5 执行细节

- 端口以 `in` 模式打开：子进程 stdin 是写端已关的管道，读就 EOF。
- 端口只能合流 stdout / stderr，结果只有一份 `output`；拒判看它。
- 超时：按 /proc 父子关系找全部后代，SIGKILL，退出码 124，保留已收到的输出。

## 4. 测试

- `rebar3 eunit --app=beamai_privacy`：规则 / 校验位 / 用户词 / 人名 / 合并 / 已知值 /
  动作 / 识别器失败 / 容错还原 / 流式等价（随机切分）/ filter（遮、还原、豁免、拦截、
  token 流）/ llama 识别器（假模型：缓存、时限后台续读、出错即拦）。
  设 `BEAMAI_LLAMA_URL=http://127.0.0.1:8090` 时多跑一条真机用例。
- `rebar3 eunit --app=beamai_sandbox`：路径 / glob / 策略判定 / 可写根 / bwrap 参数形状 /
  执行（EOF、时限杀进程树、截断）/ 编排（假沙盒覆盖各分支）/ **真 bwrap**（工作区可写、
  外面不可写、deny 目录与 glob 读不到、合成 .git 只读且不留目录、断网只剩 lo、工具）。
  本机 bwrap 不可用时真机用例自动跳过。
