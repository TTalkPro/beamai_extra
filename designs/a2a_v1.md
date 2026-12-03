# beamai_a2a 升级到 A2A 1.0

## 目标

把 `apps/beamai_a2a` 从旧的 0.2/0.3 之前写法（`message/send`、`kind` 判别、
小写状态串、`/.well-known/agent.json`）整体升级到 **A2A 1.0.0**
（规范 <https://a2a-protocol.org/latest/specification/>，以 `specification/a2a.proto`
为准）。只做 1.0，不保留旧线协议：仓内没有下游依赖 beamai_a2a，0.3 兼容层不做。

## 范围

| 做 | 不做 |
|---|---|
| 1.0 数据模型（Task / Message / Part / Artifact / 事件 / StreamResponse） | gRPC 绑定（要 HTTP/2 + protobuf 运行时，另立项） |
| JSON-RPC 2.0 绑定，方法名 PascalCase | 0.3 线协议兼容 |
| HTTP+JSON（REST）绑定 | OAuth / OIDC / mTLS 的**实际校验**（只在名片里声明） |
| SSE 流式：`SendStreamingMessage`、`SubscribeToTask` | （存储接口见 [a2a_v1_store_message.md](a2a_v1_store_message.md)） |
| `ListTasks`（筛选 + 游标分页 + 调用者隔离） | |
| 推送配置 CRUD（每任务多份），投递 `StreamResponse` | |
| `A2A-Version` 协商、`A2A-Extensions` 与 required 扩展 | |
| 名片：`supportedInterfaces`、扩展名片、ETag、JWS 签名（JCS） | |
| 多租户 `tenant` 字段 | |
| 错误：-32001～-32009 + `google.rpc.ErrorInfo`；REST 用 `google.rpc.Status` | |
| 客户端：两种绑定、接口选择、流式、全部 11 个操作 | |

## 线协议要点（实现依据）

- JSON 字段 camelCase；枚举用 proto 名：`TASK_STATE_COMPLETED`、`ROLE_USER`。
- 时间戳 ISO 8601 UTC 毫秒：`2026-12-02T10:30:00.000Z`。
- `Part` 无 `kind`：`text` / `raw`（base64）/ `url` / `data` 四选一，另有
  `mediaType`、`filename`、`metadata`。
- `SendMessage` 结果是 `SendMessageResponse` 包装：`{"task": {...}}` 或 `{"message": {...}}`。
- 流事件是 `StreamResponse`：`task` / `message` / `statusUpdate` / `artifactUpdate` 四选一。
  JSON-RPC 下每个 SSE `data:` 是一个 JSON-RPC 响应（`result` = StreamResponse）；
  REST 下 `data:` 直接是 StreamResponse。只发 `data:` 行，不发 `event:`/`id:`。
- 没有 `final` 字段，**流关闭即结束**。
- 错误：JSON-RPC `error.data` 是数组，元素带 `@type`，A2A 错误给
  `type.googleapis.com/google.rpc.ErrorInfo`（`reason` 如 `TASK_NOT_FOUND`，
  `domain` = `a2a-protocol.org`）。REST 错误体是
  `{"error": {"code": 404, "status": "NOT_FOUND", "message": ..., "details": [...]}}`。
- REST `Content-Type: application/a2a+json`；名片在 `/.well-known/agent-card.json`。
- 规范正文与 proto 不一致处：`SubscribeToTask` 的 REST 方法正文写 POST、proto 写 GET
  → **服务端两种都收，客户端发 POST**。

### 错误表

| 错误 | JSON-RPC | HTTP | gRPC | reason |
|---|---|---|---|---|
| TaskNotFound | -32001 | 404 | NOT_FOUND | TASK_NOT_FOUND |
| TaskNotCancelable | -32002 | 400 | FAILED_PRECONDITION | TASK_NOT_CANCELABLE |
| PushNotificationNotSupported | -32003 | 400 | FAILED_PRECONDITION | PUSH_NOTIFICATION_NOT_SUPPORTED |
| UnsupportedOperation | -32004 | 400 | FAILED_PRECONDITION | UNSUPPORTED_OPERATION |
| ContentTypeNotSupported | -32005 | 400 | INVALID_ARGUMENT | CONTENT_TYPE_NOT_SUPPORTED |
| InvalidAgentResponse | -32006 | 500 | INTERNAL | INVALID_AGENT_RESPONSE |
| ExtendedAgentCardNotConfigured | -32007 | 400 | FAILED_PRECONDITION | EXTENDED_AGENT_CARD_NOT_CONFIGURED |
| ExtensionSupportRequired | -32008 | 400 | FAILED_PRECONDITION | EXTENSION_SUPPORT_REQUIRED |
| VersionNotSupported | -32009 | 400 | FAILED_PRECONDITION | VERSION_NOT_SUPPORTED |
| 参数错误 | -32602 | 400 | INVALID_ARGUMENT | — |
| 未认证 | -32010（沿用） | 401 | UNAUTHENTICATED | — |
| 限流 | -32020（沿用） | 429 | RESOURCE_EXHAUSTED | — |

## 模块结构

```
            ┌───────────── beamai_a2a_cowboy_handler（可选适配器，SSE 循环）
            │
 HTTP 请求 ─┤  beamai_a2a_http_handler（框架无关：版本/扩展/认证/限流 → 绑定分派）
            │     ├─ JSON-RPC：方法名 → 操作
            │     └─ beamai_a2a_rest：路径 → 操作
            ▼
 beamai_a2a_handler（绑定无关的 11 个操作，在调用者进程里跑）
            │  注册 / 查找            │ 订阅事件
            ▼                         ▼
 beamai_a2a_server（注册表 gen_server）  beamai_a2a_task（每任务一进程：状态、历史、
   名片、执行器、能力、租户、调用者隔离      产物、订阅者扇出、推送触发）
            │                         │
            └──── beamai_a2a_executor（缺省 = beamai_agent；可换 fun / {M, A}）
                                       beamai_a2a_push（配置 CRUD + 投递 + 重试 + SSRF 闸）
 beamai_a2a_convert（proto JSON 编解码）  beamai_a2a_errors（错误表与渲染）
 beamai_a2a_card（1.0 名片）  beamai_a2a_card_sign（JCS + JWS）
 beamai_a2a_client（JSON-RPC / REST 两种绑定）  beamai_a2a_card_cache
```

### 关键行为

1. **服务器常驻**。旧 Cowboy 适配器每个请求新起一个 server，跨请求查不到任务；
   改为路由状态里带 `server => Pid | Name`，`routes/2` 帮宿主拼好路由。
2. **阻塞与非阻塞**。`SendMessage` 缺省等到终态或中断态（`INPUT_REQUIRED` /
   `AUTH_REQUIRED`）再返回，在调用者进程里订阅等待，不占 server；
   `configuration.returnImmediately = true` 立即返回；等待上限 `blocking_timeout`
   （缺省 60 s），超时返回当时的任务。
3. **流**。`SendStreamingMessage`：先发 Task，之后发 statusUpdate / artifactUpdate；
   到终态或中断态关流。`SubscribeToTask`：先发当前 Task，到终态关流；
   终态任务上订阅返回 UnsupportedOperation。能力未声明 streaming 时同样报错。
4. **执行器**。`executor` 可为 `fun((Ctx) -> Result)` 或 `{Module, Arg}`
   （调 `Module:execute(Ctx, Arg)`）。`Ctx` 带 `task`（任务进程，可直接调
   `beamai_a2a_task:working/2`、`add_artifact/2`、`append_artifact/4` 等发事件）、
   `task_id`、`context_id`、`message`、`history`、`extensions`、`tenant`、`metadata`。
   返回值约定：`{ok, Text | Parts | Artifact}` → 产物 + 完成；`{input_required, Text}`、
   `{auth_required, Text}`、`{rejected, Text}`、`{error, Reason}` → 对应状态；
   `ok` → 执行器自管状态；`{message, Content}` → 只回 Message（2.6.0 之后加入，
   见 [a2a_v1_store_message.md](a2a_v1_store_message.md)）。
   任务在执行器运行中（WORKING）再收到消息 → UnsupportedOperation。
   执行器崩溃 → `TASK_STATE_FAILED`。取消时杀掉执行进程。
   缺省执行器沿用旧行为：取最后一条用户消息的文本跑 `beamai_agent:run/2`。
5. **调用者隔离**。任务记 `owner`（认证主体：API Key 的 SHA-256 前缀，匿名为
   `anonymous`）与 `tenant`；Get / List / Cancel / Subscribe / 推送配置都按
   owner + tenant 过滤，别人的任务一律 TaskNotFound。
6. **contextId**。客户端给了就沿用；只给 taskId 时用任务的 contextId，两者不符拒绝；
   都没给就生成。`taskId` 只能由服务端生成，不存在 → TaskNotFound；终态任务再发消息
   → UnsupportedOperation。
7. **ListTasks**。按 `contextId`、`status`、`statusTimestampAfter` 过滤，按状态时间
   倒序；`pageSize` 缺省 50、范围 1～100；`pageToken` 是不透明游标（base64 偏移 +
   快照时间）；`includeArtifacts` 缺省 false（此时不出 `artifacts` 字段）；
   `nextPageToken` 恒有，末页为空串。
8. **历史**。`history` 是 Message 列表（用户消息 + 带消息的状态更新）。
   `historyLength`：未给 = 全部，0 = 不出 `history`，N = 最近 N 条。
9. **推送**。每任务最多 `max_push_configs`（缺省 10）份配置，`id` 缺省生成；
   投递 `POST url`，体为 StreamResponse，`Content-Type: application/a2a+json`，
   `Authorization: <scheme> <credentials>`（有 authentication 时），
   `X-A2A-Notification-Token: <token>`（有 token 时；1.0 正文没写 token 的传法，沿用 0.3 的头名）。指数退避重试；
   默认拒绝回环 / 私网 / 链路本地地址（`allow_private_webhooks => true` 放开，测试用）。
   能力未声明 pushNotifications → PushNotificationNotSupported。
10. **版本**。读 `A2A-Version` 头或 `?A2A-Version=` 查询参数；只实现 1.0，缺头或空值
    按 1.0 处理（2.6.0 之后的调整，2.6.0 里按规范视为 0.3 并拒绝）；明确写了支持列表
    （缺省 `[<<"1.0">>]`）之外的版本 → VersionNotSupported（data 带 supportedVersions）。
11. **扩展**。读 `A2A-Extensions`（逗号分隔）。名片里 `required = true` 而请求未声明
    → ExtensionSupportRequired。生效的扩展 URI 交给执行器，并在响应头
    `A2A-Extensions` 回显。
12. **名片**。配置给 `url`（单 JSON-RPC 接口）或 `interfaces`（完整列表）；
    `capabilities` 按实际（streaming / pushNotifications / extendedAgentCard / extensions）；
    `security_schemes`、`security_requirements` 原样声明；响应带 `ETag`、`Cache-Control`，
    支持 `If-None-Match` → 304。`extended_card` 给了才有扩展名片，且要求非匿名调用者。
    `sign => #{key => JWK 或 PEM, kid => ..., alg => ES256 | RS256 | EdDSA}` 时对名片签名。

## 兼容性

旧 API 全部换掉（线协议、`handle_json/2` 等内部入口、客户端函数签名）。
`beamai_a2a_auth`、`beamai_a2a_rate_limit`、`beamai_a2a_card_cache` 的对外 API 保留。
app 版本随 beamai_extra 发版走（由用户定），README 改写成 1.0 用法。

## 验收

- 单元：编解码往返、错误渲染、状态机、ListTasks 分页 / 过滤、推送 SSRF 闸、JCS 规范化、
  JWS 签名验签（ES256 / RS256 / EdDSA）。
- 端到端：真起 Cowboy，用本仓客户端分别走 JSON-RPC 与 REST，覆盖 11 个操作、
  阻塞 / 非阻塞、流式与订阅、input-required 多轮、版本与扩展协商、跨调用者隔离、
  推送投递到本地接收端。
- 门禁：`rebar3 xref`、`rebar3 dialyzer` 干净，根 `rebar3 eunit` 全绿。
