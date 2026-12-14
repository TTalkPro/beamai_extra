# beamai_a2a — A2A 1.0

[English](README_EN.md) | 中文

[Agent2Agent（A2A）协议](https://a2a-protocol.org/latest/specification/) **1.0** 的
Erlang 实现：服务端 + 客户端，支持 JSON-RPC 2.0 与 HTTP+JSON（REST）两种绑定。

## 特性

- 1.0 数据模型：Task / Message / Part（text、raw、url、data）/ Artifact，
  枚举 `TASK_STATE_*`、`ROLE_*`，ISO 8601 时间戳
- 全部 11 个操作：`SendMessage`、`SendStreamingMessage`、`GetTask`、`ListTasks`、
  `CancelTask`、`SubscribeToTask`、推送配置的增删查列、`GetExtendedAgentCard`
- 阻塞 / 非阻塞（`returnImmediately`）发送，SSE 流式与断线重订阅
- 任务状态机含中断态（`INPUT_REQUIRED` / `AUTH_REQUIRED`）与多轮续接
- 推送通知：每任务多份配置，投递 StreamResponse，认证头 + token，重试，SSRF 闸
- 名片：`/.well-known/agent-card.json`、`supportedInterfaces`、扩展名片、ETag / 304、
  JWS 签名（JCS 规范化，ES256 / RS256 / EdDSA）
- `A2A-Version` 协商、`A2A-Extensions` 与必需扩展、多租户 `tenant`
- 调用者隔离：任务按认证主体 + tenant 划分，别人的任务一律 TaskNotFound
- 存储接口：任务与推送配置经 `beamai_a2a_store` 读写，缺省内存实现，可换持久化
- 执行器可只回一条 Message（不建任务），也可开任务做流式与多轮
- 错误码 -32001～-32009 + `google.rpc.ErrorInfo`；REST 错误体为 `google.rpc.Status`
- API Key 认证与限流（沿用 `beamai_a2a_auth` / `beamai_a2a_rate_limit`）

只实现 1.0（缺 `A2A-Version` 头按 1.0 处理）。不包含：gRPC 绑定、0.3 线协议兼容。

## 快速开始：服务端

```erlang
%% 1. 起一个常驻 server（一个 server = 一个对外 Agent）
{ok, _} = beamai_a2a_server:start_link(#{
    name => echo_agent,
    card => #{
        name => <<"Echo">>,
        description => <<"Echoes your message">>,
        interfaces => [
            #{url => <<"https://agent.example.com/a2a">>, binding => jsonrpc},
            #{url => <<"https://agent.example.com/a2a/rest">>, binding => http_json}
        ]
    },
    executor => fun(#{message := Msg}) ->
        {ok, <<"echo: ", (beamai_a2a_convert:message_text(Msg))/binary>>}
    end
}),

%% 2. 挂到 Cowboy
Routes = beamai_a2a_cowboy_handler:routes(echo_agent, #{}),
%% => GET  /.well-known/agent-card.json
%%    POST /a2a                         （JSON-RPC）
%%    *    /a2a/rest/...                （HTTP+JSON）
Dispatch = cowboy_router:compile([{'_', Routes}]),
{ok, _} = cowboy:start_clear(a2a, [{port, 8080}], #{env => #{dispatch => Dispatch}}).
```

不用 Cowboy 时，用框架无关的 `beamai_a2a_http_handler:handle/2`
（入参是 `#{method, path, query, headers, body}`，返回 `{reply, ...}` 或
`{stream, ...}` + `next_chunk/1`）。进程内也可以直接调操作层：

```erlang
{ok, #{<<"task">> := Task}} =
    beamai_a2a_handler:call(echo_agent, send_message,
                            #{<<"message">> => beamai_a2a_convert:text_message(user, <<"hi">>)}).
```

### server 选项

| 选项 | 缺省 | 说明 |
|---|---|---|
| `card` | 取 `agent_config` | 名片配置，见 `beamai_a2a_card:generate/2` |
| `extended_card` | 无 | 认证后可见的扩展名片（覆盖 `card` 的字段） |
| `executor` | beamai_agent | `fun(Ctx) -> Result` 或 `{Module, Arg}` |
| `agent_config` | `#{}` | 缺省执行器传给 `beamai_agent:new/1` 的配置 |
| `streaming` / `push_notifications` | `true` | 能力开关 |
| `store` | `{beamai_a2a_store_memory, #{}}` | 存储实现，见下文 |
| `supported_versions` | `[<<"1.0">>]` | 接受的 `A2A-Version`（缺头按 1.0） |
| `blocking_timeout` | `60000` | 阻塞 `SendMessage` 最长等待（毫秒） |
| `task_retention` | `60000` | 终态任务进程在内存里留多久（毫秒）；记录仍在存储 |
| `task_idle_timeout` | `300000` | 中断态、无人订阅的任务进程多久后退休（续接时从存储重建） |
| `max_push_configs` | `10` | 每任务推送配置上限 |
| `allow_private_webhooks` | `false` | 允许推送到回环 / 私网地址（仅测试） |

### 执行器

```erlang
%% Ctx = #{task, task_id, context_id, message, history, extensions,
%%         tenant, owner, metadata, accepted_output_modes}
Executor = fun(#{task := T, message := Msg}) ->
    case beamai_a2a_convert:message_text(Msg) of
        <<>> ->
            {input_required, <<"请说点什么">>};
        Text ->
            %% 流式中间结果：直接操作任务进程
            ok = beamai_a2a_task:working(T, <<"处理中…">>),
            Chunk = beamai_a2a_convert:new_artifact(<<"第一段">>, #{artifact_id => <<"a1">>}),
            ok = beamai_a2a_task:append_artifact(T, Chunk, false, false),
            ok = beamai_a2a_task:append_artifact(
                   T, Chunk#{<<"parts">> => [beamai_a2a_convert:text_part(Text)]}, true, true),
            ok = beamai_a2a_task:complete(T, undefined),
            ok
    end
end.
```

| 返回 | 效果 |
|---|---|
| `{ok, Content}` | Content（文本 / Part / Part 列表 / Artifact）作为产物，置 `COMPLETED` |
| `{message, Content}` | 只回一条 Message，不建任务（见下文） |
| `{input_required, Q}` / `{auth_required, X}` | 置中断态，Q / X 写进状态消息 |
| `{rejected, R}` / `{error, R}` | 置 `REJECTED` / `FAILED` |
| `ok` | 执行器自己管状态 |

执行器在独立进程里跑：崩溃 → `FAILED`；`CancelTask` 会杀掉它。
任务处于 `WORKING`（执行器还在跑）时再发消息返回 UnsupportedOperation。

### 缺省执行器的 HITL：暂停存 pause_store，同一任务回话续跑

缺省执行器每条消息新建一个 agent 跑 `beamai_agent:run/2`，进程里**不留状态**。agent
停在中断上（`interrupt_tools`、`on_tool_call` 返回 interrupt、工具确认
`requires_confirmation` / `confirmation`、`on_env_error => pause`）时，暂停快照存进
`pause_store`，key 是 `a2a-task:<taskId>`（见 `beamai_a2a_pause`），任务置
`INPUT_REQUIRED`，状态消息列出待处理的调用。客户端带同一个 taskId 回话（approve /
reject，或 data Part 决定）后，执行器从 store 认领快照续跑 —— 用的是新建的 agent，
所以配持久 store（`beamai_pause_store_dets`）时换了进程 / 节点重启后照样接得上。

pause_store 的来源依次是：执行器选项 `pause_store`、`agent_config` 里的 `pause_store`、
`beamai_a2a` 应用起的进程内 ETS 存储（`beamai_a2a_pause_store`）。

```erlang
%% 跨重启续跑（DETS 存储进程由宿主监督树起）
{ok, _} = beamai_pause_store_dets:start_link(my_a2a_pauses, #{file => "pauses.dets"}),
Exec = beamai_a2a_executor:default_executor(
         AgentConfig, #{pause_store => beamai_pause_store_dets:handle(my_a2a_pauses)}),
{ok, _} = beamai_a2a_server:start_link(#{card => Card, executor => Exec}).
```

**回话里的决定**（`beamai_a2a_pause:decision/1`）：

| 回话 | 决定 |
|---|---|
| data Part `{"approve": true \| false}` | 批准 / 拒绝 |
| data Part `{"decision": "approve" \| "reject" \| "reply"}` | 同名动作 |
| data Part 另带 `"reason"` / `"args"` / `"reply"` | 拒绝理由 / 批准时换参数 / 答复文本 |
| data Part `{"decisions": {"<toolCallId>": true \| false \| {...}}}` | 确认暂停逐个调用的决定 |
| 文本 approve / approved / yes / y / ok / 同意 / 批准 / 可以 | 批准 |
| 其他文本 | 拒绝；不是 reject / no 这类关键词时整段文本当拒绝理由 |

三种暂停各自的落法：**审批**批准 ⇒ 执行被中断的工具（`args` 换参数），拒绝 ⇒
「已拒绝执行[：理由]」交给模型，`reply` ⇒ 答复文本即工具结果；**确认**（整批停下）每个
待确认调用取 `decisions` 里自己的那条，没有的用整体决定，再走 `beamai_agent:confirm/2`；
**环境**（`on_env_error => pause`）批准 ⇒ 重跑失败的调用，其余 ⇒ 原错误交给模型。

显式给 `pause_store => none`，或一个都没有（应用没起），或 Ctx 里没有 taskId 时，回到无状态
的老行为：中断返回 `{error, {agent_interrupted, InterruptType}}`，任务置 `FAILED` ——
**不伪装成 `INPUT_REQUIRED`**，接不上的暂停不该让客户端去回话。

需要完全自定义（自己的 agent 生命周期、自己的续跑语义）时，请写自定义执行器：agent 配
`pause_store` 与 `conversation_id`（如取 `context_id`），中断时返回 `{input_required, Q}`，
下一条消息到来时用 `beamai_agent:resume/3`（确认暂停用 `beamai_agent:confirm/3`）续跑。

### 只回 Message

```erlang
executor => fun(#{message := Msg}) ->
    case beamai_a2a_convert:message_text(Msg) of
        <<"ping">> -> {message, <<"pong">>};          %% 简单问答：客户端拿到 {"message": ...}
        _ -> {ok, do_long_work()}                       %% 其余开任务
    end
end
```

新任务在阻塞 / 流式下先以"临时任务"起跑：不登记、不入库、不对外发事件。执行器一旦发了
带消息的状态、产物、中断态或终态，任务就正式提交（之后 `{message, M}` 只是以 M 完成任务）；
没有就直接返回 `{message, ...}` 时，客户端得到一条 Message，服务端不留记录。
`returnImmediately`、请求带推送配置、续接已有任务时任务一开始就已提交。
阻塞等待超时会提交临时任务并返回它。

### 存储

任务与推送配置都经 `beamai_a2a_store` 读写；任务进程只是运行载体，每次变化整条写穿存储。
终态 / 空闲的任务进程会退休，之后的查询直接读存储，续接 / 取消 / 订阅时按记录重建进程；
记录停在 SUBMITTED / WORKING 而进程已不在（例如节点重启）时，重建会把它置为 FAILED。

```erlang
%% 缺省：内存（ETS，随 server 退出消失），可设终态记录保留期与上限
store => {beamai_a2a_store_memory, #{ttl => 86400000, max_tasks => 10000}}

%% 自定义持久化：实现 beamai_a2a_store behaviour
-module(my_pg_store).
-behaviour(beamai_a2a_store).
-export([init/1, put_task/2, get_task/2, list_tasks/2, delete_task/2,
         put_push_config/3, get_push_config/3, list_push_configs/2, delete_push_config/3]).
%% put_task 收到的记录可用 beamai_a2a_store:record_to_json/1 转成纯 JSON 存储
```

`list_tasks/2` 的查询条件（owner / tenant / contextId / state / since / offset / limit）
直接交给实现，SQL 类存储可映射成 WHERE / ORDER BY / LIMIT。详见
[designs/a2a_v1_store_message.md](../../designs/a2a_v1_store_message.md)。

### 认证与限流

启动 `beamai_a2a` 应用后，`beamai_a2a_auth`、`beamai_a2a_rate_limit` 随监督树起来
（认证缺省开启）。配置方式不变：

```erlang
{ok, _} = beamai_a2a_auth:add_key(<<"sk-...">>, #{name => <<"prod">>}).
```

认证主体决定任务归属：带 Key 的调用者只能看到自己的任务。名片里的
`securitySchemes` / `securityRequirements` 请按实际认证方式声明，例如：

```erlang
card => #{...,
    security_schemes => #{<<"bearer">> =>
        #{<<"httpAuthSecurityScheme">> => #{<<"scheme">> => <<"Bearer">>}}},
    security_requirements => [#{<<"schemes">> => #{<<"bearer">> => #{<<"list">> => []}}}]}
```

### 名片签名

```erlang
card => #{..., sign => #{key => PrivateKeyPem, kid => <<"2026-12">>}}
%% 验证（客户端）
ok = beamai_a2a_card_sign:verify(Card, #{<<"2026-12">> => PublicKeyPem}).
```

密钥可以是 PEM、`public_key` 记录或 JWK（EC P-256 / OKP Ed25519 / RSA）。

## 快速开始：客户端

```erlang
%% 发现名片并按名片顺序挑选双方都支持的接口
{ok, C} = beamai_a2a_client:connect(<<"https://agent.example.com">>, #{api_key => <<"sk-...">>}),

{ok, #{<<"task">> := T}} = beamai_a2a_client:send_message(C, beamai_a2a_client:text_message(<<"hi">>)),

%% input-required 续接
{ok, _} = beamai_a2a_client:send_message(C, beamai_a2a_client:text_message(<<"Ada">>),
                                         #{task_id => maps:get(<<"id">>, T)}),

%% 流式：回调收到每个 StreamResponse，返回聚合后的任务
{ok, #{<<"task">> := Final}} =
    beamai_a2a_client:send_streaming_message(C, Msg, fun(Ev) -> io:format("~p~n", [Ev]) end),

%% 其余操作
beamai_a2a_client:get_task(C, Id, #{history_length => 10}),
beamai_a2a_client:list_tasks(C, #{context_id => Ctx, status => working, page_size => 20}),
beamai_a2a_client:cancel_task(C, Id),
beamai_a2a_client:subscribe_to_task(C, Id, Callback),
beamai_a2a_client:create_push_config(C, Id, #{<<"url">> => Hook, <<"token">> => Tok}),
beamai_a2a_client:get_extended_agent_card(C).
```

直接指定端点：`beamai_a2a_client:new(<<"https://host/a2a/rest">>, #{binding => http_json})`。
错误统一为 `{error, {a2a_error, Type, Message, Metadata}}` 或 `{error, {transport, Reason}}`。

## 模块

| 模块 | 职责 |
|---|---|
| `beamai_a2a_server` | 注册表：名片、执行器配置、任务注册（不处理请求本身） |
| `beamai_a2a_handler` | 11 个操作（绑定无关，在调用者进程里执行） |
| `beamai_a2a_task` | 任务进程：状态机、历史、产物分块、订阅事件、执行器生命周期 |
| `beamai_a2a_executor` | 执行器契约与缺省 beamai_agent 执行器 |
| `beamai_a2a_store` / `beamai_a2a_store_memory` | 存储接口与内存实现 |
| `beamai_a2a_push` | 推送投递（配置在存储里） |
| `beamai_a2a_http_handler` | HTTP 层（框架无关）：版本 / 扩展 / 认证 / 限流 / 绑定分派 / SSE |
| `beamai_a2a_rest` | HTTP+JSON 路由 |
| `beamai_a2a_cowboy_handler` | Cowboy 适配器 |
| `beamai_a2a_jsonrpc` | JSON-RPC 方法名、响应与 SSE 帧 |
| `beamai_a2a_convert` | 1.0 JSON 编解码与便捷构造 |
| `beamai_a2a_types` | 枚举、时间戳、协议常量 |
| `beamai_a2a_errors` | 错误表与渲染 |
| `beamai_a2a_card` / `beamai_a2a_card_sign` / `beamai_a2a_card_cache` | 名片生成、签名、远程名片缓存 |
| `beamai_a2a_client` | 客户端 |
| `beamai_a2a_middleware` / `beamai_a2a_auth` / `beamai_a2a_rate_limit` | 认证与限流 |

设计说明见 [designs/a2a_v1.md](../../designs/a2a_v1.md) 与
[designs/a2a_v1_store_message.md](../../designs/a2a_v1_store_message.md)。

## 从旧版本迁移

旧实现是 0.2/0.3 之前的写法，线协议整体换掉：

| 旧 | 新 |
|---|---|
| `message/send`、`tasks/get` … | `SendMessage`、`GetTask` …（PascalCase） |
| `{"kind": "text", "text": ...}` | `{"text": ...}`（无 kind） |
| `"completed"`、`"user"` | `"TASK_STATE_COMPLETED"`、`"ROLE_USER"` |
| `/.well-known/agent.json`、`url` + `protocolVersion` | `/.well-known/agent-card.json`、`supportedInterfaces[]` |
| `beamai_a2a_server:handle_json/2` 等 | `beamai_a2a_http_handler:handle/2` 或 `beamai_a2a_handler:call/3` |
| Cowboy 路由状态 `#{agent_config => ...}`（每请求新起 server） | `beamai_a2a_cowboy_handler:routes(Server, Opts)`（常驻 server） |
| `request_input/3`、`complete_task/3` | 执行器返回值，或 `beamai_a2a_task:request_input/2`、`complete/2` |
| 带 contextId 自动续接 input-required 任务 | 续接必须带 `taskId`（规范要求） |
