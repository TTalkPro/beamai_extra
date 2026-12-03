# beamai_a2a：存储接口、只回 Message、只认 1.0

接续 [a2a_v1.md](a2a_v1.md)（已随 2.6.0 发布）。三处调整（用户 2026-12-03 定）：

1. 只实现 1.0，不再有 0.3 的概念：缺 `A2A-Version` 头或空值按 1.0 处理；
2. 任务缺省放在内存，但做成**存储接口**，宿主可换持久化实现；
3. 执行器可以**只回一条 Message**（不建任务），规范允许的 `SendMessageResponse.message`。

## 1. 版本

- 缺头 / 空值 → 1.0；明确写了支持列表之外的版本（如 `0.3`）→ VersionNotSupported。
- 删掉 2.6.0 的 `default_version` 选项（它只为"缺头按 0.3"服务）。`supported_versions`
  保留，为日后 1.x 并存留口子。

## 2. 存储接口

### 接口

`beamai_a2a_store` behaviour，句柄 `{Module, State}`：

| 回调 | 说明 |
|---|---|
| `init(Opts) -> {ok, State}` | server 启动时调用（在 server 进程里） |
| `put_task(State, Record)` | 整条写入（新建或覆盖） |
| `get_task(State, Id)` | `{ok, Record}` / `{error, not_found}` |
| `list_tasks(State, Query)` | 过滤 + 排序 + 分页，返回 `{ok, Page, Total}` |
| `delete_task(State, Id)` | 连带删该任务的推送配置 |
| `put_push_config / get_push_config / list_push_configs / delete_push_config` | 推送配置，`list` 按创建顺序 |
| `terminate(State)`（可选） | server 退出时调用 |

Query：`owner`、`tenant`（调用者隔离，必须精确匹配）、`context_id`、`state`、`since`
（`status_timestamp >= since`）、`offset`、`limit`；结果按 `status_timestamp` 倒序、
同时间按 `id` 倒序。把过滤下推给存储，SQL 类实现可以直接映射成 WHERE / ORDER BY /
LIMIT。

任务记录：`id, context_id, owner, tenant, state(atom), status_message, status_timestamp,
history, artifacts, metadata, created_at, updated_at`；Message / Artifact 是线上 JSON。
`record_to_json/1`、`record_from_json/1` 给需要序列化的实现用。

缺省实现 `beamai_a2a_store_memory`：两张 public ETS 表，归 server 进程所有；
可选 `ttl`（终态记录保留时长）与 `max_tasks`（超限淘汰最早到终态的任务）。

### 写入模型：进程是载体，存储是权威

- **单写者**：一个任务只有它自己的任务进程写 `put_task`，每次变化（状态、history、
  产物）整条写穿。不需要乐观锁。
- **推送配置**由操作层写；写完通知活着的任务进程重读缓存（`refresh_push_configs/1`）。
- 写失败只记日志，不打断任务（内存状态仍正确）；宿主若要求强一致，可在实现里重试或
  让 `put_task` 自己阻塞到成功。

### 进程退休与重建

- 终态任务进程在 `task_retention`（缺省 60 s）后退出；停在中断态、无订阅者、无执行器的
  进程在 `task_idle_timeout`（缺省 5 min）后退出。记录留在存储里。
- server 只记"活着的"进程。读操作（GetTask / ListTasks / 推送配置读）走存储；
  推进操作（续接、取消、订阅）调 `beamai_a2a_server:activate/3`：活着就用，
  否则按记录重建进程。终态记录不重建（取消返回 TaskNotCancelable、订阅返回
  UnsupportedOperation、续接返回 UnsupportedOperation）。
- **孤儿**：记录停在 SUBMITTED / WORKING 而进程不在（执行器随旧进程 / 旧节点丢了），
  重建时置 FAILED（消息"task was interrupted: the agent restarted"）。GetTask 读到这类
  记录时也会触发一次重建，让它落定。
- 重建并发：经 server 串行化，同一任务不会起两个进程。

### 推送投递

`beamai_a2a_push` 只管投递：任务进程缓存自己的配置，每个事件调用
`deliver(TaskId, Configs, Payload)`；每份配置一个投递进程保证顺序，空闲一分钟退出。
配置 CRUD 与上限检查、SSRF 闸在操作层。

## 3. 只回 Message

### 规范依据

`SendMessage` 的结果是 `SendMessageResponse`（`task` 或 `message` 二选一）；
流式下"只有一个 Message 然后关流"是合法的流形态。适合简单问答：没有任务可查、可取消、
可订阅。

### 难点

执行器先跑才知道要不要任务；而流式、推送、取消都需要任务。若先建任务再决定，
就会留下多余的任务记录；若先跑执行器再建任务，执行器又用不了任务的流式事件。

### 方案：临时任务

新任务在**有等待方**时（阻塞或流式，且请求没带推送配置）以临时身份起跑：

| 阶段 | 行为 |
|---|---|
| 临时 | 不登记到 server、不写存储、不对外发事件；执行器照常拿到任务进程 |
| 静默吸收 | 临时阶段里不带消息的非终态变化（典型是执行器包装层的 WORKING）只改内存状态 |
| 提交 | 首个对外可见的动作触发：带消息的状态、中断态 / 终态、产物、阻塞等待超时、执行器结束却没给结论。提交 = 登记 + 写存储 + 向订阅者发 `task` 事件（快照），之后照常发事件 |
| 作答 | 执行器在临时阶段返回 `{message, Content}` → 向订阅者发 `message` 事件，任务进程结束，不留记录 |

执行器 API 不变：仍是同一个任务 pid，`working/2`、`add_artifact/2` 等照用；
返回值新增 `{message, Content}`（文本 / Part / Part 列表 / Message）。

### 各场景结果

| 场景 | 结果 |
|---|---|
| 阻塞，执行器直接 `{message, M}` | `{"message": M}`，ListTasks 看不到任何任务 |
| 流式，执行器直接 `{message, M}` | 单个 `{"message": M}` 事件后关流 |
| 执行器先发了带消息的进度 / 产物，再 `{message, M}` | 任务已提交 → 以 M 为状态消息置 COMPLETED |
| `returnImmediately` / 带推送配置 / 续接已有任务 | 任务一开始就已提交，`{message, M}` 同上退化为 COMPLETED |
| 阻塞等待超时 | 提交临时任务并返回它（WORKING）；执行器之后再回 Message 也只是完成该任务 |
| 等待方（请求进程）退出（客户端断开） | 临时任务连同执行器结束——没人拿得到它的 ID |
| 执行器崩溃 | 提交并置 FAILED（失败要可见） |

Message 带 `contextId`（新生成或客户端给的），不带 `taskId`。

### 为什么不用静态开关

另一种做法是 server 配一个"只回 Message 模式"。但是否需要任务往往取决于请求本身
（同一个 Agent，简单问题直接答，复杂问题开任务），由执行器逐次决定更贴合规范本意，
也不增加配置项。

## 验收

- 存储：内存实现的 CRUD / 查询 / 排序分页 / ttl / max_tasks / 推送配置顺序与级联删除；
  记录 JSON 往返。
- 重建：终态任务进程退休后仍可 Get / List；中断态任务空闲退休后续接能重建并完成；
  推送配置在进程退休后仍可读；孤儿记录读取时置 FAILED。
- 只回 Message：阻塞 / 流式两种绑定端到端拿到 message；先发进度再回 Message → 完成；
  returnImmediately 退化；超时提交；等待方退出时临时任务结束。
- 版本：缺头按 1.0；`A2A-Version: 0.3` → VersionNotSupported。
