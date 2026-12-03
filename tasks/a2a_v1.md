# Task: beamai_a2a 升级到 A2A 1.0

Design: [a2a_v1.md](../designs/a2a_v1.md)

- [x] V1 数据模型：types（枚举 / 时间戳）、convert（proto JSON 编解码与校验）
- [x] V2 错误：errors 模块（错误表、JSON-RPC data、google.rpc.Status），jsonrpc 跟进
- [x] V3 任务进程：Message 历史、产物 append / lastChunk、订阅者扇出、owner / tenant
- [x] V4 执行器：fun / {M, A} 契约、缺省 beamai_agent 执行器、崩溃与取消
- [x] V5 server 注册表 + handler 11 个操作（阻塞 / 非阻塞、ListTasks、隔离）
- [x] V6 推送：多配置 CRUD、StreamResponse 投递、认证头、重试、SSRF 闸
- [x] V7 名片：1.0 结构、扩展名片、ETag；card_sign（JCS + JWS）
- [x] V8 HTTP：http_handler（版本 / 扩展 / 认证 / 限流）、JSON-RPC 绑定、REST 绑定、SSE
- [x] V9 Cowboy 适配器：常驻 server、routes/2、SSE 循环
- [x] V10 客户端：两种绑定、接口选择、流式、全部操作；card_cache 跟进
- [x] V11 测试：单元 + 真 Cowboy 端到端（两种绑定）
- [x] V12 文档：README / README_EN、app.src、TASK.md；xref / dialyzer / eunit
