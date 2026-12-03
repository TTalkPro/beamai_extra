# Task: beamai_a2a 存储接口、只回 Message、只认 1.0

Design: [a2a_v1_store_message.md](../designs/a2a_v1_store_message.md)

- [x] M1 版本：缺头 / 空值按 1.0，删 `default_version`
- [x] M2 存储接口 `beamai_a2a_store` + 内存实现 `beamai_a2a_store_memory`（ttl / max_tasks）
- [x] M3 任务进程写穿存储、从记录重建、孤儿置 FAILED、终态 / 中断空闲退休
- [x] M4 server 只记活进程；`lookup/3`（活进程或记录）、`activate/3`（按需重建）
- [x] M5 操作层：读走存储、推进走 activate；ListTasks 下推给存储；推送配置进存储
- [x] M6 推送模块改为只投递，任务进程缓存配置
- [x] M7 临时任务：静默吸收、提交、`reply_message/2`、等待方退出即结束
- [x] M8 执行器返回 `{message, Content}`；流式 / 阻塞对 `message` 事件的处理
- [x] M9 测试：存储、重建、只回 Message（进程内 + 两种绑定端到端）、版本
- [x] M10 文档：README / README_EN、a2a_v1.md 交叉引用、TASK.md
