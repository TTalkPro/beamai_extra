# Task: 隐私脱敏与命令沙盒

Design: [privacy_sandbox.md](../designs/privacy_sandbox.md)

## beamai_privacy

- [x] 占位符（HMAC-SHA256 → base32 8 位）与钥匙存处（文件 0600 / 宿主函数，读失败不重生成）
- [x] 内存映射表（LRU 淘汰一半）+ 已知值多模式匹配
- [x] 内置规则 18 条 + 校验位（Luhn、身份证、IBAN、日期）
- [x] 用户词 / 用户规则 / 从不脱敏（汉字算词界，厂商 key 不可放行）
- [x] 中文人名启发式
- [x] 合并去重叠、动作 mask / warn / block、只记形状的汇总、preview
- [x] 容错还原（括号变形、URL / HTML / JSON 转义）+ 流式扣留（手写 partial 状态机）
- [x] llama.cpp 识别器：json_schema 约束、分块、误报过滤、单槽排队、SHA-256 缓存、时限后台续读、出错即拦
- [x] beamai filter：around_chat 遮 / 还原、按位置豁免、token_transform
- [x] eunit 103 个

## beamai_sandbox

- [x] 词法路径、git 风格 glob、文件系统探查（stat / realpath / access 近似）
- [x] 条目式策略与判定（可写根、受保护名、gitdir 指针、deny glob）
- [x] bwrap 参数生成（挂载次序、遮罩文件、合成挂载点）
- [x] bwrap 探测（找可信 bwrap、user namespace、挂 proc 预检、WSL1）与请求改写
- [x] 登记处进程（合成挂载点计数、遮罩文件、探测缓存）
- [x] 执行：stdin EOF、头尾截断、超时杀进程树
- [x] 审批策略 / 要求 / 会话缓存 / 拒判 / 环境标记
- [x] 编排器（审批 → 沙盒 → 拒判 → 再审批 → 裸跑重试；有 deny 永不裸跑）
- [x] 进程内路径守卫、沙盒版 shell_execute、文件工具守卫
- [x] eunit 92 个（含真 bwrap 端到端）

## 门禁

- [x] `rebar3 xref`、`rebar3 dialyzer` 干净
- [x] 根目录 `rebar3 eunit` 全过（1053 tests / 0 failures）
- [ ] 真机 llama-server 用例（`BEAMAI_LLAMA_URL`）：.13 上没有编好的 llama-server，未跑

## 不做

- Windows 沙盒、Landlock、网络代理（proxied）、进程加固——都依赖原生件
- 模型内嵌（只走 llama.cpp HTTP）
