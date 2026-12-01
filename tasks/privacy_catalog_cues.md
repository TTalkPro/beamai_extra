# Task: beamai_privacy 2.5.0 — 类型目录、提示词规则与新的内置类型

Design: [privacy_catalog_cues.md](../designs/privacy_catalog_cues.md)

- [x] C1 `beamai_privacy_rules:catalog/0`：与 `builtin/0` 同源；每项的样例必须被认成该类型（单测）
- [x] C2 提示词规则（`cues` + `value` 形状 + `min/max`），与 prefix / regex 同表同优先级
- [x] C3 `beamai_privacy_words:compile/2` 的 `max_rules`（≤ 2048，缺省 32）
- [x] C4 新内置类型：SSN、SERIAL、HOME_USER、USER_HOST、BUCKET、CRYPTO；`enabled` 认 `network` 分组键
- [x] C4 校验：Base58Check、BIP-39（词表 `priv/bip39_english.txt`）
- [x] C5 `beamai_privacy_shape:fake/3`（随 2.5.0 一起做了）
- [x] 测试：新类型正反样例、提示词规则、目录对齐；旧测试不改即过
- [x] 门禁：xref、dialyzer、`rebar3 eunit --app=beamai_privacy`
- [ ] 发布 v2.5.0（CHANGELOG「未发布」已写；版本号与发布由仓主做）

结果：beamai_privacy 231 个测试（原有 107 个不改即过）、根目录 1181 个测试 0 失败，xref / dialyzer 干净。
