# beamai_privacy 2.5.0：类型目录、提示词规则与新的内置类型

状态：已实现（2026-12-01，C1–C5 全部，未提交；待发 v2.5.0）。起因：LiteGate 的「脱敏中心」（LiteGate `designs/D08-redaction-center.md`）要按类型逐项开关、
让用户自定义脱敏类型，并补上 magpie 有而我们没有的几类识别。仓主定：**新增的识别能力放进 beamai_privacy**（Keelson 等其他宿主也能用）。

## 1. 范围

| # | 内容 | 模块 |
|---|---|---|
| C1 | 类型目录 `catalog/0`：每个内置类型的元数据（代码、分组、缺省开关、中英文显示名、说明、例子） | beamai_privacy_rules |
| C2 | 提示词规则：「提示词 + 分隔 + 值」，值按形状取 | beamai_privacy_words |
| C3 | 用户规则条数上限可配置（缺省仍 32） | beamai_privacy_words |
| C4 | 新内置类型：SSN、SERIAL、HOME_USER、USER_HOST、BUCKET、CRYPTO | beamai_privacy_rules（+ checks） |
| C5 | 形状替身（「保留密钥格式」用）：同格式、确定性的假值 | 新模块 beamai_privacy_shape |

C1–C4 发 2.5.0（LiteGate 脱敏中心 P1 / P3 依赖它）；C5 可随 2.5.0，也可以在 LiteGate 做到 P3 时再发 2.6.0。

**兼容**：现有类型的代码、缺省开关、`class` 都不变；`enabled` 映射多认一个分组键 `network`（只管新增的网络类类型，见 C4）；
现有 `rules` 的两种写法（`prefix` / `regex`）不变。

## 2. C1 类型目录

```erlang
-spec catalog() -> [#{kind := binary(), group := secret | pii | network,
                      class := secret | pii | network,      %% enabled 映射认的分组（兼容：MAC / IP 仍是 pii）
                      default := boolean(),
                      name := #{zh := binary(), en := binary()},
                      desc := #{zh := binary(), en := binary()},
                      example := binary(),                  %% 一段会命中的样例（界面「试一试」、测试共用）
                      detector := rule | cue | heuristic}].  %% 人名启发式记为 heuristic
```

- `group` 是给界面分组用的（MAC、IP 归「网络与设备」），`class` 是 `enabled` 映射里的分组键（MAC、IP 为兼容仍是 `pii`）。
- 同一个代码有多条规则时（SECRET 有 4 条、PASSWORD 有 2 条）目录里只列一行。
- 目录与 `builtin/0` 同源（同一张表生成），加规则时不会漏。
- 测试：每一项的 `example` 必须被 `find_all/2` 认成这一类（目录与规则对得上）。

## 3. C2 提示词规则

用户规则多一种写法：

```erlang
#{cues  => [<<"工号"/utf8>>, <<"员工编号"/utf8>>, <<"Employee ID">>],
  value => digits | alnum | word | until_punct | {regex, Pattern},
  min   => 4, max => 12,                 %% 值的字符数范围（缺省 2..64）
  kind  => <<"EMPLOYEE_ID">>}
```

- **匹配**：提示词（不分大小写；拉丁字母的提示词要求左侧是词界，汉字提示词不要求）+ 分隔 + 值。
  分隔 = 任意空白与下列之一（可无）：`:` `：` `=` `#` `是` `为` `号` `编号` `为：`（中文分隔在提示词本身以「号 / 编号」结尾时不重复要求）。
- **值的形状**：
  | 形状 | 含义 |
  |---|---|
  | `digits` | 数字，允许中间的 `-` 与空格（如 `1234 5678`） |
  | `alnum` | 字母数字，允许 `-` `_` `.` `/`，至少一个数字 |
  | `word` | 一个「词」：连续的非空白、非标点（中英文都行） |
  | `until_punct` | 到下一个标点（`，。；,;` 等）或换行为止，去掉首尾空白 |
  | `{regex, P}` | 紧跟在分隔之后、按 P 锚定匹配 |
- 只遮**值**（不遮提示词）；值长度不在 `min..max` 内的不算。
- 实现：编译成一条正则（提示词交替 + 分隔 + 值的形状），命中取值那一组；与 `prefix` / `regex` 规则同一张表、同一套优先级（`finder = user`）。
- 现有的 PASSPORT / BIRTHDAY / 「密码：」规则其实就是提示词规则，内置表继续用正则写，不改。

## 4. C3 规则条数上限

`compile/1` 保留（上限 32），新增 `compile/2`：`compile(Cfg, #{max_rules => N})`，N ≤ 2048。
理由：LiteGate 允许 64 个自定义类型、每类至多 8 条正则 + 1 条提示词规则。上限仍在，防止配置把匹配拖慢；
每条正则的编译失败照旧 `{error, {bad_rule, I, Why}}`。

## 5. C4 新内置类型

| 代码 | 分组 / class | 缺省 | 认什么 | 不认什么（误报控制） |
|---|---|---|---|---|
| SSN | pii / pii | 开 | `ddd-dd-dddd`（带连字符）；或提示词「SSN / Social Security (No./Number) / 社会安全号」+ 9 位数字 | 号段 000、666、9xx；组号 00；序号 0000；不带连字符又没有提示词的 9 位数 |
| SERIAL | network / network | 开 | 提示词「序列号 / 序号 / S/N / SN / Serial (No./Number)」+ 6–32 位字母数字（可含 `-`），至少一个数字 | 纯字母；版本号形状（`v1.2.3`） |
| HOME_USER | network / network | 关 | `/home/<名>/`、`/Users/<名>/`、`C:\Users\<名>\`（也认 `/`）里的 `<名>` | `root` `Shared` `Public` `Default` `runner` `ubuntu` `admin` 等通用名（表可扩） |
| USER_HOST | network / network | 关 | 命令行语境里的 `用户@主机`：后面紧跟 `:路径`、`$`、`#`、`~`，或前面是 `ssh` / `scp` / `rsync` / `git clone`；遮整个 `用户@主机` | 邮箱（后面是 TLD、没有上述语境的交给 EMAIL）；`git@github.com` 这类服务账号 |
| BUCKET | network / network | 关 | 存储桶名：`s3:// gs:// oss:// cos:// obs:// r2:// az://` 之后的名字；`<桶>.s3[.-]<区>.amazonaws.com`、`<桶>.oss-<区>.aliyuncs.com`、`<桶>.cos.<区>.myqcloud.com`、`storage.googleapis.com/<桶>`、`<账户>.blob.core.windows.net` | 文档里的示例桶（`example-bucket`、`my-bucket`、`bucket-name`） |
| CRYPTO | secret / secret | 开 | 比特币 WIF 私钥（Base58Check，版本 0x80，51/52 字）；扩展私钥 `xprv` `tprv` `yprv` `zprv`（Base58Check，111 字）；BIP-39 助记词（12/15/18/21/24 个英文词表里的词、校验和通过）；以太坊私钥（提示词「private key / 私钥」+ `0x?` 64 位十六进制） | 地址（公开的，不遮）；校验和不过的 |

- Base58Check、BIP-39 校验和用 `crypto:hash(sha256, …)` 实现，放进 beamai_privacy_checks；BIP-39 英文词表（2048 词）放 `priv/bip39_english.txt`，首次用时载入 persistent_term。
- 以太坊地址的 EIP-55 校验要 Keccak-256（OTP 的 `sha3_256` 不是 Keccak），所以只认私钥、不认地址——地址本来也是公开信息。
- 每类都有「会命中」与「不该命中」的样例进单测；HOME_USER 的通用名表、BUCKET 的示例桶名表是数据，可在 `catalog/0` 的说明里列出。

## 6. C5 形状替身（可选，随 2.5.0 或 2.6.0）

```erlang
-spec beamai_privacy_shape:fake(Key :: binary(), Kind :: binary(), Value :: binary()) -> binary().
```

- 同一把钥匙、同一个值 ⇒ 同一个替身（HMAC 驱动），长度、字符集、已知前缀（`sk-` `ghp_` `AKIA` `xoxb-` …）、分隔位置都保持；
  不会碰巧等于原值；对有校验的格式（Luhn、身份证）生成**校验不通过**的替身，避免替身被当成真号码。
- 用处：上游模型看到的是「像真的」的值（例如它要写配置文件时格式不会乱），回复里再按映射换回。还原由宿主做（替身没有括号，宿主按字面表替换）。
- 只对密钥类、卡号类有意义；PERSON / ADDRESS 这类仍用占位符。

## 7. 测试与发布

- 单测：目录与规则对齐；提示词规则（中英文提示词、各分隔、五种值形状、长度范围、只遮值）；`compile/2` 上限；
  六类新类型的正反样例；Base58Check / BIP-39 校验；形状替身的确定性、格式保持、校验不通过。
- 兼容：现有 107 个测试不改动即通过；`find_all/2` 对旧类型的结果不变。
- 发布：beamai_extra v2.5.0（CHANGELOG 列出新类型与 `network` 分组键）。
