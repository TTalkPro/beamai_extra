%%%-------------------------------------------------------------------
%%% @doc 内置识别规则与类型目录（规则与校验口径来自 yetone/magpie
%%% `internal/redact'，MIT；2.5.0 起有类型目录与六类新类型，设计见
%%% designs/privacy_catalog_cues.md）。
%%%
%%% ═══ 一张表 ═══ `table/0' 每项是一个类型：代码、分组、开关分组（class）、缺省、
%%% 中英文显示名与说明、样例、识别方式，以及它的规则。`builtin/0'（规则，顺序 =
%%% 同起点同长时的先后）与 `catalog/0'（类型目录，给界面用）都从这张表生成。
%%%
%%% ═══ 一条规则 ═══ `#{re => {缓存键, 正则}, group（值在第几组，缺省 0）,
%%% ok => fun(Value) -> boolean()（值校验）, at => fun(Text, S, E) -> boolean()
%%% （上下文校验）}'，或 `#{find => fun(Text) -> [{S, E}]}'（正则表达不了的，
%%% 如 BIP-39 助记词：在一串词里找出校验和正确的那一段）。
%%%
%%% ═══ 开关 ═══ 三个分组可整组开关（secret：密钥、口令、令牌、钱包；pii：邮箱、
%%% 证件、手机、银行卡……；network：序列号、主目录用户名、用户名和主机名、云存储桶），
%%% 单个类型也能开关：`#{secret => false, <<"IP">> => true}'，类型级优先，其次分组，
%%% 再其次类型自己的缺省。⚠ 为兼容，MAC、IP 的开关分组仍是 pii（目录里归 network 组）。
%%%
%%% ⚠ 规则只认**确定的**东西（有前缀、有校验位、有提示词）；人名 / 地址交给
%%% 模型识别器（beamai_privacy_llama）与中文人名启发式（beamai_privacy_zhname），
%%% 目录里也列出这两类（detector = heuristic / model），但 `builtin/0' 里没有它们的规则。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_privacy_rules).

-export([builtin/0, catalog/0, find_all/2, vendor_key/1]).

-type rule() :: #{kind := binary(), class := secret | pii | network, default := boolean(),
                  re => {term(), iodata()}, group => non_neg_integer(),
                  ok => fun((binary()) -> boolean()),
                  at => fun((binary(), non_neg_integer(), non_neg_integer()) -> boolean()),
                  find => fun((binary()) -> [{non_neg_integer(), non_neg_integer()}])}.
-type entry() :: #{kind := binary(), group := secret | pii | network, class := secret | pii | network,
                   default := boolean(), detector := rule | cue | heuristic | model,
                   name := #{zh := binary(), en := binary()}, desc := #{zh := binary(), en := binary()},
                   example := binary()}.
-export_type([rule/0, entry/0]).

-define(VENDOR_KEY_RE,
        "(?<![A-Za-z0-9_\\-])(?:sk-(?:ant-|proj-|or-)?[A-Za-z0-9_\\-]{20,}|ghp_[A-Za-z0-9]{36}"
        "|github_pat_[A-Za-z0-9_]{22,}|glpat-[A-Za-z0-9_\\-]{20,}|AIza[0-9A-Za-z_\\-]{35}"
        "|xox[abprs]-[A-Za-z0-9\\-]{10,}|sk_live_[A-Za-z0-9]{20,}|(?:AKIA|ASIA)[A-Z0-9]{16}"
        "|hf_[A-Za-z0-9]{30,}|gsk_[A-Za-z0-9]{40,}|xai-[A-Za-z0-9]{40,}|npm_[A-Za-z0-9]{36}"
        "|pypi-[A-Za-z0-9_\\-]{50,}|ark-[A-Za-z0-9\\-]{20,}|dop_v1_[a-f0-9]{64})(?![A-Za-z0-9_\\-])").
-define(B58C, "1-9A-HJ-NP-Za-km-z").

%%====================================================================
%% API
%%====================================================================

%% @doc 整串是一个厂商 key 的形状（「从不脱敏」不许放行它）
-spec vendor_key(binary()) -> boolean().
vendor_key(Value) ->
    MP = beamai_privacy_text:rx(vendor_key_whole, "^" ?VENDOR_KEY_RE "$"),
    re:run(Value, MP) =/= nomatch.

%% @doc 内置规则（顺序 = 同起点同长时的先后）
-spec builtin() -> [rule()].
builtin() ->
    [R#{kind => K, class => C, default => D}
     || #{kind := K, class := C, default := D, rules := Rs} <- table(), R <- Rs].

%% @doc 类型目录（每个内置类型一项，顺序即界面上的顺序）
-spec catalog() -> [entry()].
catalog() ->
    [maps:remove(rules, T) || T <- table()].

%% @doc 正文 ⇒ 全部内置命中（未去重叠）。Enabled 见模块头（#{} = 全按缺省）
-spec find_all(binary(), map()) -> [beamai_privacy_mask:span()].
find_all(<<>>, _Enabled) -> [];
find_all(Text, Enabled) ->
    lists:append([rule_hits(Text, R) || R <- builtin(), rule_on(Enabled, R)]).

%%====================================================================
%% 类型表
%%====================================================================

u(S) -> unicode:characters_to_binary(S).

t(Kind, Group, Class, Default, Detector, {NameZh, NameEn}, {DescZh, DescEn}, Example, Rules) ->
    #{kind => Kind, group => Group, class => Class, default => Default, detector => Detector,
      name => #{zh => u(NameZh), en => u(NameEn)}, desc => #{zh => u(DescZh), en => u(DescEn)},
      example => u(Example), rules => Rules}.

table() ->
    [%% ── 密钥 ──
     t(<<"PRIVATE_KEY">>, secret, secret, true, rule, {"私钥（PEM）", "Private key (PEM)"},
       {"-----BEGIN … PRIVATE KEY----- 到 END 的整段", "Whole PEM block from BEGIN … PRIVATE KEY to END"},
       "-----BEGIN RSA PRIVATE KEY-----\nMIIBOgIBAAJBAKj34GkxFhD90vcNLYLInFEX6Ppy1tPf9Cnzj4p4WGeKLs1Pt8Qu\n-----END RSA PRIVATE KEY-----",
       [#{re => {private_key,
                 "-----BEGIN (?:RSA |EC |DSA |OPENSSH |ENCRYPTED |PGP )?PRIVATE KEY(?: BLOCK)?-----[\\s\\S]+?"
                 "-----END (?:RSA |EC |DSA |OPENSSH |ENCRYPTED |PGP )?PRIVATE KEY(?: BLOCK)?-----"}}]),
     t(<<"API_KEY">>, secret, secret, true, rule, {"API Key", "API key"},
       {"各家 API Key 的固定前缀：sk-、ghp_、AIza、AKIA、xoxb-、hf_ 等", "Vendor key prefixes: sk-, ghp_, AIza, AKIA, xoxb-, hf_ and more"},
       "key sk-ant-abcdefghijklmnopqrstuvwx",
       [#{re => {vendor_key, ?VENDOR_KEY_RE}}]),
     t(<<"JWT">>, secret, secret, true, rule, {"JWT 令牌", "JWT"},
       {"三段 base64url、以 eyJ 开头的令牌", "Three base64url segments starting with eyJ"},
       "eyJhbGciOiJIUzI1.eyJzdWIiOiIxMjM0.abcdefghijk",
       [#{re => {jwt, "(?<![A-Za-z0-9_\\-])eyJ[A-Za-z0-9_\\-]{8,}\\.eyJ[A-Za-z0-9_\\-]{8,}\\.[A-Za-z0-9_\\-]{8,}"}}]),
     t(<<"PASSWORD">>, secret, secret, true, rule, {"口令", "Password"},
       {"URL 里的口令（user:口令@host）、「密码 / 口令：」后面的值", "Password in URLs (user:pass@host) or after 密码 / パスワード cues"},
       "postgres://admin:s3cretpw@db:5432/x",
       [#{group => 1, re => {url_password, "(?i)\\b[a-z][a-z0-9+.\\-]*://[^\\s:/@]+:([^\\s@/]{3,})@"}},
        #{group => 1, ok => fun real_secret/1,
          re => {cjk_password,
                 "(?:密码|口令|密钥|秘钥|令牌|パスワード|비밀번호)\\s*(?:[:：]|为|是|は|는)\\s*([^\\s，。；,;、]{4,})"}}]),
     t(<<"SECRET">>, secret, secret, true, rule, {"机密值", "Secret value"},
       {"password= / token= / api_key= 的值、*_KEY / *_TOKEN 环境变量、Authorization 与 Cookie 头",
        "Values of password= / token= / api_key=, *_KEY / *_TOKEN env vars, Authorization and Cookie headers"},
       "password=hunter2xyz",
       [#{group => 1, ok => fun real_secret/1,
          re => {kv_secret,
                 "(?i)\\b(?:password|passwd|pwd|secret|token|api[_\\-]?key|access[_\\-]?key|client[_\\-]?secret"
                 "|credentials?)\\b[\"']?\\s*[:=]\\s*[\"']?([^\\s\"',;]{6,})"}},
        #{group => 1, ok => fun real_secret/1,
          re => {env_secret, "\\b[A-Z][A-Z0-9_]*(?:_KEY|_SECRET|_TOKEN|_PASSWORD|_PASS)\\s*=\\s*[\"']?([^\\s\"']{6,})"}},
        #{group => 1,
          re => {authorization,
                 "(?i)\\b(?:proxy-)?authorization\\s*:\\s*(?:bearer|basic|token)?\\s*([A-Za-z0-9._~+/=\\-]{8,})"}},
        #{group => 1, re => {cookie, "(?i)\\bcookie\\s*:\\s*([^\\r\\n]{8,})"}}]),
     t(<<"CRYPTO">>, secret, secret, true, rule, {"加密钱包私钥", "Crypto wallet secret"},
       {"比特币 WIF 私钥、扩展私钥（xprv 等）、BIP-39 助记词、「私钥」后面的以太坊私钥；都要过校验，地址不算",
        "Bitcoin WIF keys, extended private keys (xprv …), BIP-39 mnemonics, Ethereum private keys after a cue; checksums required, addresses are not masked"},
       "wif 5HueCGU8rMjxEXxiPuD5BDku4MkFqeZyd4dZ1jvhTVqvbTLvyTJ",
       [#{ok => fun beamai_privacy_checks:wif/1,
          re => {wif, "(?<![" ?B58C "])[5KL][" ?B58C "]{50,51}(?![" ?B58C "])"}},
        #{ok => fun beamai_privacy_checks:xprv/1,
          re => {xprv, "(?<![" ?B58C "])[xtyzuv]prv[" ?B58C "]{107,108}(?![" ?B58C "])"}},
        #{find => fun bip39_spans/1},
        #{group => 1,
          re => {eth_key, "(?i)(?:private[ _-]?key|priv[ _-]?key|私钥)[\"']?\\s*[:=：]?\\s*[\"']?((?:0x)?[0-9a-f]{64})(?![0-9a-z])"}}]),
     %% ── 个人信息 ──
     t(<<"EMAIL">>, pii, pii, true, rule, {"邮箱", "Email"},
       {"电子邮件地址；示例域名、noreply、git@、文件名不算", "Email addresses; example domains, noreply, git@ and file names are skipped"},
       "mail zhang.san@corp.cn",
       [#{ok => fun real_email/1,
          re => {email, "(?<![A-Za-z0-9._%+\\-])[A-Za-z0-9._%+\\-]+@[A-Za-z0-9.\\-]+\\.[A-Za-z]{2,}(?![A-Za-z0-9\\-])"}}]),
     t(<<"PHONE">>, pii, pii, true, rule, {"手机号", "Mobile number"},
       {"中国大陆手机号；订单号、金额、路径里的不算", "Mainland China mobile numbers; order numbers, amounts and paths are skipped"},
       "手机 13812345678 找我",
       [#{at => fun phone_context/3,
          re => {phone, "(?<![0-9A-Za-z+])(?:\\+?86[\\- ]?)?1[3-9]\\d{9}(?![0-9A-Za-z])"}}]),
     t(<<"ID_NUMBER">>, pii, pii, true, rule, {"身份证号", "Chinese ID number"},
       {"中国居民身份证号，出生日期与校验位都要对", "18-digit Chinese resident ID with a valid birth date and check digit"},
       "身份证 11010519491231002X",
       [#{ok => fun beamai_privacy_checks:cn_id/1,
          re => {cn_id,
                 "(?<![0-9A-Za-z])[1-9]\\d{5}(?:19|20)\\d{2}(?:0[1-9]|1[0-2])(?:0[1-9]|[12]\\d|3[01])\\d{3}[\\dXx]"
                 "(?![0-9A-Za-z])"}}]),
     t(<<"BANK_CARD">>, pii, pii, true, rule, {"银行卡号", "Bank card number"},
       {"15–19 位、Luhn 校验通过的卡号", "15–19 digit card numbers passing the Luhn check"},
       "card 4111 1111 1111 1111",
       [#{ok => fun beamai_privacy_checks:luhn/1,
          re => {bank_card, "(?<![0-9])(?:\\d[ \\-]?){14,18}\\d(?![0-9])"}}]),
     t(<<"PASSPORT">>, pii, pii, true, cue, {"护照号", "Passport number"},
       {"「护照 / passport」后面的护照号", "Passport numbers after a 护照 / passport cue"},
       "护照号码：E12345678",
       [#{group => 1,
          re => {passport,
                 "(?i)(?:护照(?:号码?)?|passport(?:\\s*(?:no\\.?|number|#))?)\\s*[:：]?\\s*([A-Z]{1,2}\\d{7,8})\\b"}}]),
     t(<<"IBAN">>, pii, pii, true, rule, {"IBAN", "IBAN"},
       {"国际银行账号，国家长度与 mod-97 校验都要对", "International bank account numbers with valid length and mod-97 check"},
       "iban GB82WEST12345698765432",
       [#{ok => fun beamai_privacy_checks:iban/1, re => {iban, "\\b[A-Z]{2}\\d{2}(?: ?[A-Z0-9]){11,30}\\b"}}]),
     t(<<"BIRTHDAY">>, pii, pii, true, cue, {"生日", "Birthday"},
       {"「出生日期 / 生日 / date of birth」后面的合法日期", "Valid dates after a 出生日期 / 生日 / date of birth cue"},
       "出生日期：1990年5月20日",
       [#{group => 1, ok => fun birthday_ok/1,
          re => {birthday,
                 "(?i)(?:出生日期|生日|出生于|date of birth|dob|birthday)\\s*[:：]?\\s*"
                 "(\\d{4}\\s*[\\-/.年]\\s*\\d{1,2}\\s*[\\-/.月]\\s*\\d{1,2}日?)"}}]),
     t(<<"SSN">>, pii, pii, true, rule, {"美国社会安全号", "US Social Security number"},
       {"ddd-dd-dddd，或「SSN / Social Security」后面的 9 位数；000、666、9xx 等无效号段不算",
        "ddd-dd-dddd, or 9 digits after an SSN / Social Security cue; invalid areas (000, 666, 9xx) are skipped"},
       "SSN 123-45-6789",
       [#{re => {ssn, "(?<![\\d-])(?!000|666|9\\d\\d)\\d{3}-(?!00)\\d{2}-(?!0000)\\d{4}(?![\\d-])"}},
        #{group => 1,
          re => {ssn_cue,
                 "(?i)(?:\\bSSN|social\\s+security(?:\\s+(?:no\\.?|number|#))?|社会安全号码?)\\s*[:：#]?\\s*"
                 "((?!000|666|9\\d\\d)\\d{3}[ -]?(?!00)\\d{2}[ -]?(?!0000)\\d{4})(?!\\d)"}}]),
     t(<<"PERSON">>, pii, pii, true, heuristic, {"人名", "Person name"},
       {"「联系人：」等提示词后的中文名、姓加称谓（王先生）；配了模型识别器时还认无提示的名字",
        "Chinese names after cues (联系人：) or surname + title (王先生); with a model detector, names without cues too"},
       "联系人：王建国", []),
     t(<<"ADDRESS">>, pii, pii, true, model, {"具体地址", "Street address"},
       {"能找到具体位置的地址，只由模型识别器认（城市、区名不算）", "Locatable street addresses, found only by the model detector (cities and districts are not)"},
       "北京市朝阳区建国路88号", []),
     %% ── 网络与设备 ──
     t(<<"MAC">>, network, pii, true, rule, {"MAC 地址", "MAC address"},
       {"网卡物理地址", "Network hardware addresses"},
       "00:1A:2B:3C:4D:5E",
       [#{re => {mac, "(?<![0-9A-Fa-f:\\-])(?:[0-9A-Fa-f]{2}[:\\-]){5}[0-9A-Fa-f]{2}(?![0-9A-Fa-f:\\-])"}}]),
     t(<<"SERIAL">>, network, network, true, cue, {"序列号", "Serial number"},
       {"「序列号 / S/N / Serial」后面的 6–32 位字母数字（至少一个数字）", "6–32 alphanumerics (with a digit) after a 序列号 / S/N / Serial cue"},
       "S/N: C02XK1ABJGH5",
       [#{group => 1, ok => fun serial_ok/1,
          re => {serial,
                 "(?i)(?:序列号|序号|\\bS/N|\\bSN\\b|\\bserial(?:\\s*(?:no\\.?|number|#))?)\\s*[:：#=]?\\s*"
                 "([A-Z0-9][A-Z0-9-]{5,31})(?![A-Za-z0-9-])"}}]),
     t(<<"IP">>, network, pii, false, rule, {"公网 IP 地址", "Public IP address"},
       {"公网 IPv4 地址；内网、回环、组播等不算", "Public IPv4 addresses; private, loopback and multicast ranges are skipped"},
       "server 8.8.8.8",
       [#{ok => fun public_ip/1, re => {ip, "(?<![0-9.])(?:\\d{1,3}\\.){3}\\d{1,3}(?![0-9.])"}}]),
     t(<<"HOME_USER">>, network, network, false, rule, {"主目录里的用户名", "User name in home paths"},
       {"/home/名字、/Users/名字、C:\\Users\\名字 里的名字；root、Public、runner 等通用名不算",
        "The name in /home/<name>, /Users/<name>, C:\\Users\\<name>; generic names (root, Public, runner …) are skipped"},
       "cd /home/zhangsan/project",
       [#{group => 1, ok => fun home_user_ok/1,
          re => {home_user,
                 "(?:/home/|/Users/|\\b[A-Za-z]:[\\\\/](?:Users|Documents and Settings)[\\\\/])"
                 "([A-Za-z0-9_][A-Za-z0-9_.\\-]{0,63})(?=[\\\\/\\s'\"]|$)"}}]),
     t(<<"USER_HOST">>, network, network, false, rule, {"用户名和主机名", "User and host name"},
       {"命令行里的「用户@主机」（提示符、ssh / scp / rsync 的目标）；git@github.com 这类服务账号不算",
        "user@host in shell prompts and ssh / scp / rsync targets; service accounts such as git@github.com are skipped"},
       "zhangsan@build-01:~/src$ make",
       [#{group => 1, ok => fun user_host_ok/1,
          re => {user_host_prompt,
                 "(?<![\\w.@\\-])([a-z_][a-z0-9_.\\-]{0,31}@[A-Za-z0-9][A-Za-z0-9.\\-]{0,252})(?=:[~/]|\\s*[$#](?:\\s|$))"}},
        #{group => 1, ok => fun user_host_ok/1,
          re => {user_host_cmd,
                 "\\b(?:ssh|scp|rsync|sftp|mosh)\\b[^\\n]*?(?<![\\w.@\\-])([a-z_][a-z0-9_.\\-]{0,31}@[A-Za-z0-9][A-Za-z0-9.\\-]{0,252})"}}]),
     t(<<"BUCKET">>, network, network, false, rule, {"云存储桶", "Cloud storage bucket"},
       {"s3:// gs:// oss:// cos:// 等地址与各家存储域名里的桶名；示例桶名不算",
        "Bucket names in s3:// gs:// oss:// cos:// URLs and provider storage hostnames; example names are skipped"},
       "aws s3 cp s3://acme-prod-logs/2026/ .",
       [#{group => 1, ok => fun bucket_ok/1,
          re => {bucket_url, "\\b(?:s3|s3a|s3n|gs|oss|cos|obs|r2|az)://([a-z0-9][a-z0-9._\\-]{1,62})"}},
        #{group => 1, ok => fun bucket_ok/1,
          re => {bucket_s3_host, "\\b([a-z0-9][a-z0-9.\\-]{1,61}[a-z0-9])\\.s3(?:[.\\-][a-z0-9\\-]+)?\\.amazonaws\\.com(?:\\.cn)?\\b"}},
        #{group => 1, ok => fun bucket_ok/1,
          re => {bucket_s3_path, "(?<=//)s3(?:[.\\-][a-z0-9\\-]+)?\\.amazonaws\\.com(?:\\.cn)?/([a-z0-9][a-z0-9.\\-]{1,61}[a-z0-9])"}},
        #{group => 1, ok => fun bucket_ok/1,
          re => {bucket_oss, "\\b([a-z0-9][a-z0-9\\-]{1,61}[a-z0-9])\\.oss-[a-z0-9\\-]+\\.aliyuncs\\.com\\b"}},
        #{group => 1, ok => fun bucket_ok/1,
          re => {bucket_cos, "\\b([a-z0-9][a-z0-9\\-]{1,61})\\.cos\\.[a-z0-9\\-]+\\.myqcloud\\.com\\b"}},
        #{group => 1, ok => fun bucket_ok/1,
          re => {bucket_gcs, "\\bstorage\\.(?:googleapis|cloud\\.google)\\.com/([a-z0-9][a-z0-9._\\-]{1,62})"}},
        #{group => 1, ok => fun bucket_ok/1,
          re => {bucket_azure, "\\b([a-z0-9]{3,24})\\.blob\\.core\\.windows\\.net\\b"}}])].

%%====================================================================
%% 内部 - 查找
%%====================================================================

rule_on(Enabled, #{kind := Kind, class := Class} = Rule) ->
    case maps:find(Kind, Enabled) of
        {ok, B} -> B;
        error -> maps:get(Class, Enabled, true) andalso maps:get(default, Rule, true)
    end.

rule_hits(Text, #{kind := Kind, find := Find}) ->
    [#{start => S, 'end' => E, kind => Kind, finder => builtin} || {S, E} <- Find(Text), S < E];
rule_hits(Text, #{kind := Kind, re := {Key, Pattern}} = Rule) ->
    MP = beamai_privacy_text:rx({rule, Key}, Pattern),
    Group = maps:get(group, Rule, 0),
    Ok = maps:get(ok, Rule, undefined),
    At = maps:get(at, Rule, undefined),
    [#{start => S, 'end' => S + L, kind => Kind, finder => builtin}
     || [{S, L}] <- beamai_privacy_text:find_all(Text, MP, [Group]),
        S >= 0, L > 0,
        Ok =:= undefined orelse Ok(binary:part(Text, S, L)),
        At =:= undefined orelse At(Text, S, S + L)].

%% BIP-39 助记词：先找「至少 12 个小写英文词、单个空白隔开」的串，再在串里由长到短找
%% 词数 24 / 21 / 18 / 15 / 12、全在词表里且校验和对的那一段
bip39_spans(Text) ->
    case binary:match(Text, <<" ">>) of
        nomatch -> [];
        _ ->
            MP = beamai_privacy_text:rx({rule, bip39_run}, "(?<![A-Za-z])[a-z]{3,8}(?:[ \\t]+[a-z]{3,8}){11,}(?![A-Za-z])"),
            lists:append([bip39_in_run(Text, S, L) || [{S, L}] <- beamai_privacy_text:find_all(Text, MP, [0])])
    end.

bip39_in_run(Text, S, L) ->
    Run = binary:part(Text, S, L),
    Words = [{S + P, S + P + WL} || {P, WL} <- binary_matches_words(Run)],
    bip39_windows(Text, Words, []).

binary_matches_words(Run) ->
    case re:run(Run, <<"[a-z]+">>, [global, {capture, first, index}]) of
        {match, Ms} -> [{P, WL} || [{P, WL}] <- Ms];
        nomatch -> []
    end.

bip39_windows(_Text, Words, Acc) when length(Words) < 12 -> lists:reverse(Acc);
bip39_windows(Text, [_ | Rest] = Words, Acc) ->
    Found = lists:search(fun(N) ->
                             length(Words) >= N andalso
                                 beamai_privacy_checks:bip39([binary:part(Text, A, B - A)
                                                              || {A, B} <- lists:sublist(Words, N)])
                         end, [24, 21, 18, 15, 12]),
    case Found of
        {value, N} ->
            {First, _} = hd(Words),
            {_, Last} = lists:nth(N, Words),
            bip39_windows(Text, lists:nthtail(N, Words), [{First, Last} | Acc]);
        false ->
            bip39_windows(Text, Rest, Acc)
    end.

%%====================================================================
%% 内部 - 值校验 / 上下文校验
%%====================================================================

%% 示例域名、noreply、git@、文件名（@2x.png）、链接器符号（@plt）不算
real_email(Value) ->
    Lv = string:lowercase(Value),
    case binary:split(Lv, <<"@">>) of
        [Local, Domain] ->
            Tld = lists:last(binary:split(Domain, <<".">>, [global])),
            Fake = [<<"example.com">>, <<"example.org">>, <<"example.net">>, <<"localhost">>],
            FakeSuffix = [<<".test">>, <<".invalid">>, <<".example">>, <<".localhost">>, <<".local">>],
            FileTlds = [<<"png">>, <<"jpg">>, <<"jpeg">>, <<"gif">>, <<"svg">>, <<"webp">>, <<"md">>,
                        <<"txt">>, <<"js">>, <<"ts">>, <<"css">>, <<"html">>, <<"json">>, <<"pdf">>,
                        <<"zip">>, <<"plt">>, <<"so">>, <<"dll">>, <<"exe">>],
            not lists:any(fun(F) -> Domain =:= F orelse ends_with(Domain, <<".", F/binary>>) end, Fake)
                andalso not lists:any(fun(F) -> ends_with(Domain, F) end, FakeSuffix)
                andalso re:run(Local, <<"^(?:no-?reply|donotreply|git)$">>) =:= nomatch
                andalso not lists:member(Tld, FileTlds)
                andalso re:run(Tld, <<"^[a-z]{2,24}$">>) =/= nomatch;
        _ ->
            false
    end.

%% `password = …' 一类的值：太短、明显是占位 / 变量引用 / 已经是占位符的不算
real_secret(Value) ->
    Lv = string:lowercase(Value),
    Placeholders = [<<"true">>, <<"false">>, <<"null">>, <<"none">>, <<"nil">>, <<"undefined">>,
                    <<"changeme">>, <<"password">>, <<"secret">>, <<"token">>, <<"xxxxxx">>, <<"******">>],
    beamai_privacy_text:char_count(Value) >= 6
        andalso not lists:member(Lv, Placeholders)
        andalso re:run(Lv, <<"^(?:\\$\\{|\\$\\(|<|%|\\{\\{|\\*+$|x+$)">>) =:= nomatch
        andalso re:run(Value, <<"^[*.\\-_]+$">>) =:= nomatch.

%% 手机号的上下文排除：订单 / 单号 / 编号 / 流水 / 工号 / ID / # / 金额符号在前，
%% 单位（元 / 位 / 毫秒 / ms）在后，路径段里
phone_context(Text, S, E) ->
    B = beamai_privacy_text:before(Text, S, 8),
    A = string:lowercase(beamai_privacy_text:'after'(Text, E, 3)),
    Before = beamai_privacy_text:rx(phone_before,
        "(?i)(?:订单|单号|编号|流水|工号|学号|账单|序列|\\bid|\\bno\\.?|#|[￥¥$])\\s*[:：#]?\\s*$"),
    After = beamai_privacy_text:rx(phone_after, "^\\s*(?:元|位|毫秒|秒|ms|px|kb|mb)"),
    not (re:run(B, Before) =/= nomatch
         orelse re:run(A, After) =/= nomatch
         orelse re:run(B, <<"[/\\\\]$">>) =/= nomatch
         orelse re:run(A, <<"^[/\\\\]">>) =/= nomatch).

birthday_ok(Value) ->
    case re:run(Value, <<"(\\d{4})\\D{1,2}(\\d{1,2})\\D{1,2}(\\d{1,2})">>,
                [unicode, {capture, all_but_first, binary}]) of
        {match, [Y, M, D]} ->
            beamai_privacy_checks:valid_date(binary_to_integer(Y), binary_to_integer(M),
                                             binary_to_integer(D));
        nomatch ->
            false
    end.

public_ip(Value) ->
    Parts = [binary_to_integer(P) || P <- binary:split(Value, <<".">>, [global])],
    case Parts of
        [A, B | _] ->
            lists:all(fun(X) -> X >= 0 andalso X =< 255 end, Parts)
                andalso not (A =:= 10 orelse A =:= 127 orelse A =:= 0 orelse A >= 224
                             orelse (A =:= 172 andalso B >= 16 andalso B =< 31)
                             orelse (A =:= 192 andalso B =:= 168)
                             orelse (A =:= 169 andalso B =:= 254)
                             orelse (A =:= 100 andalso B >= 64 andalso B =< 127));
        _ ->
            false
    end.

ends_with(Bin, Suffix) ->
    BS = byte_size(Bin), SS = byte_size(Suffix),
    BS >= SS andalso binary:part(Bin, BS - SS, SS) =:= Suffix.

%% 序列号：至少一个数字
serial_ok(V) -> re:run(V, <<"[0-9]">>) =/= nomatch.

%% 主目录里的通用名不算
home_user_ok(Name) ->
    not lists:member(string:lowercase(Name),
                     [<<"root">>, <<"shared">>, <<"public">>, <<"default">>, <<"default user">>, <<"all users">>,
                      <<"runner">>, <<"ubuntu">>, <<"admin">>, <<"administrator">>, <<"user">>, <<"guest">>,
                      <<"ec2-user">>, <<"vagrant">>, <<"docker">>, <<"node">>, <<"app">>, <<"linuxbrew">>,
                      <<"username">>, <<"yourname">>, <<"your-name">>, <<"me">>, <<"you">>]).

%% git@github.com 这类服务账号不算
user_host_ok(V) ->
    [User, Host] = binary:split(V, <<"@">>),
    not lists:member(User, [<<"git">>, <<"hg">>, <<"svn">>])
        andalso not lists:member(string:lowercase(Host),
                                 [<<"github.com">>, <<"gitlab.com">>, <<"bitbucket.org">>, <<"gitee.com">>,
                                  <<"ssh.dev.azure.com">>, <<"codeberg.org">>]).

%% 文档里的示例桶名不算
bucket_ok(Name) ->
    not lists:member(string:lowercase(Name),
                     [<<"example-bucket">>, <<"examplebucket">>, <<"my-bucket">>, <<"mybucket">>, <<"bucket-name">>,
                      <<"bucket">>, <<"your-bucket">>, <<"yourbucket">>, <<"your-bucket-name">>, <<"amzn-s3-demo-bucket">>,
                      <<"doc-example-bucket">>, <<"test-bucket">>, <<"my-bucket-name">>, <<"mystorageaccount">>]).
