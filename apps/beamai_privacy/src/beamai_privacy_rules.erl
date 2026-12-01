%%%-------------------------------------------------------------------
%%% @doc 内置识别规则（规则与校验口径来自
%%% yetone/magpie `internal/redact'，MIT）。
%%%
%%% ═══ 一条规则 ═══ `#{kind, class => secret | pii, re, group（值在第几组，缺省 0）,
%%% ok => fun(Value) -> boolean()（值校验）, at => fun(Text, S, E) -> boolean()
%%% （上下文校验）, default（缺省开不开，缺省 true）}'。
%%%
%%% ═══ 开关 ═══ 两大类可整类开关（secret：密钥、口令、令牌；pii：邮箱、证件、
%%% 手机、银行卡……），单个类型也能开关：`#{secret => false, <<"IP">> => true}'，
%%% 类型级优先，其次类别，再其次规则自己的 default。
%%%
%%% ⚠ 规则只认**确定的**东西（有前缀、有校验位、有提示词）；人名 / 地址交给
%%% 模型识别器（beamai_privacy_llama）与中文人名启发式（beamai_privacy_zhname）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_privacy_rules).

-export([builtin/0, find_all/2, vendor_key/1]).

-type rule() :: #{kind := binary(), class := secret | pii, re := term(),
                  group => non_neg_integer(), ok => fun((binary()) -> boolean()),
                  at => fun((binary(), non_neg_integer(), non_neg_integer()) -> boolean()),
                  default => boolean()}.
-export_type([rule/0]).

-define(VENDOR_KEY_RE,
        "(?<![A-Za-z0-9_\\-])(?:sk-(?:ant-|proj-|or-)?[A-Za-z0-9_\\-]{20,}|ghp_[A-Za-z0-9]{36}"
        "|github_pat_[A-Za-z0-9_]{22,}|glpat-[A-Za-z0-9_\\-]{20,}|AIza[0-9A-Za-z_\\-]{35}"
        "|xox[abprs]-[A-Za-z0-9\\-]{10,}|sk_live_[A-Za-z0-9]{20,}|(?:AKIA|ASIA)[A-Z0-9]{16}"
        "|hf_[A-Za-z0-9]{30,}|gsk_[A-Za-z0-9]{40,}|xai-[A-Za-z0-9]{40,}|npm_[A-Za-z0-9]{36}"
        "|pypi-[A-Za-z0-9_\\-]{50,}|ark-[A-Za-z0-9\\-]{20,}|dop_v1_[a-f0-9]{64})(?![A-Za-z0-9_\\-])").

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
    [#{kind => <<"PRIVATE_KEY">>, class => secret,
       re => {private_key,
              "-----BEGIN (?:RSA |EC |DSA |OPENSSH |ENCRYPTED |PGP )?PRIVATE KEY(?: BLOCK)?-----[\\s\\S]+?"
              "-----END (?:RSA |EC |DSA |OPENSSH |ENCRYPTED |PGP )?PRIVATE KEY(?: BLOCK)?-----"}},
     #{kind => <<"API_KEY">>, class => secret, re => {vendor_key, ?VENDOR_KEY_RE}},
     #{kind => <<"JWT">>, class => secret,
       re => {jwt, "(?<![A-Za-z0-9_\\-])eyJ[A-Za-z0-9_\\-]{8,}\\.eyJ[A-Za-z0-9_\\-]{8,}\\.[A-Za-z0-9_\\-]{8,}"}},
     #{kind => <<"PASSWORD">>, class => secret, group => 1,
       re => {url_password, "(?i)\\b[a-z][a-z0-9+.\\-]*://[^\\s:/@]+:([^\\s@/]{3,})@"}},
     #{kind => <<"SECRET">>, class => secret, group => 1, ok => fun real_secret/1,
       re => {kv_secret,
              "(?i)\\b(?:password|passwd|pwd|secret|token|api[_\\-]?key|access[_\\-]?key|client[_\\-]?secret"
              "|credentials?)\\b[\"']?\\s*[:=]\\s*[\"']?([^\\s\"',;]{6,})"}},
     #{kind => <<"SECRET">>, class => secret, group => 1, ok => fun real_secret/1,
       re => {env_secret, "\\b[A-Z][A-Z0-9_]*(?:_KEY|_SECRET|_TOKEN|_PASSWORD|_PASS)\\s*=\\s*[\"']?([^\\s\"']{6,})"}},
     #{kind => <<"SECRET">>, class => secret, group => 1,
       re => {authorization,
              "(?i)\\b(?:proxy-)?authorization\\s*:\\s*(?:bearer|basic|token)?\\s*([A-Za-z0-9._~+/=\\-]{8,})"}},
     #{kind => <<"SECRET">>, class => secret, group => 1,
       re => {cookie, "(?i)\\bcookie\\s*:\\s*([^\\r\\n]{8,})"}},
     #{kind => <<"PASSWORD">>, class => secret, group => 1, ok => fun real_secret/1,
       re => {cjk_password,
              "(?:密码|口令|密钥|秘钥|令牌|パスワード|비밀번호)\\s*(?:[:：]|为|是|は|는)\\s*([^\\s，。；,;、]{4,})"}},
     #{kind => <<"EMAIL">>, class => pii, ok => fun real_email/1,
       re => {email, "(?<![A-Za-z0-9._%+\\-])[A-Za-z0-9._%+\\-]+@[A-Za-z0-9.\\-]+\\.[A-Za-z]{2,}(?![A-Za-z0-9\\-])"}},
     #{kind => <<"ID_NUMBER">>, class => pii, ok => fun beamai_privacy_checks:cn_id/1,
       re => {cn_id,
              "(?<![0-9A-Za-z])[1-9]\\d{5}(?:19|20)\\d{2}(?:0[1-9]|1[0-2])(?:0[1-9]|[12]\\d|3[01])\\d{3}[\\dXx]"
              "(?![0-9A-Za-z])"}},
     #{kind => <<"PHONE">>, class => pii, at => fun phone_context/3,
       re => {phone, "(?<![0-9A-Za-z+])(?:\\+?86[\\- ]?)?1[3-9]\\d{9}(?![0-9A-Za-z])"}},
     #{kind => <<"BANK_CARD">>, class => pii, ok => fun beamai_privacy_checks:luhn/1,
       re => {bank_card, "(?<![0-9])(?:\\d[ \\-]?){14,18}\\d(?![0-9])"}},
     #{kind => <<"IBAN">>, class => pii, ok => fun beamai_privacy_checks:iban/1,
       re => {iban, "\\b[A-Z]{2}\\d{2}(?: ?[A-Z0-9]){11,30}\\b"}},
     #{kind => <<"PASSPORT">>, class => pii, group => 1,
       re => {passport,
              "(?i)(?:护照(?:号码?)?|passport(?:\\s*(?:no\\.?|number|#))?)\\s*[:：]?\\s*([A-Z]{1,2}\\d{7,8})\\b"}},
     #{kind => <<"BIRTHDAY">>, class => pii, group => 1, ok => fun birthday_ok/1,
       re => {birthday,
              "(?i)(?:出生日期|生日|出生于|date of birth|dob|birthday)\\s*[:：]?\\s*"
              "(\\d{4}\\s*[\\-/.年]\\s*\\d{1,2}\\s*[\\-/.月]\\s*\\d{1,2}日?)"}},
     #{kind => <<"MAC">>, class => pii,
       re => {mac, "(?<![0-9A-Fa-f:\\-])(?:[0-9A-Fa-f]{2}[:\\-]){5}[0-9A-Fa-f]{2}(?![0-9A-Fa-f:\\-])"}},
     #{kind => <<"IP">>, class => pii, default => false, ok => fun public_ip/1,
       re => {ip, "(?<![0-9.])(?:\\d{1,3}\\.){3}\\d{1,3}(?![0-9.])"}}].

%% @doc 正文 ⇒ 全部内置命中（未去重叠）。Enabled 见模块头（#{} = 全按缺省）
-spec find_all(binary(), map()) -> [beamai_privacy_mask:span()].
find_all(<<>>, _Enabled) -> [];
find_all(Text, Enabled) ->
    lists:append([rule_hits(Text, R) || R <- builtin(), rule_on(Enabled, R)]).

%%====================================================================
%% 内部 - 查找
%%====================================================================

rule_on(Enabled, #{kind := Kind, class := Class} = Rule) ->
    case maps:find(Kind, Enabled) of
        {ok, B} -> B;
        error -> maps:get(Class, Enabled, true) andalso maps:get(default, Rule, true)
    end.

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
