%%%-------------------------------------------------------------------
%%% @doc 通用审批策略：声明式规则、会话审批缓存、审批者链、审批超时、拒绝熔断
%%% （对照 clj-agent `im.ttalk.agent.approval`，designs/runtime-borrow.md §5 §6；借 Keelson
%%% `ApprovalPolicy` / `RulePolicy` / `ApprovalCache` / `ToolHintPolicy` / `ChainApprover` /
%%% `DenialBreaker`，它们又借 Codex execpolicy / guardian）。把 beamai_sandbox 里
%%% 「approve_for_session 会话缓存」的思路抬成与沙盒无关的通用模块。
%%%
%%% **决策**：`#{decision := allow | prompt | forbid, reason => binary(), allow_session => boolean()}'，
%%% 多条取最严（forbid > prompt > allow）。
%%%
%%% **策略**：`fun(Req) -> 决策'，Req = `#{name, args, sensitive, hints, spec, context}'
%%% （hints = `#{read_only, destructive, open_world}'，取自工具声明的 MCP 注解）。
%%%
%%% **审批者**：`fun(Req) -> #{approved := boolean(), reason => binary(), remember => session,
%%% timed_out => boolean()} | undefined'，undefined = 不表态（交给链上的下一位）。
%%%
%%% | 出口 | 给谁 | 场景 |
%%% |---|---|---|
%%% | `filter/1' | ChatClient filters（tool 链） | 同步审批（CLI / 审批服务 / 模型审阅） |
%%% | `confirmation/1' | beamai_agent 的 `confirmation' 选项 | HITL：要问就**暂停**等人（beamai 自带 `confirm'） |
%%% | `approve_fun/1' | beamai_filters:approval_filter/1 | 兼容旧接口 |
%%%
%%% ```
%%% Policy = beamai_policy_approval:rule_policy([
%%%     #{tool => <<"shell*">>,
%%%       where => [#{path => <<"$.argv">>, prefix => [<<"git">>, [<<"status">>, <<"log">>]]}],
%%%       decision => allow, justification => <<"只读 git 命令"/utf8>>,
%%%       match => [#{<<"argv">> => [<<"git">>, <<"status">>]}],
%%%       not_match => [#{<<"argv">> => [<<"git">>, <<"push">>]}]},
%%%     #{tool => <<"shell*">>, where => [#{path => <<"$.argv[0]">>, equals => <<"rm">>}],
%%%       decision => forbid, justification => <<"禁止删除"/utf8>>}]),
%%% Cache = beamai_policy_kv_ets:new(#{max => 10000}),
%%% Approver = beamai_policy_approval:chain_approver([
%%%     beamai_policy_approval:timeout_approver(AskHuman, 60000)]),
%%% F = beamai_policy_approval:filter(#{policy => Policy, approver => Approver,
%%%                                     cache => Cache, breaker => #{max_consecutive => 3}}),
%%% Conf = beamai_policy_approval:confirmation(#{policy => Policy, cache => Cache,
%%%                                              scope => <<"conv-1">>}),
%%% ok = beamai_policy_approval:remember(Cache, <<"conv-1">>, <<"shell">>, Args),
%%% true = beamai_policy_approval:is_remembered(Cache, <<"conv-1">>, <<"shell">>, Args),
%%% Fun = beamai_policy_approval:approve_fun(#{approver => Approver}),
%%% D = beamai_policy_approval:strictest([beamai_policy_approval:allow(),
%%%                                        beamai_policy_approval:prompt(<<"why">>),
%%%                                        beamai_policy_approval:forbid(<<"no">>)]),
%%% P2 = beamai_policy_approval:strictest_policy([fun beamai_policy_approval:sensitive_policy/1,
%%%                                               beamai_policy_approval:hint_policy(#{})]),
%%% P3 = beamai_policy_approval:rule_policy(Rules, #{fallback => P2}),
%%% Key = beamai_policy_approval:approval_key(<<"shell">>, Args),
%%% Req = beamai_policy_approval:tool_request(ToolSpec, Args, Ctx),
%%% D0 = beamai_policy_approval:sensitive_policy(Req),
%%% true = beamai_policy_approval:glob_match(<<"shell*">>, <<"shell_exec">>),
%%% true = beamai_policy_approval:requires_approval(#{}, auto),
%%% Rv = beamai_policy_approval:chain_reviewer([A1, A2]),
%%% B0 = beamai_policy_approval:breaker_state(#{}),
%%% {B1, false} = beamai_policy_approval:breaker_record(B0, true).
%%% '''
%%%
%%% ═══ 会话缓存 ═══ `cache' 是 beamai_policy_kv 句柄，键 `{approved, Scope, 审批键}'，
%%% Scope = context 的 conversation_id（无则 `<<>>'）。审批者回 `remember => session'
%%% （且决策没禁 `allow_session'）时记账，同会话同审批键（工具名 + 规范化参数）不再问。
%%% 要跨重启保留就给落盘 KV（本库不做持久化）。
%%%
%%% ═══ 拒绝熔断 ═══ `breaker' 给了就开（需要 `cache'，状态存在里面）：审批者连拒
%%% `max_consecutive'（3）次、或最近 `window'（50）次里拒了 `max_recent'（10）次 ⇒ 跳闸，
%%% 只跳一次；批准清零连拒；只数审批者的决定（策略 forbid / 缓存放行不计）。跳闸 ⇒ 该轮
%%% step 改判 final 停回合（`metadata.stopped_by => denial_breaker'）。作用域一个回合：
%%% 新 turn（非 resume）进入时清零。⚠ 同一批并行审批时计数是「读-改-写」，可能少记。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_policy_approval).

%% 决策
-export([allow/0, prompt/0, prompt/1, forbid/1, strictest/1]).
%% 策略
-export([sensitive_policy/1, strictest_policy/1, rule_policy/1, rule_policy/2,
         hint_policy/1, requires_approval/2, glob_match/2, tool_request/3]).
%% 会话缓存
-export([approval_key/2, remember/4, is_remembered/4]).
%% 审批者组合子
-export([chain_reviewer/1, chain_approver/1, timeout_approver/2]).
%% 拒绝熔断
-export([breaker_state/1, breaker_record/2]).
%% 出口
-export([filter/1, confirmation/1, approve_fun/1]).

-export_type([decision/0, policy/0, approver/0]).

-type decision() :: #{decision := allow | prompt | forbid, reason => binary(),
                      allow_session => boolean(), metadata => map()}.
-type policy() :: fun((map()) -> decision()).
-type approver() :: fun((map()) -> map() | undefined).

-define(NAME, <<"policy_approval">>).
-define(STOP_NOTE, <<"审批者连续拒绝过多，本回合已停止。请重新说明需求或换一种做法。"/utf8>>).

%%====================================================================
%% 决策
%%====================================================================

%% @doc 直接执行。
-spec allow() -> decision().
allow() -> #{decision => allow}.

%% @doc 要问（无理由）。
-spec prompt() -> decision().
prompt() -> #{decision => prompt}.

%% @doc 要问（带理由）。
-spec prompt(binary() | undefined) -> decision().
prompt(undefined) -> prompt();
prompt(Reason) -> #{decision => prompt, reason => Reason}.

%% @doc 不执行也不问，回拒绝（带理由）给模型。
-spec forbid(binary() | undefined) -> decision().
forbid(undefined) -> #{decision => forbid};
forbid(Reason) -> #{decision => forbid, reason => Reason}.

%% @doc 取最严（同级取先给的）；空 → allow。
-spec strictest([decision() | undefined]) -> decision().
strictest(Ds) ->
    lists:foldl(fun(D, Best) when is_map(D) ->
                        case rank(maps:get(decision, D, allow)) > rank(maps:get(decision, Best)) of
                            true -> D;
                            false -> Best
                        end;
                   (_, Best) -> Best
                end, allow(), Ds).

rank(allow) -> 0;
rank(prompt) -> 1;
rank(forbid) -> 2;
rank(_) -> 0.

%%====================================================================
%% 策略
%%====================================================================

%% @doc 缺省策略（同 beamai_filters:approval_filter/1 的判据）：工具标了 `sensitive'
%% → prompt，否则 allow。
%%
%% ⛔ 不看 `requires_confirmation'：那是 agent 暂停路径自己的标记，批完才进工具链；
%% 这里再算一遍就成了「人批过了，filter 又拦一次」。
-spec sensitive_policy(map()) -> decision().
sensitive_policy(#{sensitive := true}) -> prompt();
sensitive_policy(#{spec := Spec}) when is_map(Spec) ->
    case beamai_tool:is_sensitive(Spec) of
        true -> prompt();
        false -> allow()
    end;
sensitive_policy(_) -> allow().

%% @doc 几条策略一起判，取最严。
-spec strictest_policy([policy()]) -> policy().
strictest_policy(Policies) ->
    fun(Req) -> strictest([P(Req) || P <- Policies]) end.

%% @doc 数据驱动的审批策略（fallback 为 sensitive_policy/1）。
-spec rule_policy([map()]) -> policy().
rule_policy(Rules) -> rule_policy(Rules, #{}).

%% @doc 数据驱动的审批策略：规则按工具名 glob + 参数谓词命中，**多条命中取最严**；
%% 一条都没命中 → `fallback'（缺省 sensitive_policy/1）。规则在构造时校验与自检，
%% 不合格 `error({invalid_rule, Why, Rule})'。
%%
%% 规则：`#{tool := Glob, where => [谓词], decision => allow | prompt | forbid（缺省 allow）,
%% justification => binary(), match => [参数例子], not_match => [参数例子]}'
%% （`where' 也可写作 `'when''）。
%%
%% 谓词：`#{path => JsonPath, 运算 => 值}'，恰好一个运算：`equals'（深相等）、`in'（其一）、
%% `regex'（字符串，不锚定）、`exists'（true / false）、`prefix'（数组前缀，某项写成列表 =
%% 几种候选）。路径：`$' `$.a.b' `a.b' `$.argv[0]' `$[''k.x'']'。
-spec rule_policy([map()], map()) -> policy().
rule_policy(Rules, Opts) ->
    Fallback = maps:get(fallback, Opts, fun sensitive_policy/1),
    Compiled = [compile_rule(R) || R <- Rules],
    fun(Req) ->
        Name = to_bin(maps:get(name, Req, <<>>)),
        Args = case maps:get(args, Req, #{}) of A when is_map(A) -> A; _ -> #{} end,
        case [C || #{matches := M} = C <- Compiled, M(Name, Args)] of
            [] ->
                Fallback(Req);
            Hits ->
                Best = lists:foldl(fun(H, B) ->
                                       case rank(maps:get(decision, H)) > rank(maps:get(decision, B)) of
                                           true -> H;
                                           false -> B
                                       end
                                   end, hd(Hits), tl(Hits)),
                Dec = maps:get(decision, Best),
                Reason = first_reason(Dec, Hits),
                case Dec of
                    allow -> allow();
                    prompt -> prompt(Reason);
                    forbid -> forbid(Reason)
                end
        end
    end.

%% @doc 按工具注解（MCP `readOnlyHint' / `destructiveHint' / `openWorldHint'）判的策略。
%%
%% 只管**带注解的工具**（声明或 metadata 里有 `annotations'）以及 `modes' 点名的工具；
%% 其余仍按 sensitive_policy/1。模式：`auto'（destructive ⇒ 问、read-only ⇒ 免、缺省 ⇒ 问）、
%% `prompt'（都问）、`writes'（只读免问）、`approve'（都不问）。`prompt' / `writes' 问的时候
%% 不许「本会话都批准」（同 Codex）。
%%
%% Opts：`mode' 缺省模式（auto）；`modes' `[{工具名 glob, 模式}]' 先到先得。
-spec hint_policy(map()) -> policy().
hint_policy(Opts) ->
    Mode0 = maps:get(mode, Opts, auto),
    Modes = maps:get(modes, Opts, []),
    fun(Req) ->
        Name = to_bin(maps:get(name, Req, <<>>)),
        Named = [M || {G, M} <- Modes, glob_match(G, Name)],
        case Named =:= [] andalso not has_annotations(Req) of
            true ->
                sensitive_policy(Req);
            false ->
                Mode = case Named of [M | _] -> M; [] -> Mode0 end,
                case requires_approval(maps:get(hints, Req, #{}), Mode) of
                    false -> allow();
                    true when Mode =:= prompt; Mode =:= writes -> (prompt())#{allow_session => false};
                    true -> prompt()
                end
        end
    end.

%% @doc MCP 注解判据（Codex `requires_mcp_tool_approval_for_mode'）。Hints 键：
%% `read_only' / `destructive' / `open_world'（缺失 = 没给）。
-spec requires_approval(map(), auto | prompt | writes | approve) -> boolean().
requires_approval(_Hints, prompt) -> true;
requires_approval(Hints, writes) -> maps:get(read_only, Hints, undefined) =/= true;
requires_approval(_Hints, approve) -> false;
requires_approval(Hints, _Auto) ->
    case {maps:get(destructive, Hints, undefined), maps:get(read_only, Hints, undefined)} of
        {true, _} -> true;
        {_, true} -> false;
        {D, _} -> (D =/= false) orelse (maps:get(open_world, Hints, undefined) =/= false)
    end.

%% @doc 工具名 glob：`*' 任意串、`?' 一个字符。
-spec glob_match(binary() | string(), binary()) -> boolean().
glob_match(Pattern, Name) ->
    Re = ["^", [glob_char(C) || C <- unicode:characters_to_list(to_bin(Pattern))], "$"],
    re:run(to_bin(Name), unicode:characters_to_binary(Re), [unicode, {capture, none}]) =:= match.

%% @doc 工具调用 → 策略输入 `#{name, args, sensitive, hints, spec, context}'。
-spec tool_request(beamai_tool:tool_spec() | undefined, map(), beamai_context:t() | undefined) -> map().
tool_request(Spec, Args, Ctx) ->
    Name = case Spec of
               #{name := N} -> N;
               _ -> <<>>
           end,
    #{name => Name,
      args => Args,
      sensitive => is_map(Spec) andalso beamai_tool:is_sensitive(Spec),
      hints => hints_of(Spec),
      spec => Spec,
      context => Ctx}.

%%====================================================================
%% 会话缓存
%%====================================================================

%% @doc 审批键：工具名 + 规范化参数（键序不同、同值 → 同键）。
-spec approval_key(binary(), term()) -> binary().
approval_key(Name, Args) -> beamai_policy_loop:fingerprint(Name, Args).

%% @doc 记一次「本会话都批准」（HITL 路径 resume 时由宿主调用；filter 路径自动记）。
-spec remember(beamai_policy_kv:kv(), binary(), binary(), term()) -> ok.
remember(Cache, Scope, Name, Args) ->
    safe_put(Cache, {approved, Scope, approval_key(Name, Args)}, true).

%% @doc 本会话是否已批准过同一调用。
-spec is_remembered(beamai_policy_kv:kv() | undefined, binary(), binary(), term()) -> boolean().
is_remembered(undefined, _Scope, _Name, _Args) -> false;
is_remembered(Cache, Scope, Name, Args) ->
    safe_get(Cache, {approved, Scope, approval_key(Name, Args)}) =:= {ok, true}.

%%====================================================================
%% 审批者组合子
%%====================================================================

%% @doc 审批链（可嵌套）：按序问，第一个非 undefined 的说了算；某环抛 → 拒（带异常信息，
%% 不再往下问）；到底都不表态 → undefined。
-spec chain_reviewer([approver()]) -> approver().
chain_reviewer(Approvers) ->
    fun(Req) -> chain(Approvers, Req) end.

%% @doc 同 chain_reviewer/1，但到底无人表态 → **拒**（无人表态 ≠ 默许）。
-spec chain_approver([approver()]) -> approver().
chain_approver(Approvers) ->
    fun(Req) ->
        case chain(Approvers, Req) of
            undefined -> #{approved => false,
                           reason => <<"无人表态（审批链里没有一环给出决定）"/utf8>>};
            R -> R
        end
    end.

%% @doc 给审批者套时限：超时是**结果**（`#{approved => false, timed_out => true}'），不是异常。
%% 审批者在子进程里跑，到点 kill（同工具超时：放弃等待）；审批者崩溃 → 拒。
-spec timeout_approver(approver(), pos_integer()) -> approver().
timeout_approver(Approver, TimeoutMs) ->
    fun(Req) ->
        case beamai_proc:call(fun() -> Approver(Req) end, TimeoutMs) of
            {ok, R} -> R;
            {down, Reason} ->
                #{approved => false,
                  reason => <<"审批者出错："/utf8, (fmt(Reason))/binary>>};
            timeout ->
                #{approved => false, timed_out => true,
                  reason => <<"审批超时（"/utf8, (integer_to_binary(TimeoutMs))/binary,
                              "ms）"/utf8>>}
        end
    end.

%%====================================================================
%% 拒绝熔断
%%====================================================================

%% @doc 熔断初始状态。Opts：`max_consecutive'（3）、`max_recent'（10）、`window'（50）。
-spec breaker_state(map()) -> map().
breaker_state(Opts) ->
    #{opts => maps:merge(#{max_consecutive => 3, max_recent => 10, window => 50},
                         maps:with([max_consecutive, max_recent, window], Opts)),
      consecutive => 0, recent => [], tripped => false}.

%% @doc 记一次审批者的决定 → `{新状态, 本次是否跳闸}'。拒：连拒 +1；批准：连拒清零。只跳一次。
-spec breaker_record(map(), boolean()) -> {map(), boolean()}.
breaker_record(#{opts := O} = St, Denied) ->
    #{max_consecutive := MaxC, max_recent := MaxR, window := W0} = O,
    W = max(1, W0),
    Recent = lists:sublist([Denied | maps:get(recent, St)], W),    %% 最新在前
    Consecutive = case Denied of
                      true -> maps:get(consecutive, St) + 1;
                      false -> 0
                  end,
    Trip = Denied andalso not maps:get(tripped, St)
        andalso (Consecutive >= MaxC orelse length([X || X <- Recent, X]) >= MaxR),
    {St#{recent => Recent, consecutive => Consecutive,
         tripped => maps:get(tripped, St) orelse Trip}, Trip}.

%%====================================================================
%% 出口
%%====================================================================

%% @doc 同步审批 filter（around_tool 审批 + around_step 熔断停回合 + around_turn 清零）。
%%
%% Opts：
%% - `policy' —— 策略（缺省 sensitive_policy/1）
%% - `approver' —— 审批者；prompt 时没有审批者 → 一律拒（敏感操作不静默放行）
%% - `on_prompt' —— `approver'（缺省，按上条）| `pass'：prompt 直接放行——搭配
%%   confirmation/1 用：要问的已经由 agent 暂停问过人，filter 只负责 forbid 与缓存
%% - `cache' —— beamai_policy_kv 句柄：会话审批缓存（与熔断状态）
%% - `breaker' —— 熔断参数 map（如 `#{max_consecutive => 3}'）；给了就开，需要 `cache'
%% - `on_stop' —— `fun(#{by := denial_breaker, reason, conversation_id}) -> any()'：熔断停回合时调用
%%
%% 审批者收到的 Req 多带 `reason'（策略理由）。拒绝作为**正常工具结果**回模型
%% （「已拒绝执行：…」，errors-are-data，同 beamai_filters:approval_filter/1）。
-spec filter(map()) -> beamai_filter:filter().
filter(Opts) when is_map(Opts) ->
    Policy = maps:get(policy, Opts, fun sensitive_policy/1),
    Approver = maps:get(approver, Opts, undefined),
    OnPrompt = maps:get(on_prompt, Opts, approver),
    Cache = maps:get(cache, Opts, undefined),
    Breaker = maps:get(breaker, Opts, undefined),
    OnStop = maps:get(on_stop, Opts, undefined),
    case Breaker =/= undefined andalso Cache =:= undefined of
        true -> error({badarg, breaker_requires_cache});
        false -> ok
    end,
    Hooks0 = #{
        around_tool => fun(#{tool := Spec, args := Args, context := Ctx} = Req, _FCtx, Next) ->
            Scope = beamai_policy_loop:scope(Ctx),
            PReq = tool_request(Spec, Args, Ctx),
            D = safe_policy(Policy, PReq),
            Session = maps:get(allow_session, D, true) =/= false,
            Name = maps:get(name, PReq),
            case maps:get(decision, D) of
                forbid ->
                    reject(Ctx, maps:get(reason, D, <<"策略禁止执行该工具"/utf8>>));
                prompt ->
                    case Session andalso is_remembered(Cache, Scope, Name, Args) of
                        true -> Next(Req);
                        false when OnPrompt =:= pass -> Next(Req);
                        false ->
                            R = ask(Approver, PReq#{reason => maps:get(reason, D, undefined)}),
                            Approved = maps:get(approved, R, false) =:= true,
                            record_breaker(Breaker, Cache, Scope, not Approved),
                            case Approved of
                                true ->
                                    case Session andalso maps:get(remember, R, undefined) =:= session
                                         andalso Cache =/= undefined of
                                        true -> remember(Cache, Scope, Name, Args);
                                        false -> ok
                                    end,
                                    Next(Req);
                                false ->
                                    reject(Ctx, rejection_reason(R))
                            end
                    end;
                _ ->
                    Next(Req)
            end
        end
    },
    Hooks = case Breaker of
                undefined -> Hooks0;
                _ -> Hooks0#{around_turn => fun(Req, _FCtx, Next) ->
                                                 breaker_turn(Req, Next, Cache)
                                             end,
                             around_step => fun(Req, _FCtx, Next) ->
                                                 breaker_step(Req, Next, Cache, OnStop)
                                             end}
            end,
    beamai_filter:new(?NAME, Hooks).

%% @doc beamai agent 的 `confirmation' 选项（HITL 暂停路径）：策略判 prompt 且本会话
%% 没批准过 → 要确认（agent 暂停整批，宿主用 beamai_agent:confirm 决定；批准并要
%% 「本会话都批准」时调 remember/4）。forbid 也返回 true（暂停交人拒）——要不问直接拒，
%% 再挂一个 `filter(#{policy => P, on_prompt => pass})'。
%%
%% Opts：`policy'（缺省 sensitive_policy/1）、`cache'、`scope'（会话标识，缺省 `<<>>'；
%% agent 的 match 回调拿不到 context，所以按 agent 实例给）。
-spec confirmation(map()) -> #{match := fun((binary(), map(), map() | undefined) -> boolean())}.
confirmation(Opts) ->
    Policy = maps:get(policy, Opts, fun sensitive_policy/1),
    Cache = maps:get(cache, Opts, undefined),
    Scope = maps:get(scope, Opts, <<>>),
    #{match => fun(Name, Args, Spec) ->
                   PReq = (tool_request(Spec, Args, undefined))#{name => Name},
                   D = safe_policy(Policy, PReq),
                   case maps:get(decision, D) of
                       allow -> false;
                       forbid -> true;
                       prompt ->
                           not (maps:get(allow_session, D, true) =/= false
                                andalso is_remembered(Cache, Scope, Name, Args))
                   end
               end}.

%% @doc 适配 beamai_filters:approval_filter/1（它只对 sensitive 工具问
%% `ApproveFun(Name, Args) -> boolean()'）。Opts：`approver'。
-spec approve_fun(map()) -> fun((binary(), map()) -> boolean()).
approve_fun(Opts) ->
    Approver = maps:get(approver, Opts, undefined),
    fun(Name, Args) ->
        R = ask(Approver, #{name => Name, args => Args, sensitive => true, hints => #{}}),
        maps:get(approved, R, false) =:= true
    end.

%%====================================================================
%% 内部：filter
%%====================================================================

ask(undefined, _Req) ->
    #{approved => false, reason => <<"没有配置审批者"/utf8>>};
ask(Approver, Req) ->
    try Approver(Req) of
        R when is_map(R) -> R;
        _ -> #{approved => false, reason => <<"无人表态"/utf8>>}
    catch
        C:E -> #{approved => false,
                 reason => <<"审批者出错："/utf8, (fmt({C, E}))/binary>>}
    end.

rejection_reason(#{reason := R}) when is_binary(R) -> R;
rejection_reason(#{timed_out := true}) -> <<"审批超时"/utf8>>;
rejection_reason(_) -> <<"审批未通过"/utf8>>.

reject(Ctx, Reason) ->
    #{result => <<"已拒绝执行："/utf8, (to_bin(Reason))/binary>>, writes => #{}, context => Ctx}.

safe_policy(Policy, Req) ->
    try Policy(Req) of
        #{decision := D} = Dec when D =:= allow; D =:= prompt; D =:= forbid -> Dec;
        _ -> prompt(<<"策略返回值无法识别"/utf8>>)
    catch
        C:E -> prompt(<<"策略出错："/utf8, (fmt({C, E}))/binary>>)
    end.

record_breaker(undefined, _Cache, _Scope, _Denied) ->
    ok;
record_breaker(Opts, Cache, Scope, Denied) ->
    St0 = case safe_get(Cache, {breaker, Scope}) of
              {ok, S} when is_map(S) -> S;
              _ -> breaker_state(Opts)
          end,
    {St1, Trip} = breaker_record(St0, Denied),
    safe_put(Cache, {breaker, Scope}, St1),
    case Trip of
        true -> safe_put(Cache, {breaker_stop, Scope}, ?STOP_NOTE);
        false -> ok
    end.

%% 新回合（非 resume）清零；resume 是同一回合的延续
breaker_turn(#{context := Ctx} = Req, Next, Cache) ->
    case maps:get(resume, Req, false) of
        true -> ok;
        _ ->
            Scope = beamai_policy_loop:scope(Ctx),
            safe_delete(Cache, {breaker, Scope}),
            safe_delete(Cache, {breaker_stop, Scope})
    end,
    Next(Req);
breaker_turn(Req, Next, _Cache) ->
    Next(Req).

breaker_step(#{context := Ctx} = Req, Next, Cache, OnStop) ->
    case Next(Req) of
        #{status := continue} = Resp ->
            Scope = beamai_policy_loop:scope(Ctx),
            case safe_get(Cache, {breaker_stop, Scope}) of
                {ok, Note} when is_binary(Note) ->
                    safe_delete(Cache, {breaker_stop, Scope}),
                    case OnStop of
                        F when is_function(F, 1) ->
                            try F(#{by => denial_breaker, reason => Note,
                                    conversation_id => Scope})
                            catch _:_ -> ok
                            end;
                        _ -> ok
                    end,
                    beamai_policy_loop:stop_step(Resp, Note, denial_breaker);
                _ ->
                    Resp
            end;
        Other ->
            Other
    end;
breaker_step(Req, Next, _Cache, _OnStop) ->
    Next(Req).

safe_get(undefined, _K) -> undefined;
safe_get(Cache, K) -> try beamai_policy_kv:get(Cache, K) catch _:_ -> undefined end.

safe_put(undefined, _K, _V) -> ok;
safe_put(Cache, K, V) ->
    try beamai_policy_kv:put(Cache, K, V)
    catch C:E -> logger:warning("beamai_policy_approval: cache 写入失败：~p:~p", [C, E])
    end,
    ok.

safe_delete(undefined, _K) -> ok;
safe_delete(Cache, K) -> try beamai_policy_kv:delete(Cache, K) catch _:_ -> ok end, ok.

chain([], _Req) ->
    undefined;
chain([A | Rest], Req) ->
    R = try A(Req)
        catch C:E -> #{approved => false,
                       reason => <<"审批环节出错："/utf8, (fmt({C, E}))/binary>>}
        end,
    case R of
        undefined -> chain(Rest, Req);
        _ -> R
    end.

%%====================================================================
%% 内部：注解
%%====================================================================

has_annotations(#{spec := Spec}) when is_map(Spec) -> annotations_of(Spec) =/= undefined;
has_annotations(_) -> false.

annotations_of(Spec) ->
    Meta = maps:get(metadata, Spec, #{}),
    first_map([maps:get(annotations, Spec, undefined), maps:get(<<"annotations">>, Spec, undefined),
               maps:get(annotations, Meta, undefined), maps:get(<<"annotations">>, Meta, undefined)]).

first_map([M | _]) when is_map(M) -> M;
first_map([_ | Rest]) -> first_map(Rest);
first_map([]) -> undefined.

hints_of(Spec) when is_map(Spec) ->
    Ann = case annotations_of(Spec) of undefined -> #{}; A -> A end,
    Pick = fun(Top, Camel) ->
               hint_bool(first_defined([maps:get(Top, Spec, undefined),
                                        maps:get(Camel, Ann, undefined),
                                        maps:get(atom_to_binary(Camel, utf8), Ann, undefined)]))
           end,
    maps:filter(fun(_, V) -> V =/= undefined end,
                #{read_only => Pick(read_only_hint, readOnlyHint),
                  destructive => Pick(destructive_hint, destructiveHint),
                  open_world => Pick(open_world_hint, openWorldHint)});
hints_of(_) -> #{}.

first_defined([undefined | Rest]) -> first_defined(Rest);
first_defined([X | _]) -> X;
first_defined([]) -> undefined.

hint_bool(true) -> true;
hint_bool(false) -> false;
hint_bool(<<"true">>) -> true;
hint_bool(<<"false">>) -> false;
hint_bool(_) -> undefined.

%%====================================================================
%% 内部：规则
%%====================================================================

first_reason(Dec, Hits) ->
    case [J || #{decision := D, justification := J} <- Hits, D =:= Dec, J =/= undefined] of
        [J | _] -> J;
        [] -> undefined
    end.

compile_rule(Rule) when is_map(Rule) ->
    Tool = maps:get(tool, Rule, undefined),
    case Tool of
        T when (is_binary(T) andalso T =/= <<>>) orelse (is_list(T) andalso T =/= []) -> ok;
        _ -> error({invalid_rule, missing_tool, Rule})
    end,
    Decision = maps:get(decision, Rule, allow),
    lists:member(Decision, [allow, prompt, forbid])
        orelse error({invalid_rule, {bad_decision, Decision}, Rule}),
    Just = maps:get(justification, Rule, undefined),
    case Just of
        undefined -> ok;
        J when is_binary(J) ->
            string:trim(J) =/= <<>> orelse error({invalid_rule, blank_justification, Rule});
        _ -> error({invalid_rule, blank_justification, Rule})
    end,
    Preds = [compile_predicate(P, Rule)
             || P <- maps:get(where, Rule, maps:get('when', Rule, []))],
    ArgsOk = fun(Args) -> lists:all(fun(P) -> P(Args) end, Preds) end,
    %% 正反例自检：规则写错了在构造时就炸，不等到线上放错一次
    lists:foreach(fun(Ex) ->
                      ArgsOk(Ex) orelse error({invalid_rule, {match_example_missed, Ex}, Rule})
                  end, maps:get(match, Rule, [])),
    lists:foreach(fun(Ex) ->
                      (not ArgsOk(Ex))
                          orelse error({invalid_rule, {not_match_example_hit, Ex}, Rule})
                  end, maps:get(not_match, Rule, [])),
    #{decision => Decision, justification => Just,
      matches => fun(Name, Args) -> glob_match(Tool, Name) andalso ArgsOk(Args) end};
compile_rule(Rule) ->
    error({invalid_rule, not_a_map, Rule}).

compile_predicate(P, Rule) when is_map(P) ->
    case [Op || Op <- [equals, in, regex, exists, prefix], maps:is_key(Op, P)] of
        [Op] ->
            Segs = try parse_path(maps:get(path, P, <<"$">>))
                   catch error:Why -> error({invalid_rule, Why, Rule})
                   end,
            Arg = maps:get(Op, P),
            Re = case Op of
                     regex ->
                         case re:compile(to_bin(Arg), [unicode]) of
                             {ok, MP} -> MP;
                             {error, E} -> error({invalid_rule, {bad_regex, Arg, E}, Rule})
                         end;
                     _ -> undefined
                 end,
            fun(Args) -> eval_pred(Op, Arg, Re, path_get(Args, Segs)) end;
        Ops ->
            error({invalid_rule, {predicate_needs_exactly_one_op, Ops}, Rule})
    end;
compile_predicate(P, Rule) ->
    error({invalid_rule, {bad_predicate, P}, Rule}).

eval_pred(exists, Want, _Re, Found) -> (Want =:= true) =:= (Found =/= missing);
eval_pred(_Op, _Arg, _Re, missing) -> false;
eval_pred(equals, Want, _Re, {ok, V}) -> same(Want, V);
eval_pred(in, Wants, _Re, {ok, V}) when is_list(Wants) -> lists:any(fun(W) -> same(W, V) end, Wants);
eval_pred(regex, _Arg, Re, {ok, V}) when is_binary(V); is_atom(V) ->
    re:run(to_bin(V), Re, [{capture, none}]) =:= match;
eval_pred(prefix, Want, _Re, {ok, V}) when is_list(Want), is_list(V), length(V) >= length(Want) ->
    lists:all(fun({W, G}) ->
                      case is_candidates(W) of
                          true -> lists:any(fun(X) -> same(X, G) end, W);
                          false -> same(W, G)
                      end
              end, lists:zip(Want, lists:sublist(V, length(Want))));
eval_pred(_, _, _, _) -> false.

%% prefix 的某项写成「非字符串列表」= 几种候选
is_candidates([H | _]) -> not is_integer(H);
is_candidates(_) -> false.

same(A, B) when is_number(A), is_number(B) -> A == B;
same(A, B) when is_list(A), is_list(B), length(A) =:= length(B) ->
    lists:all(fun({X, Y}) -> same(X, Y) end, lists:zip(A, B));
same(A, B) when is_atom(A), A =/= true, A =/= false, A =/= null -> same(atom_to_binary(A, utf8), B);
same(A, B) when is_atom(B), B =/= true, B =/= false, B =/= null -> same(A, atom_to_binary(B, utf8));
same(A, B) -> A =:= B.

%% `$' `$.a.b' `a.b' `$.argv[0]' `$['k.x']' `a.0' → 段列表（binary 或整数下标）
parse_path(Path) ->
    S0 = string:trim(to_bin(Path)),
    S = case S0 of
            <<"$">> -> <<>>;
            <<"$", Rest/binary>> -> Rest;
            _ -> <<".", S0/binary>>
        end,
    parse_segs(S, []).

parse_segs(<<>>, Acc) ->
    lists:reverse(Acc);
parse_segs(<<".", Rest/binary>>, Acc) ->
    {Name, Rest1} = take_name(Rest, <<>>),
    Name =:= <<>> andalso error({bad_path, empty_segment}),
    parse_segs(Rest1, [seg(Name) | Acc]);
parse_segs(<<"[", Rest/binary>>, Acc) ->
    case binary:split(Rest, <<"]">>) of
        [Inner0, Rest1] ->
            Inner = string:trim(Inner0),
            Seg = case Inner of
                      <<"'", _/binary>> -> unquote(Inner);
                      <<"\"", _/binary>> -> unquote(Inner);
                      _ ->
                          case string:to_integer(Inner) of
                              {I, <<>>} when is_integer(I), I >= 0 -> I;
                              _ -> error({bad_path, Inner})
                          end
                  end,
            parse_segs(Rest1, [Seg | Acc]);
        _ ->
            error({bad_path, missing_bracket})
    end;
parse_segs(Other, _Acc) ->
    error({bad_path, Other}).

take_name(<<C, _/binary>> = B, Acc) when C =:= $.; C =:= $[ -> {Acc, B};
take_name(<<C, Rest/binary>>, Acc) -> take_name(Rest, <<Acc/binary, C>>);
take_name(<<>>, Acc) -> {Acc, <<>>}.

seg(Name) ->
    case string:to_integer(Name) of
        {I, <<>>} when is_integer(I), I >= 0 -> I;
        _ -> Name
    end.

unquote(B) when byte_size(B) >= 2 -> binary:part(B, 1, byte_size(B) - 2);
unquote(B) -> error({bad_path, B}).

%% 按段取值 → {ok, V} | missing。map 段先试 binary 再试 atom；整数段在列表上当下标、在 map 上当键
path_get(Args, Segs) ->
    lists:foldl(fun(_Seg, missing) -> missing;
                   (Seg, {ok, V}) when is_integer(Seg), is_list(V) ->
                        case Seg < length(V) of
                            true -> {ok, lists:nth(Seg + 1, V)};
                            false -> missing
                        end;
                   (Seg, {ok, V}) when is_map(V) ->
                        Keys = case Seg of
                                   I when is_integer(I) -> [integer_to_binary(I), I];
                                   B -> [B | existing_atom(B)]
                               end,
                        case [maps:get(K, V) || K <- Keys, maps:is_key(K, V)] of
                            [X | _] -> {ok, X};
                            [] -> missing
                        end;
                   (_Seg, _) -> missing
                end, {ok, Args}, Segs).

existing_atom(B) ->
    try [binary_to_existing_atom(B, utf8)] catch _:_ -> [] end.

glob_char($*) -> ".*";
glob_char($?) -> ".";
glob_char(C) ->
    case lists:member(C, "\\^$.|+()[]{}") of
        true -> [$\\, C];
        false -> [C]
    end.

fmt(T) -> unicode:characters_to_binary(io_lib:format("~0tP", [T, 20])).

to_bin(B) when is_binary(B) -> B;
to_bin(A) when is_atom(A) -> atom_to_binary(A, utf8);
to_bin(L) when is_list(L) -> unicode:characters_to_binary(L);
to_bin(I) when is_integer(I) -> integer_to_binary(I);
to_bin(T) -> fmt(T).
