%%%-------------------------------------------------------------------
%%% @doc 沙盒编排。
%%%
%%% 审批要求 → 选沙盒 → 第一次尝试 → 拒判 → 工具许升级且审批模式许 ⇒ 带重跑理由再
%%% 审批（本次已批过 / 会话缓存里有 ⇒ 免问）→ 不带沙盒重跑。有 deny 规则 ⇒ 永不
%%% 裸跑（只有沙盒能兑现它）。阻塞调用。
%%%
%%% 编排器 `new(Sandbox, Approver, Opts)'：Sandbox = `{Module, Opts}' 或 undefined
%%% （本机没有平台沙盒）。Opts `#{classifier => fun(Caps, Result) -> boolean()
%%% （缺省 beamai_sandbox_approval:likely_denied/2）, approval_cache => ets:tid(),
%%% environment_markers => #{...}, run_unsandboxed_when_unavailable => false}'。
%%%
%%% 请求 `#{policy, context, approval_policy（缺省 on_request）, requirement（缺省
%%% 按审批策略算）, permissions => use_default | require_escalated,
%%% preference => auto | require | forbid, escalate_on_failure => true,
%%% approval_key => term(), timeout_ms => pos_integer()}'。
%%% 结果 `#{status => completed | denied | escalated | rejected | aborted,
%%% output => 执行结果 | undefined, attempts, reason, sandbox}'。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_sandbox_orchestrator).

-export([new/2, new/3, run/3, run_exec/3, first_attempt_override/4, should_sandbox/2]).

-export_type([orchestrator/0, outcome/0]).

-type orchestrator() :: #{sandbox := beamai_sandbox:sandbox() | undefined,
                          approver := beamai_sandbox_approval:approver(), options := map()}.
-type outcome() :: #{status := completed | denied | escalated | rejected | aborted,
                     output := term(), attempts := non_neg_integer(), reason := term(),
                     sandbox := beamai_sandbox:capabilities() | undefined}.

-define(POL, beamai_sandbox_policy).
-define(APP, beamai_sandbox_approval).

-spec new(beamai_sandbox:sandbox() | undefined, beamai_sandbox_approval:approver()) -> orchestrator().
new(Sandbox, Approver) -> new(Sandbox, Approver, #{}).

-spec new(beamai_sandbox:sandbox() | undefined, beamai_sandbox_approval:approver(), map()) -> orchestrator().
new(Sandbox, Approver, Opts) when is_function(Approver, 1) ->
    #{sandbox => Sandbox, approver => Approver,
      options => maps:merge(#{classifier => fun ?APP:likely_denied/2, approval_cache => undefined,
                              environment_markers => undefined,
                              run_unsandboxed_when_unavailable => false}, Opts)}.

%% @doc 第一次尝试的沙盒取舍：有 deny ⇒ 只有「显式升级且已批准」才宽写，仍留在沙盒；
%% 规则明确放行（skip + bypass）或显式升级 ⇒ 第一次就不带沙盒
-spec first_attempt_override(atom(), map(), beamai_sandbox_policy:policy(), boolean()) ->
    no_override | bypass_sandbox_first_attempt | escalated_sandbox_with_restrictions.
first_attempt_override(Permissions, Requirement, Pol, AlreadyApproved) ->
    case ?POL:unsandboxed_execution_allowed(Pol) of
        false when Permissions =:= require_escalated, AlreadyApproved -> escalated_sandbox_with_restrictions;
        false -> no_override;
        true ->
            case {Requirement, Permissions} of
                {#{type := skip, bypass_sandbox := true}, _} -> bypass_sandbox_first_attempt;
                {_, require_escalated} -> bypass_sandbox_first_attempt;
                _ -> no_override
            end
    end.

%% @doc 要不要沙盒
-spec should_sandbox(beamai_sandbox_policy:policy(), auto | require | forbid) -> boolean().
should_sandbox(_Pol, forbid) -> false;
should_sandbox(_Pol, require) -> true;
should_sandbox(Pol, auto) -> ?POL:requires_platform_sandbox(Pol).

ask(#{approver := Approver, options := #{approval_cache := Cache}}, Req) ->
    Key = maps:get(key, Req, undefined),
    case Key =/= undefined andalso Cache =/= undefined andalso ?APP:approved(Cache, Key) of
        true -> approve;
        false ->
            D = try Approver(Req) of
                    R when R =:= approve; R =:= approve_for_session; R =:= deny; R =:= abort -> R;
                    _ -> deny
                catch _:_ -> deny
                end,
            (D =:= approve_for_session andalso Key =/= undefined andalso Cache =/= undefined)
                andalso ?APP:approve(Cache, Key),
            D
    end.

%% 一次尝试：exec 用（可能经沙盒改写的）请求起进程，退出后收尾
make_attempt(#{sandbox := Sandbox, options := Opts}, Caps, Pol, Ctx, Override, Retry) ->
    case Caps =:= undefined orelse Sandbox =:= undefined of
        true ->
            #{sandbox => undefined, policy => Pol, override => Override, retry => Retry,
              exec => fun beamai_sandbox_exec:run/1};
        false ->
            Rewrite = beamai_sandbox:wrap(Sandbox, Pol, Ctx),
            Markers = maps:get(environment_markers, Opts),
            Exec = fun(Req0) ->
                       Req = case Markers of
                                 undefined -> Req0;
                                 _ -> ?APP:apply_markers(Req0, Markers, Caps, maps:get(network, Pol))
                             end,
                       {Req1, Release} = Rewrite(Req),
                       try beamai_sandbox_exec:run(Req1)
                       after Release()
                       end
                   end,
            #{sandbox => Caps, policy => Pol, override => Override, retry => Retry, exec => Exec}
    end.

describe(undefined) -> no_backend;
describe(#{unavailable_reason := R}) when R =/= undefined -> R;
describe(#{name := N}) -> N.

outcome(Status, Output, Attempts, Reason, Sandbox) ->
    #{status => Status, output => Output, attempts => Attempts, reason => Reason, sandbox => Sandbox}.

%% @doc 编排一次调用。RunAttempt = `fun(Attempt) -> 执行结果'（Attempt 的 exec 字段
%% 是起进程的函数）
-spec run(orchestrator(), map(), fun((map()) -> map())) -> outcome().
run(#{sandbox := Sandbox, options := Options} = O, Request0, RunAttempt) ->
    Request = maps:merge(#{approval_policy => ?APP:on_request(), permissions => use_default,
                           preference => auto, escalate_on_failure => true, approval_key => undefined},
                         Request0),
    #{policy := Pol, context := Ctx, approval_policy := AP, approval_key := Key} = Request,
    Requirement = case maps:get(requirement, Request, undefined) of
                      undefined -> ?APP:default_requirement(AP, Pol);
                      R -> R
                  end,
    case Requirement of
        #{type := forbidden, reason := Why} -> outcome(rejected, undefined, 0, Why, undefined);
        _ ->
            First = case maps:get(type, Requirement) of
                        needs_approval -> ask(O, #{key => Key, reason => maps:get(reason, Requirement, undefined)});
                        _ -> undefined
                    end,
            case First of
                abort -> outcome(aborted, undefined, 0, undefined, undefined);
                deny -> outcome(rejected, undefined, 0, approval_denied, undefined);
                _ ->
                    AlreadyApproved = First =/= undefined,
                    UnsandboxedOk = ?POL:unsandboxed_execution_allowed(Pol),
                    Override = first_attempt_override(maps:get(permissions, Request), Requirement, Pol, AlreadyApproved),
                    AttemptPol = case Override of
                                     escalated_sandbox_with_restrictions -> ?POL:for_approved_command(Pol);
                                     _ -> Pol
                                 end,
                    Requested = Override =/= bypass_sandbox_first_attempt
                        andalso should_sandbox(AttemptPol, maps:get(preference, Request)),
                    Probe = case (Requested orelse not UnsandboxedOk) andalso Sandbox =/= undefined of
                                true -> beamai_sandbox:probe(Sandbox);
                                false -> undefined
                            end,
                    Caps = case Probe of
                               #{available := true} -> Probe;
                               _ -> undefined
                           end,
                    if
                        (Requested orelse not UnsandboxedOk) andalso Caps =:= undefined andalso not UnsandboxedOk ->
                            outcome(rejected, undefined, 0, {unavailable_deny_read, describe(Probe)}, Probe);
                        Requested andalso Caps =:= undefined
                          andalso not map_get(run_unsandboxed_when_unavailable, Options) ->
                            outcome(rejected, undefined, 0, {unavailable, describe(Probe)}, Probe);
                        true ->
                            FirstOut = RunAttempt(make_attempt(O, Caps, AttemptPol, Ctx, Override, false)),
                            Classifier = maps:get(classifier, Options),
                            if
                                Caps =:= undefined -> outcome(completed, FirstOut, 1, undefined, Caps);
                                true ->
                                    case Classifier(Caps, FirstOut) of
                                        false -> outcome(completed, FirstOut, 1, undefined, Caps);
                                        true ->
                                            retry_or_deny(O, Request, AP, Key, Requirement, AlreadyApproved,
                                                          UnsandboxedOk, AttemptPol, Ctx, Override, Caps,
                                                          FirstOut, RunAttempt)
                                    end
                            end
                    end
            end
    end.

retry_or_deny(O, Request, AP, Key, Requirement, AlreadyApproved, UnsandboxedOk, AttemptPol, Ctx,
              Override, Caps, FirstOut, RunAttempt) ->
    case maps:get(escalate_on_failure, Request) andalso ?APP:wants_no_sandbox_approval(AP) andalso UnsandboxedOk of
        false ->
            outcome(denied, FirstOut, 1, {denied, maps:get(name, Caps)}, Caps);
        true ->
            Retry = case ?APP:should_bypass_approval(AP, AlreadyApproved) of
                        true -> undefined;
                        false -> ask(O, #{key => Key, reason => maps:get(reason, Requirement, undefined),
                                          retry_reason => retry_without_sandbox, denial => FirstOut})
                    end,
            case Retry of
                abort -> outcome(aborted, FirstOut, 1, undefined, Caps);
                deny -> outcome(rejected, FirstOut, 1, approval_denied, Caps);
                _ -> outcome(escalated, RunAttempt(make_attempt(O, undefined, AttemptPol, Ctx, Override, true)),
                             2, undefined, undefined)
            end
    end.

%% @doc 便捷：起一个进程并编排（请求顶层的 timeout_ms 是缺省值，执行请求自己给了就用它的）
-spec run_exec(orchestrator(), map(), map()) -> outcome().
run_exec(O, Request, ExecReq0) ->
    ExecReq = case {maps:get(timeout_ms, Request, undefined), maps:is_key(timeout_ms, ExecReq0)} of
                  {undefined, _} -> ExecReq0;
                  {_, true} -> ExecReq0;
                  {T, false} -> ExecReq0#{timeout_ms => T}
              end,
    run(O, Request, fun(#{exec := Exec}) -> Exec(ExecReq) end).
