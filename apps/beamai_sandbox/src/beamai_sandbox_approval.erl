%%%-------------------------------------------------------------------
%%% @doc 审批策略、审批要求、拒判与沙盒进程标记。
%%%
%%% - 审批策略 `#{mode => unless_trusted | on_request | never | granular,
%%%   allows_sandbox_approval => boolean()}'。
%%% - 审批要求 `#{type => skip, bypass_sandbox => boolean()}' /
%%%   `#{type => needs_approval, reason => R}' / `#{type => forbidden, reason => R}'。
%%% - 审批者 `fun(Request) -> approve | approve_for_session | deny | abort'；Request
%%%   `#{key, reason, retry_reason, denial}'（retry_reason 不是 undefined ⇒「沙盒拒了，
%%%   不带沙盒重跑吗」）。
%%% - 会话审批缓存：`new_cache/0' 建一张 ETS 表（归调用进程，通常是 agent 进程）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_sandbox_approval).

-export([unless_trusted/0, on_request/0, never/0, granular/1,
         wants_no_sandbox_approval/1, should_bypass_approval/2,
         skip/0, skip/1, needs_approval/0, needs_approval/1, forbidden/1, default_requirement/2,
         new_cache/0, approved/2, approve/2,
         denial_keywords/1, likely_denied/2, apply_markers/4]).

-export_type([approval_policy/0, requirement/0, decision/0, approver/0]).

-type approval_policy() :: #{mode := unless_trusted | on_request | never | granular,
                             allows_sandbox_approval := boolean()}.
-type requirement() :: #{type := skip | needs_approval | forbidden, atom() => term()}.
-type decision() :: approve | approve_for_session | deny | abort.
-type approver() :: fun((map()) -> decision()).

%%====================================================================
%% 审批策略
%%====================================================================

-spec unless_trusted() -> approval_policy().
unless_trusted() -> #{mode => unless_trusted, allows_sandbox_approval => false}.
-spec on_request() -> approval_policy().
on_request() -> #{mode => on_request, allows_sandbox_approval => false}.
-spec never() -> approval_policy().
never() -> #{mode => never, allows_sandbox_approval => false}.
-spec granular(boolean()) -> approval_policy().
granular(SandboxApproval) -> #{mode => granular, allows_sandbox_approval => SandboxApproval}.

%% @doc 沙盒拒了，能不能问「不带沙盒重跑」
-spec wants_no_sandbox_approval(approval_policy()) -> boolean().
wants_no_sandbox_approval(#{mode := unless_trusted}) -> true;
wants_no_sandbox_approval(#{mode := granular, allows_sandbox_approval := A}) -> A;
wants_no_sandbox_approval(_) -> false.

%% @doc 重跑前的再审批可免（本次已批过，或从不问）
-spec should_bypass_approval(approval_policy(), boolean()) -> boolean().
should_bypass_approval(#{mode := Mode}, AlreadyApproved) -> AlreadyApproved orelse Mode =:= never.

%%====================================================================
%% 审批要求
%%====================================================================

-spec skip() -> requirement().
skip() -> skip(false).
-spec skip(boolean()) -> requirement().
skip(Bypass) -> #{type => skip, bypass_sandbox => Bypass}.
-spec needs_approval() -> requirement().
needs_approval() -> needs_approval(undefined).
-spec needs_approval(term()) -> requirement().
needs_approval(Reason) -> #{type => needs_approval, reason => Reason}.
-spec forbidden(term()) -> requirement().
forbidden(Reason) -> #{type => forbidden, reason => Reason}.

%% @doc 缺省要求：never ⇒ 不问；on_request / granular ⇒ 受限文件系统才问；
%% unless_trusted ⇒ 都问；granular 不许沙盒审批而又要问 ⇒ 禁止
-spec default_requirement(approval_policy(), beamai_sandbox_policy:policy()) -> requirement().
default_requirement(#{mode := Mode} = A, Pol) ->
    Needs = case Mode of
                never -> false;
                on_request -> maps:get(file_system, Pol) =:= restricted;
                granular -> maps:get(file_system, Pol) =:= restricted;
                unless_trusted -> true
            end,
    case Needs of
        true when Mode =:= granular ->
            case maps:get(allows_sandbox_approval, A) of
                true -> needs_approval();
                false -> forbidden(approval_disallowed)
            end;
        true -> needs_approval();
        false -> skip()
    end.

%%====================================================================
%% 会话缓存
%%====================================================================

%% @doc 会话审批缓存（ETS 表，归调用进程）
-spec new_cache() -> ets:tid().
new_cache() -> ets:new(beamai_sandbox_approvals, [set, public]).

-spec approved(ets:tid(), term()) -> boolean().
approved(Cache, Key) -> ets:member(Cache, Key).

-spec approve(ets:tid(), term()) -> ok.
approve(Cache, Key) -> ets:insert(Cache, {Key}), ok.

%%====================================================================
%% 拒判
%%====================================================================

keywords() ->
    [<<"operation not permitted">>, <<"permission denied">>, <<"read-only file system">>, <<"seccomp">>,
     <<"sandbox">>, <<"landlock">>, <<"failed to write file">>].

%% @doc 退出码非 0 且输出里有沙盒拒绝的关键字
-spec denial_keywords(map()) -> boolean().
denial_keywords(#{exit_code := Code} = R) ->
    Code =/= 0 andalso begin
        Lower = string:lowercase(maps:get(output, R, <<>>)),
        lists:any(fun(K) -> binary:match(Lower, K) =/= nomatch end, keywords())
    end.

%% @doc 缺省拒判：没上沙盒或退出码 0 不算；有沙盒关键字算；否则 2 / 126 / 127 不算；
%% 装了 seccomp 的后端下 128+SIGSYS 算
-spec likely_denied(beamai_sandbox:capabilities() | undefined, map()) -> boolean().
likely_denied(undefined, _R) -> false;
likely_denied(_Caps, #{exit_code := 0}) -> false;
likely_denied(Caps, #{exit_code := Code} = R) ->
    case denial_keywords(R) of
        true -> true;
        false ->
            case lists:member(Code, [2, 126, 127]) of
                true -> false;
                false -> maps:get(uses_seccomp, Caps, false) andalso Code =:= 128 + 31
            end
    end.

%% @doc 在执行请求的环境上加沙盒标记：Markers `#{sandbox_variable, network_disabled_variable}'
%% （名字由宿主给）；值 = 后端名 / 网络不是 enabled 时 "1"
-spec apply_markers(map(), map(), beamai_sandbox:capabilities(), restricted | enabled) -> map().
apply_markers(Req, Markers, Caps, Network) ->
    Env = maps:merge(
            case maps:get(sandbox_variable, Markers, undefined) of
                undefined -> #{};
                SV -> #{SV => maps:get(name, Caps)}
            end,
            case {maps:get(network_disabled_variable, Markers, undefined), Network} of
                {undefined, _} -> #{};
                {_, enabled} -> #{};
                {NV, _} -> #{NV => <<"1">>}
            end),
    case map_size(Env) of
        0 -> Req;
        _ -> Req#{env => maps:merge(maps:get(env, Req, #{}), Env)}
    end.
