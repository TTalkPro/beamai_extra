%%%-------------------------------------------------------------------
%%% @doc 平台沙盒的契约与门面（设计见
%%% designs/privacy_sandbox.md §3）。
%%%
%%% 沙盒 = `{Module, Opts}'，Module 实现本 behaviour：
%%% - `probe(Opts)' ⇒ 能力 `#{name, available, unavailable_reason, uses_seccomp,
%%%   network_isolated}'（实现应缓存结果）；
%%% - `wrap(Opts, Policy, Context)' ⇒ 改写函数 `fun(ExecReq) -> {ExecReq1, Release}'：
%%%   经它改写过的请求交给 beamai_sandbox_exec:run/1 起进程就受策略管束，进程退出
%%%   后调 Release 收尾。
%%%
%%% 现成的后端只有 Linux bubblewrap（`bwrap/0,1'）。
%%%
%%% ```
%%% Sandbox = beamai_sandbox:bwrap(),
%%% Pol = beamai_sandbox_policy:workspace_write(),
%%% Ctx = beamai_sandbox_policy:context_for_cwd(<<"/home/me/proj">>),
%%% O = beamai_sandbox_orchestrator:new(Sandbox, fun(_Req) -> deny end),
%%% beamai_sandbox_orchestrator:run_exec(O, #{policy => Pol, context => Ctx},
%%%                                      #{argv => [<<"make">>, <<"test">>]}).
%%% '''
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_sandbox).

-export([bwrap/0, bwrap/1, probe/1, wrap/3]).

-export_type([sandbox/0, capabilities/0, rewrite/0]).

-type capabilities() :: #{name := binary(), available := boolean(), unavailable_reason := term(),
                          uses_seccomp := boolean(), network_isolated := boolean(), atom() => term()}.
-type rewrite() :: fun((map()) -> {map(), fun(() -> ok)}).
-type sandbox() :: {module(), map()}.

-callback probe(Opts :: map()) -> capabilities().
-callback wrap(Opts :: map(), beamai_sandbox_policy:policy(), beamai_sandbox_policy:context()) -> rewrite().

%% @doc bubblewrap 后端（缺省选项）
-spec bwrap() -> sandbox().
bwrap() -> bwrap(#{}).

%% @doc bubblewrap 后端（选项见 beamai_sandbox_bwrap）
-spec bwrap(map()) -> sandbox().
bwrap(Opts) -> {beamai_sandbox_bwrap, Opts}.

%% @doc 本机能不能用
-spec probe(sandbox()) -> capabilities().
probe({Mod, Opts}) -> Mod:probe(Opts).

%% @doc 改写函数（本机用不了 ⇒ error({sandbox, unavailable, Reason})）
-spec wrap(sandbox(), beamai_sandbox_policy:policy(), beamai_sandbox_policy:context()) -> rewrite().
wrap({Mod, Opts}, Pol, Ctx) -> Mod:wrap(Opts, Pol, Ctx).
