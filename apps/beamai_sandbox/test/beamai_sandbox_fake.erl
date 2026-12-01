%% 测试用的假沙盒：能力由选项给；改写 = 用 `/bin/sh -c Script' 代替原命令
%% （Script 模拟沙盒里的结果，例如 `echo Permission denied; exit 1'）
-module(beamai_sandbox_fake).

-behaviour(beamai_sandbox).

-export([probe/1, wrap/3]).

probe(Opts) ->
    maps:get(caps, Opts, #{name => <<"fake">>, available => true, unavailable_reason => undefined,
                           uses_seccomp => false, network_isolated => true}).

wrap(Opts, _Pol, _Ctx) ->
    Self = maps:get(notify, Opts, undefined),
    fun(Req) ->
        Req1 = case maps:get(script, Opts, undefined) of
                   undefined -> Req;
                   S -> Req#{argv => [<<"/bin/sh">>, <<"-c">>, S]}
               end,
        {Req1, fun() -> Self =/= undefined andalso (Self ! released), ok end}
    end.
