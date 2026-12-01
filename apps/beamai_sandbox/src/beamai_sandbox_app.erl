%%%-------------------------------------------------------------------
%%% @doc beamai_sandbox 应用：只起一个登记处进程（合成挂载点、遮罩文件、探测缓存）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_sandbox_app).

-behaviour(application).
-behaviour(supervisor).

-export([start/2, stop/1, init/1]).

start(_Type, _Args) ->
    supervisor:start_link({local, beamai_sandbox_sup}, ?MODULE, []).

stop(_State) -> ok.

init([]) ->
    {ok, {#{strategy => one_for_one, intensity => 5, period => 10},
          [#{id => beamai_sandbox_registry,
             start => {beamai_sandbox_registry, start_link, []},
             shutdown => 5000}]}}.
