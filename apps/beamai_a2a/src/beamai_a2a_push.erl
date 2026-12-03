%%%-------------------------------------------------------------------
%%% @doc A2A 1.0 推送通知投递
%%%
%%% 推送配置存在任务存储里（{@link beamai_a2a_store}）；任务进程缓存自己的
%%% 配置，每产生一个事件调用 {@link deliver/3}。本模块只管投递：
%%%
%%% - 每份配置（`{TaskId, ConfigId}'）一个投递进程，事件按产生顺序 `POST'：
%%%   ```
%%%   Content-Type: application/a2a+json
%%%   Authorization: <scheme> <credentials>      （配置里有 authentication 时）
%%%   X-A2A-Notification-Token: <token>          （配置里有 token 时）
%%%   '''
%%%   体是 StreamResponse；
%%% - 失败按指数退避重试，至少投递一次（接收端应幂等）；
%%% - 投递进程空闲一分钟自行退出；
%%% - {@link check_url/2}：SSRF 闸，建配置时由操作层调用。
%%%
%%% 推送服务没起（未启动 beamai_a2a 应用）时投递静默跳过。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_push).

-behaviour(gen_server).

-export([
    start_link/0,
    start_link/1,
    stop/0,
    deliver/3,
    check_url/2,
    stats/0
]).

-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2, code_change/3]).

-define(SERVER, ?MODULE).
-define(CALL_TIMEOUT, 10000).
-define(DEFAULT_RETRIES, 3).
-define(DEFAULT_RETRY_DELAY, 1000).
-define(MAX_RETRY_DELAY, 30000).
-define(HTTP_TIMEOUT, 10000).
-define(WORKER_IDLE, 60000).

-record(state, {
    workers = #{} :: #{{binary(), binary()} => pid()},
    monitors = #{} :: #{reference() => {binary(), binary()}},
    retries :: non_neg_integer(),
    retry_delay :: pos_integer(),
    stats = #{sent => 0, failed => 0, retries => 0} :: map()
}).

%%====================================================================
%% API
%%====================================================================

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    start_link(#{}).

%% @doc 启动推送服务（Opts：retries、retry_delay）
-spec start_link(map()) -> {ok, pid()} | {error, term()}.
start_link(Opts) ->
    gen_server:start_link({local, ?SERVER}, ?MODULE, Opts, []).

-spec stop() -> ok.
stop() ->
    gen_server:stop(?SERVER).

%% @doc 把一个 StreamResponse 投给若干配置（异步）
-spec deliver(binary(), [map()], map()) -> ok.
deliver(_TaskId, [], _Payload) ->
    ok;
deliver(TaskId, Configs, Payload) ->
    case whereis(?SERVER) of
        undefined -> ok;
        Pid -> gen_server:cast(Pid, {deliver, TaskId, Configs, Payload})
    end.

%% @doc 统计
-spec stats() -> map().
stats() ->
    gen_server:call(?SERVER, stats, ?CALL_TIMEOUT).

%%====================================================================
%% SSRF 闸
%%====================================================================

%% @doc 校验 webhook URL（scheme 与目标地址）
%%
%% 缺省拒绝回环、私网、链路本地、CGNAT 地址与 `localhost'；主机名先解析再检查。
-spec check_url(binary(), boolean()) -> ok | {error, {invalid_webhook_url, binary()}}.
check_url(Url, AllowPrivate) ->
    case uri_string:parse(Url) of
        #{scheme := Scheme, host := Host} when Scheme =:= <<"https">>; Scheme =:= <<"http">> ->
            case AllowPrivate of
                true -> ok;
                false -> check_host(Host)
            end;
        #{} ->
            {error, {invalid_webhook_url, <<"scheme must be http or https">>}};
        _ ->
            {error, {invalid_webhook_url, <<"malformed URL">>}}
    end.

check_host(Host0) ->
    Host = string:trim(Host0, both, "[]"),
    case string:lowercase(Host) of
        <<"localhost">> -> private_error();
        <<"localhost.", _/binary>> -> private_error();
        _ ->
            Addrs = case inet:parse_address(binary_to_list(Host)) of
                {ok, Ip} -> [Ip];
                {error, _} -> resolve(binary_to_list(Host))
            end,
            case Addrs of
                [] -> {error, {invalid_webhook_url, <<"host does not resolve">>}};
                _ ->
                    case lists:any(fun is_private/1, Addrs) of
                        true -> private_error();
                        false -> ok
                    end
            end
    end.

resolve(Host) ->
    V4 = case inet:getaddrs(Host, inet) of {ok, A} -> A; _ -> [] end,
    V6 = case inet:getaddrs(Host, inet6) of {ok, B} -> B; _ -> [] end,
    V4 ++ V6.

private_error() ->
    {error, {invalid_webhook_url, <<"private, loopback or link-local addresses are not allowed">>}}.

is_private({0, _, _, _}) -> true;
is_private({10, _, _, _}) -> true;
is_private({127, _, _, _}) -> true;
is_private({169, 254, _, _}) -> true;
is_private({172, B, _, _}) when B >= 16, B =< 31 -> true;
is_private({192, 168, _, _}) -> true;
is_private({100, B, _, _}) when B >= 64, B =< 127 -> true;
is_private({0, 0, 0, 0, 0, 0, 0, 0}) -> true;
is_private({0, 0, 0, 0, 0, 0, 0, 1}) -> true;
is_private({0, 0, 0, 0, 0, 16#ffff, A, B}) ->
    is_private({A bsr 8, A band 255, B bsr 8, B band 255});
is_private({A, _, _, _, _, _, _, _}) when A band 16#fe00 =:= 16#fc00 -> true;
is_private({A, _, _, _, _, _, _, _}) when A band 16#ffc0 =:= 16#fe80 -> true;
is_private(_) -> false.

%%====================================================================
%% gen_server
%%====================================================================

init(Opts) ->
    process_flag(trap_exit, true),
    {ok, #state{
        retries = maps:get(retries, Opts, ?DEFAULT_RETRIES),
        retry_delay = maps:get(retry_delay, Opts, ?DEFAULT_RETRY_DELAY)
    }}.

handle_call(stats, _From, S) ->
    {reply, (S#state.stats)#{workers => map_size(S#state.workers)}, S};
handle_call(_Req, _From, S) ->
    {reply, {error, unknown_request}, S}.

handle_cast({deliver, TaskId, Configs, Payload}, S) ->
    S1 = lists:foldl(fun(#{<<"id">> := Id} = Cfg, Acc) ->
        {Pid, Acc1} = ensure_worker({TaskId, Id}, Acc),
        Pid ! {deliver, Cfg, Payload},
        Acc1
    end, S, Configs),
    {noreply, S1};
handle_cast({stat, Key, N}, S) ->
    {noreply, S#state{stats = maps:update_with(Key, fun(V) -> V + N end, N, S#state.stats)}};
handle_cast(_Msg, S) ->
    {noreply, S}.

handle_info({'DOWN', Ref, process, _Pid, _Reason}, S) ->
    case maps:take(Ref, S#state.monitors) of
        {Key, Mons} ->
            {noreply, S#state{monitors = Mons, workers = maps:remove(Key, S#state.workers)}};
        error ->
            {noreply, S}
    end;
handle_info({'EXIT', _Pid, _Reason}, S) ->
    {noreply, S};
handle_info(_Info, S) ->
    {noreply, S}.

terminate(_Reason, S) ->
    maps:foreach(fun(_, Pid) -> exit(Pid, shutdown) end, S#state.workers),
    ok.

code_change(_OldVsn, S, _Extra) ->
    {ok, S}.

%%====================================================================
%% 投递进程
%%====================================================================

ensure_worker(Key, #state{workers = W} = S) ->
    case maps:get(Key, W, undefined) of
        Pid when is_pid(Pid) ->
            {Pid, S};
        undefined ->
            Server = self(),
            Retries = S#state.retries,
            Delay = S#state.retry_delay,
            {Pid, Ref} = spawn_opt(fun() -> worker_loop(Server, Retries, Delay) end, [link, monitor]),
            {Pid, S#state{workers = W#{Key => Pid}, monitors = (S#state.monitors)#{Ref => Key}}}
    end.

worker_loop(Server, Retries, Delay) ->
    receive
        {deliver, Cfg, Payload} ->
            deliver_one(Cfg, beamai_utils:encode_json(Payload), 0, Server, Retries, Delay),
            worker_loop(Server, Retries, Delay)
    after ?WORKER_IDLE ->
        ok
    end.

deliver_one(Cfg, Body, Attempt, Server, Retries, Delay) ->
    case post(Cfg, Body) of
        ok ->
            gen_server:cast(Server, {stat, sent, 1});
        {error, _Reason} when Attempt < Retries ->
            gen_server:cast(Server, {stat, retries, 1}),
            timer:sleep(min(Delay bsl Attempt, ?MAX_RETRY_DELAY)),
            deliver_one(Cfg, Body, Attempt + 1, Server, Retries, Delay);
        {error, _Reason} ->
            gen_server:cast(Server, {stat, failed, 1})
    end.

post(Cfg, Body) ->
    Headers0 = case maps:get(<<"authentication">>, Cfg, undefined) of
        #{<<"scheme">> := Scheme} = Auth ->
            Cred = maps:get(<<"credentials">>, Auth, <<>>),
            [{<<"Authorization">>, <<Scheme/binary, " ", Cred/binary>>}];
        _ -> []
    end,
    Headers = case maps:get(<<"token">>, Cfg, undefined) of
        Token when is_binary(Token) -> [{<<"X-A2A-Notification-Token">>, Token} | Headers0];
        _ -> Headers0
    end,
    Opts = #{timeout => ?HTTP_TIMEOUT, headers => Headers},
    case beamai_http:post(maps:get(<<"url">>, Cfg), <<"application/a2a+json">>, Body, Opts) of
        {ok, _} -> ok;
        {error, _} = Error -> Error
    end.
