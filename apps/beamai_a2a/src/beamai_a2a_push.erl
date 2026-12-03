%%%-------------------------------------------------------------------
%%% @doc A2A 1.0 推送通知（Webhook）
%%%
%%% - 每个任务可有多份 `TaskPushNotificationConfig'（以 `{TaskId, ConfigId}' 为键）；
%%% - 任务每产生一个事件（statusUpdate / artifactUpdate），向该任务的每份配置
%%%   `POST' 一个 StreamResponse：
%%%   ```
%%%   Content-Type: application/a2a+json
%%%   Authorization: <scheme> <credentials>      （配置里有 authentication 时）
%%%   X-A2A-Notification-Token: <token>          （配置里有 token 时）
%%%   '''
%%% - 每份配置一个投递进程，事件按产生顺序投递；失败按指数退避重试，
%%%   至少投递一次（接收端应幂等）；
%%% - SSRF 闸：缺省拒绝回环、私网、链路本地、CGNAT 地址与 `localhost'，
%%%   主机名会先解析再检查；`allow_private => true' 放开（测试用）。
%%%
%%% 配置在任务进程结束时由 server 清掉（{@link delete_task/1}）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_push).

-behaviour(gen_server).

-export([
    start_link/0,
    start_link/1,
    stop/0,

    %% 配置 CRUD
    create/3,
    get/2,
    list/3,
    delete/2,
    delete_task/1,

    %% 投递
    notify/2,

    %% 工具
    check_url/2,
    stats/0
]).

-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2, code_change/3]).

-compile({no_auto_import, [get/1]}).

-define(SERVER, ?MODULE).
-define(TABLE, beamai_a2a_push_configs).
-define(CALL_TIMEOUT, 10000).
-define(DEFAULT_RETRIES, 3).
-define(DEFAULT_RETRY_DELAY, 1000).
-define(MAX_RETRY_DELAY, 30000).
-define(HTTP_TIMEOUT, 10000).

-record(state, {
    workers = #{} :: #{{binary(), binary()} => pid()},
    monitors = #{} :: #{reference() => {binary(), binary()}},
    retries :: non_neg_integer(),
    retry_delay :: pos_integer(),
    stats = #{sent => 0, failed => 0, retries => 0} :: map()
}).

%%====================================================================
%% 生命周期
%%====================================================================

%% @doc 启动推送服务
-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    start_link(#{}).

%% @doc 启动推送服务（Opts：retries、retry_delay）
-spec start_link(map()) -> {ok, pid()} | {error, term()}.
start_link(Opts) ->
    gen_server:start_link({local, ?SERVER}, ?MODULE, Opts, []).

%% @doc 停止
-spec stop() -> ok.
stop() ->
    gen_server:stop(?SERVER).

%%====================================================================
%% 配置 CRUD
%%====================================================================

%% @doc 新建配置
%%
%% Config 是已校验的 TaskPushNotificationConfig JSON；`id' 缺省生成。
%% Opts：`max_configs'（缺省 10）、`allow_private'（缺省 false）。
-spec create(binary(), map(), map()) -> {ok, map()} | {error, term()}.
create(TaskId, Config, Opts) ->
    case check_url(maps:get(<<"url">>, Config), maps:get(allow_private, Opts, false)) of
        ok -> gen_server:call(?SERVER, {create, TaskId, Config, Opts}, ?CALL_TIMEOUT);
        Error -> Error
    end.

%% @doc 查一份配置
-spec get(binary(), binary()) -> {ok, map()} | {error, not_found}.
get(TaskId, Id) ->
    case ets:lookup(?TABLE, {TaskId, Id}) of
        [{_, Cfg, _}] -> {ok, Cfg};
        [] -> {error, not_found}
    end.

%% @doc 列出某任务的配置（按创建顺序分页）
-spec list(binary(), pos_integer() | undefined, binary() | undefined) ->
    {ok, [map()], binary()} | {error, invalid_page_token}.
list(TaskId, PageSize0, PageToken) ->
    PageSize = case PageSize0 of
        N when is_integer(N), N > 0 -> min(N, 100);
        _ -> 100
    end,
    All = lists:keysort(1, [{Created, Cfg} || [Cfg, Created] <-
                            ets:match(?TABLE, {{TaskId, '_'}, '$1', '$2'})]),
    case decode_offset(PageToken) of
        {ok, Offset} ->
            Rest = safe_nthtail(Offset, All),
            {Page, Remaining} = safe_split(PageSize, Rest),
            Next = case Remaining of
                [] -> <<>>;
                _ -> encode_offset(Offset + PageSize)
            end,
            {ok, [Cfg || {_, Cfg} <- Page], Next};
        error ->
            {error, invalid_page_token}
    end.

%% @doc 删一份配置（幂等）
-spec delete(binary(), binary()) -> ok.
delete(TaskId, Id) ->
    gen_server:call(?SERVER, {delete, TaskId, Id}, ?CALL_TIMEOUT).

%% @doc 删某任务的全部配置
-spec delete_task(binary()) -> ok.
delete_task(TaskId) ->
    case whereis(?SERVER) of
        undefined -> ok;
        _ -> gen_server:cast(?SERVER, {delete_task, TaskId})
    end.

%%====================================================================
%% 投递
%%====================================================================

%% @doc 把一个 StreamResponse 投给任务的全部配置（异步；没有配置时零开销）
-spec notify(binary(), map()) -> ok.
notify(TaskId, StreamResponse) ->
    case ets:info(?TABLE, size) of
        undefined -> ok;
        0 -> ok;
        _ ->
            case ets:match(?TABLE, {{TaskId, '_'}, '_', '_'}) of
                [] -> ok;
                _ -> gen_server:cast(?SERVER, {notify, TaskId, StreamResponse})
            end
    end.

%% @doc 统计
-spec stats() -> map().
stats() ->
    gen_server:call(?SERVER, stats, ?CALL_TIMEOUT).

%%====================================================================
%% SSRF 闸
%%====================================================================

%% @doc 校验 webhook URL（scheme 与目标地址）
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
    ets:new(?TABLE, [named_table, protected, set, {read_concurrency, true}]),
    {ok, #state{
        retries = maps:get(retries, Opts, ?DEFAULT_RETRIES),
        retry_delay = maps:get(retry_delay, Opts, ?DEFAULT_RETRY_DELAY)
    }}.

handle_call({create, TaskId, Config, Opts}, _From, S) ->
    Max = maps:get(max_configs, Opts, 10),
    Count = length(ets:match(?TABLE, {{TaskId, '_'}, '_', '_'})),
    Id = case maps:get(<<"id">>, Config, undefined) of
        undefined -> beamai_id:gen_id(<<"push">>);
        Given -> Given
    end,
    Exists = ets:member(?TABLE, {TaskId, Id}),
    case Exists orelse Count < Max of
        true ->
            Cfg = Config#{<<"id">> => Id, <<"taskId">> => TaskId},
            Created = erlang:unique_integer([monotonic]),
            ets:insert(?TABLE, {{TaskId, Id}, Cfg, Created}),
            S1 = stop_worker({TaskId, Id}, S),
            {reply, {ok, Cfg}, S1};
        false ->
            {reply, {error, too_many_configs}, S}
    end;

handle_call({delete, TaskId, Id}, _From, S) ->
    ets:delete(?TABLE, {TaskId, Id}),
    {reply, ok, stop_worker({TaskId, Id}, S)};

handle_call(stats, _From, S) ->
    {reply, (S#state.stats)#{configs => ets:info(?TABLE, size),
                             workers => map_size(S#state.workers)}, S};

handle_call(_Req, _From, S) ->
    {reply, {error, unknown_request}, S}.

handle_cast({notify, TaskId, Payload}, S) ->
    Keys = [{TaskId, Id} || [Id] <- ets:match(?TABLE, {{TaskId, '$1'}, '_', '_'})],
    S1 = lists:foldl(fun(Key, Acc) ->
        {Pid, Acc1} = ensure_worker(Key, Acc),
        Pid ! {deliver, Payload},
        Acc1
    end, S, Keys),
    {noreply, S1};

handle_cast({delete_task, TaskId}, S) ->
    Keys = [{TaskId, Id} || [Id] <- ets:match(?TABLE, {{TaskId, '$1'}, '_', '_'})],
    S1 = lists:foldl(fun(Key, Acc) ->
        ets:delete(?TABLE, Key),
        stop_worker(Key, Acc)
    end, S, Keys),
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
            {Pid, Ref} = spawn_opt(fun() -> worker_loop(Key, Server, Retries, Delay) end,
                                   [link, monitor]),
            {Pid, S#state{workers = W#{Key => Pid},
                          monitors = (S#state.monitors)#{Ref => Key}}}
    end.

stop_worker(Key, #state{workers = W} = S) ->
    case maps:take(Key, W) of
        {Pid, W1} ->
            Pid ! stop,
            S#state{workers = W1};
        error ->
            S
    end.

worker_loop(Key, Server, Retries, Delay) ->
    receive
        stop ->
            ok;
        {deliver, Payload} ->
            case ets:lookup(?TABLE, Key) of
                [{_, Cfg, _}] ->
                    deliver(Cfg, Payload, 0, Server, Retries, Delay),
                    worker_loop(Key, Server, Retries, Delay);
                [] ->
                    ok
            end
    end.

deliver(Cfg, Payload, Attempt, Server, Retries, Delay) ->
    Body = beamai_utils:encode_json(Payload),
    case post(Cfg, Body) of
        ok ->
            gen_server:cast(Server, {stat, sent, 1});
        {error, _Reason} when Attempt < Retries ->
            gen_server:cast(Server, {stat, retries, 1}),
            receive
                stop -> exit(normal)
            after min(Delay bsl Attempt, ?MAX_RETRY_DELAY) ->
                deliver(Cfg, Payload, Attempt + 1, Server, Retries, Delay)
            end;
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

%%====================================================================
%% 分页游标
%%====================================================================

encode_offset(N) ->
    base64:encode(<<"o:", (integer_to_binary(N))/binary>>, #{mode => urlsafe, padding => false}).

decode_offset(undefined) -> {ok, 0};
decode_offset(<<>>) -> {ok, 0};
decode_offset(Token) ->
    try base64:decode(Token, #{mode => urlsafe, padding => false}) of
        <<"o:", N/binary>> -> {ok, binary_to_integer(N)};
        _ -> error
    catch _:_ -> error
    end.

safe_nthtail(N, L) when N >= length(L) -> [];
safe_nthtail(N, L) -> lists:nthtail(N, L).

safe_split(N, L) when N >= length(L) -> {L, []};
safe_split(N, L) -> lists:split(N, L).
