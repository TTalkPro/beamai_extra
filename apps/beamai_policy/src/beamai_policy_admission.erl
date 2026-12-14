%%%-------------------------------------------------------------------
%%% @doc 模型调用并发准入：在途票据池 + 限流快照（对照 clj-agent `im.ttalk.agent.admission`
%%% 与 `provider.common.rate-limit`，designs/provider-reliability.md §5 §6；Keelson
%%% `ChatAdmission` / `RateLimitInfo`）。
%%%
%%% - **按键分池**：每个键 `permits' 张票（缺省 8），键通常是 `<<"provider/model">>'。
%%% - **排队可设时限**：没票就排队（先来先得）；`timeout' 到点还没轮到 →
%%%   `{error, timeout}'（filter 里抛 `{admission_timeout, Key}'）。缺省不设时限。
%%% - **还票移交**：还票时直接交给队首等待者（不经可用数，防插队）。
%%% - **持票进程挂了自动还票**：票据池 monitor 每个持票 / 排队进程。
%%% - **无全局单例**：宿主 `start_link/1' 起一个、自己持有；要共享就把同一个池传给
%%%   多个 ChatClient 的 filter。
%%%
%%% ```
%%% {ok, Pool} = beamai_policy_admission:start_link(#{permits => 4}),
%%% F = beamai_policy_admission:filter(Pool, #{timeout => 30000}),
%%% CC = beamai_chat_client:new(#{}, [F]),
%%% {ok, Permit} = beamai_policy_admission:acquire(Pool, <<"anthropic/claude">>, 5000),
%%% ok = beamai_policy_admission:release(Pool, Permit),
%%% R = beamai_policy_admission:with_permit(Pool, <<"k">>, infinity, fun() -> work end),
%%% 0 = beamai_policy_admission:in_flight(Pool, <<"k">>),
%%% 0 = beamai_policy_admission:in_flight(Pool),
%%% 0 = beamai_policy_admission:waiting(Pool, <<"k">>),
%%% Snap = beamai_policy_admission:rate_limit(Pool, <<"anthropic/claude">>),
%%% #{requests_remaining := 99} = beamai_policy_admission:parse_rate_limit(
%%%     #{<<"remaining-requests">> => <<"99">>}),
%%% Key = beamai_policy_admission:default_key(ChatReq),
%%% F0 = beamai_policy_admission:filter(Pool),
%%% ok = beamai_policy_admission:stop(Pool).
%%% '''
%%%
%%% ═══ 与重试的关系 ═══ beamai 的重试在 provider 内部（filter 栈之下），filter 包不进
%%% 去，所以**一次逻辑调用（含它的重试与退避）占一张票**；clj 把取票放进重试循环里、
%%% 退避不占票，这里做不到（要做得改 beamai，不改）。
%%%
%%% ═══ 限流快照 ═══ beamai 的 HTTP provider 已把 `anthropic-ratelimit-*' / `x-ratelimit-*' /
%%% `retry-after' 响应头收进响应 `metadata.rate_limit'（去掉厂商前缀的原始键值）。filter 在
%%% 每次成功调用后把它折成统一形状
%%% `#{requests_limit, requests_remaining, requests_reset, tokens_limit, tokens_remaining,
%%% tokens_reset, retry_after}'（缺哪格就没有哪格），按键记进票据池，`rate_limit/2' 读最近
%%% 一次；`on_rate_limit' 回调可实时拿到。⚠ beamai 只在**成功**响应上带这些头（429 只
%%% 留下 Retry-After 用于重试退避），所以快照反映的是最近一次成功调用时的额度。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_policy_admission).

-behaviour(gen_server).

-export([start_link/0, start_link/1, stop/1]).
-export([acquire/3, release/2, with_permit/4, in_flight/1, in_flight/2, waiting/2]).
-export([filter/1, filter/2, default_key/1, rate_limit/2, parse_rate_limit/1]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).

-define(DEFAULT_PERMITS, 8).
-define(DEFAULT_KEY, <<"default">>).

-type pool() :: pid() | atom().
-type permit() :: reference().
-export_type([pool/0, permit/0]).

%%====================================================================
%% 生命周期
%%====================================================================

%% @doc 起票据池（缺省每键 8 张票），与调用进程 link。
-spec start_link() -> {ok, pid()}.
start_link() -> start_link(#{}).

%% @doc 起票据池。Opts：`permits'（每键票数，缺省 8）、`name'（可选注册名，atom）。
-spec start_link(map()) -> {ok, pid()} | {error, term()}.
start_link(Opts) ->
    Permits = case maps:get(permits, Opts, ?DEFAULT_PERMITS) of
                  N when is_integer(N), N > 0 -> N;
                  _ -> ?DEFAULT_PERMITS
              end,
    case maps:get(name, Opts, undefined) of
        undefined -> gen_server:start_link(?MODULE, Permits, []);
        Name when is_atom(Name) -> gen_server:start_link({local, Name}, ?MODULE, Permits, [])
    end.

%% @doc 停票据池（排队中的调用收到 `{error, stopped}'）。
-spec stop(pool()) -> ok.
stop(Pool) -> gen_server:stop(Pool).

%%====================================================================
%% 票据
%%====================================================================

%% @doc 取一张票：有空位立即给，否则排队；Timeout 毫秒（或 infinity）内没轮到 →
%% `{error, timeout}'。调用进程挂了，票（或排队位置）自动作废。
-spec acquire(pool(), term(), timeout()) -> {ok, permit()} | {error, timeout | stopped}.
acquire(Pool, Key, Timeout) ->
    gen_server:call(Pool, {acquire, Key, Timeout}, infinity).

%% @doc 还一张票（幂等：重复还 / 未知票直接 ok）。
-spec release(pool(), permit()) -> ok.
release(Pool, Permit) ->
    gen_server:call(Pool, {release, Permit}, infinity).

%% @doc 取票 → 跑 Fun → 还票（Fun 抛错也还）。取票超时抛 `{admission_timeout, Key}'。
-spec with_permit(pool(), term(), timeout(), fun(() -> T)) -> T.
with_permit(Pool, Key, Timeout, Fun) ->
    case acquire(Pool, Key, Timeout) of
        {ok, Permit} ->
            try Fun()
            after release(Pool, Permit)
            end;
        {error, timeout} ->
            throw({admission_timeout, Key});
        {error, Reason} ->
            throw({admission_failed, Key, Reason})
    end.

%% @doc 所有键当前占着票的调用数（观测用）。
-spec in_flight(pool()) -> non_neg_integer().
in_flight(Pool) -> gen_server:call(Pool, in_flight).

%% @doc 某键当前占着票的调用数。
-spec in_flight(pool(), term()) -> non_neg_integer().
in_flight(Pool, Key) -> gen_server:call(Pool, {in_flight, Key}).

%% @doc 某键正在排队的调用数。
-spec waiting(pool(), term()) -> non_neg_integer().
waiting(Pool, Key) -> gen_server:call(Pool, {waiting, Key}).

%%====================================================================
%% filter / 限流快照
%%====================================================================

%% @doc 准入 filter（缺省选项：键 = default_key/1，不设排队时限）。
-spec filter(pool()) -> beamai_filter:filter().
filter(Pool) -> filter(Pool, #{}).

%% @doc 准入 filter（around_chat）：取票 → 调内层 → 还票；成功响应带限流头时记快照。
%%
%% Opts：`key_fn'（`fun(ChatReq) -> Key'，缺省 default_key/1）、`timeout'（排队时限，
%% 缺省 infinity；超时抛 `{admission_timeout, Key}'，chat 链收成 `{error, _}'）、
%% `on_rate_limit'（`fun(Key, Snapshot) -> any()'）。
%%
%% 建议放在 filters 列表**靠内**（离模型近）：外层的压缩 / 记忆等纯计算不该占票。
-spec filter(pool(), map()) -> beamai_filter:filter().
filter(Pool, Opts) when is_map(Opts) ->
    KeyFn = maps:get(key_fn, Opts, fun default_key/1),
    Timeout = maps:get(timeout, Opts, infinity),
    OnRL = maps:get(on_rate_limit, Opts, undefined),
    beamai_filter:new(<<"admission">>, #{
        around_chat => fun(Req, _FCtx, Next) ->
            Key = try KeyFn(Req) catch _:_ -> ?DEFAULT_KEY end,
            Resp = with_permit(Pool, Key, Timeout, fun() -> Next(Req) end),
            observe_rate_limit(Pool, Key, Resp, OnRL),
            Resp
        end
    }).

%% @doc 缺省池键：`<<"provider/model">>'（模型取本次 opts 的 `model'，其次 ChatClient
%% 的 LLM 配置；拿不到 → `<<"default">>'）。
-spec default_key(map()) -> binary().
default_key(Req) ->
    Cfg = case catch beamai_chat_client:chat_model(
                       beamai_context:get_chat_client(maps:get(context, Req, undefined))) of
              {ok, C} when is_map(C) -> C;
              _ -> #{}
          end,
    Model = case maps:get(opts, Req, #{}) of
                #{model := M} -> M;
                _ -> maps:get(model, Cfg, undefined)
            end,
    case {provider_text(maps:get(provider, Cfg, undefined)), Model} of
        {<<>>, undefined} -> ?DEFAULT_KEY;
        {P, undefined} -> P;
        {P, M1} -> <<P/binary, "/", (text(M1))/binary>>
    end.

%% @doc 某键最近一次记下的限流快照（没有 → undefined）。
-spec rate_limit(pool(), term()) -> map() | undefined.
rate_limit(Pool, Key) -> gen_server:call(Pool, {rate_limit, Key}).

%% @doc 响应 `metadata.rate_limit'（beamai 去掉厂商前缀后的头 → 值）折成统一快照；
%% 全空 → undefined。同时认 OpenAI 的 `limit-requests' 与 Anthropic 的 `requests-limit'
%% 两种词序；数值头转整数（小数四舍五入），reset 保留原文。
-spec parse_rate_limit(map() | undefined) -> map() | undefined.
parse_rate_limit(RL) when is_map(RL) ->
    Norm = maps:fold(fun(K, V, Acc) -> Acc#{string:lowercase(text(K)) => V} end, #{}, RL),
    Fields = [{requests_limit, number, [<<"limit-requests">>, <<"requests-limit">>]},
              {requests_remaining, number, [<<"remaining-requests">>, <<"requests-remaining">>]},
              {requests_reset, text, [<<"reset-requests">>, <<"requests-reset">>]},
              {tokens_limit, number, [<<"limit-tokens">>, <<"tokens-limit">>]},
              {tokens_remaining, number, [<<"remaining-tokens">>, <<"tokens-remaining">>]},
              {tokens_reset, text, [<<"reset-tokens">>, <<"tokens-reset">>]},
              {retry_after, number, [<<"retry-after">>]}],
    Snap = lists:foldl(fun({Field, Kind, Names}, Acc) ->
                           case first_value(Names, Norm) of
                               undefined -> Acc;
                               V -> case convert(Kind, V) of
                                        undefined -> Acc;
                                        C -> Acc#{Field => C}
                                    end
                           end
                       end, #{}, Fields),
    case map_size(maps:remove(retry_after, Snap)) of
        0 -> undefined;
        _ -> Snap
    end;
parse_rate_limit(_) ->
    undefined.

%%====================================================================
%% gen_server
%%====================================================================

%% @doc gen_server 回调：初始化票据池状态。
-spec init(pos_integer()) -> {ok, map()}.
init(Permits) ->
    {ok, #{permits => Permits,
           pools => #{},          %% Key => #{available, waiters => queue:queue(Waiter)}
           holders => #{},        %% Permit => {Key, MRef}
           mons => #{},           %% MRef => {holder, Permit} | {waiter, Key, WRef}
           waiters => #{},        %% WRef => {Key, From, MRef, TRef}
           rate => #{}}}.

%% @doc gen_server 回调：取票 / 还票 / 观测。
-spec handle_call(term(), gen_server:from(), map()) -> {reply, term(), map()} | {noreply, map()}.
handle_call({acquire, Key, Timeout}, {Pid, _} = From, #{permits := Permits} = S) ->
    Pool = maps:get(Key, maps:get(pools, S), #{available => Permits, waiters => queue:new()}),
    case maps:get(available, Pool) of
        N when N > 0 ->
            {Permit, S1} = grant(Key, Pid, S),
            {reply, {ok, Permit}, put_pool(Key, Pool#{available => N - 1}, S1)};
        0 when Timeout =:= 0 ->
            {reply, {error, timeout}, S};
        0 ->
            WRef = make_ref(),
            MRef = monitor(process, Pid),
            TRef = case Timeout of
                       infinity -> undefined;
                       T -> erlang:send_after(T, self(), {waiter_timeout, WRef})
                   end,
            S1 = S#{waiters => (maps:get(waiters, S))#{WRef => {Key, From, MRef, TRef}},
                    mons => (maps:get(mons, S))#{MRef => {waiter, Key, WRef}}},
            Pool1 = Pool#{waiters => queue:in(WRef, maps:get(waiters, Pool))},
            {noreply, put_pool(Key, Pool1, S1)}
    end;
handle_call({release, Permit}, _From, S) ->
    {reply, ok, do_release(Permit, S)};
handle_call(in_flight, _From, #{permits := P, pools := Pools} = S) ->
    {reply, lists:sum([P - maps:get(available, Pool) || Pool <- maps:values(Pools)]), S};
handle_call({in_flight, Key}, _From, #{permits := P, pools := Pools} = S) ->
    {reply, case maps:find(Key, Pools) of
                {ok, #{available := A}} -> P - A;
                error -> 0
            end, S};
handle_call({waiting, Key}, _From, #{pools := Pools} = S) ->
    {reply, case maps:find(Key, Pools) of
                {ok, #{waiters := Q}} -> queue:len(Q);
                error -> 0
            end, S};
handle_call({rate_limit, Key}, _From, #{rate := R} = S) ->
    {reply, maps:get(Key, R, undefined), S};
handle_call(_Other, _From, S) ->
    {reply, {error, unknown_call}, S}.

%% @doc gen_server 回调：记限流快照。
-spec handle_cast(term(), map()) -> {noreply, map()}.
handle_cast({rate_limit, Key, Snap}, #{rate := R} = S) ->
    {noreply, S#{rate => R#{Key => Snap}}};
handle_cast(_Msg, S) ->
    {noreply, S}.

%% @doc gen_server 回调：持票 / 排队进程退出、排队超时。
-spec handle_info(term(), map()) -> {noreply, map()}.
handle_info({'DOWN', MRef, process, _Pid, _Reason}, #{mons := Mons} = S) ->
    case maps:get(MRef, Mons, undefined) of
        {holder, Permit} -> {noreply, do_release(Permit, S)};
        {waiter, Key, WRef} -> {noreply, drop_waiter(Key, WRef, S)};
        undefined -> {noreply, S}
    end;
handle_info({waiter_timeout, WRef}, #{waiters := Ws} = S) ->
    case maps:get(WRef, Ws, undefined) of
        {Key, From, MRef, _TRef} ->
            demonitor(MRef, [flush]),
            gen_server:reply(From, {error, timeout}),
            S1 = S#{mons => maps:remove(MRef, maps:get(mons, S))},
            {noreply, drop_waiter(Key, WRef, S1)};
        undefined ->
            {noreply, S}
    end;
handle_info(_Msg, S) ->
    {noreply, S}.

%% @doc gen_server 回调：停池时给还在排队的调用回 `{error, stopped}'。
-spec terminate(term(), map()) -> ok.
terminate(_Reason, #{waiters := Ws}) ->
    maps:foreach(fun(_WRef, {_Key, From, _MRef, _TRef}) ->
                     gen_server:reply(From, {error, stopped})
                 end, Ws),
    ok.

%%====================================================================
%% 内部
%%====================================================================

grant(Key, Pid, S) ->
    Permit = make_ref(),
    MRef = monitor(process, Pid),
    {Permit, S#{holders => (maps:get(holders, S))#{Permit => {Key, MRef}},
                mons => (maps:get(mons, S))#{MRef => {holder, Permit}}}}.

do_release(Permit, #{holders := Hs} = S) ->
    case maps:take(Permit, Hs) of
        error ->
            S;
        {{Key, MRef}, Hs1} ->
            demonitor(MRef, [flush]),
            S1 = S#{holders => Hs1, mons => maps:remove(MRef, maps:get(mons, S))},
            hand_off(Key, S1)
    end.

%% 有等待者 → 票直接移交给队首；否则可用数 +1
hand_off(Key, S) ->
    Pool = maps:get(Key, maps:get(pools, S)),
    case queue:out(maps:get(waiters, Pool)) of
        {empty, _} ->
            put_pool(Key, Pool#{available => maps:get(available, Pool) + 1}, S);
        {{value, WRef}, Q1} ->
            Pool1 = Pool#{waiters => Q1},
            case maps:take(WRef, maps:get(waiters, S)) of
                error ->
                    hand_off(Key, put_pool(Key, Pool1, S));
                {{Key, {Pid, _} = From, MRef, TRef}, Ws1} ->
                    cancel_timer(TRef),
                    demonitor(MRef, [flush]),
                    S1 = S#{waiters => Ws1, mons => maps:remove(MRef, maps:get(mons, S))},
                    {Permit, S2} = grant(Key, Pid, put_pool(Key, Pool1, S1)),
                    gen_server:reply(From, {ok, Permit}),
                    S2
            end
    end.

drop_waiter(Key, WRef, S) ->
    S1 = case maps:take(WRef, maps:get(waiters, S)) of
             {{_, _, MRef, TRef}, Ws1} ->
                 cancel_timer(TRef),
                 S#{waiters => Ws1, mons => maps:remove(MRef, maps:get(mons, S))};
             error ->
                 S
         end,
    case maps:find(Key, maps:get(pools, S1)) of
        {ok, #{waiters := Q} = Pool} ->
            put_pool(Key, Pool#{waiters => queue:filter(fun(W) -> W =/= WRef end, Q)}, S1);
        error ->
            S1
    end.

put_pool(Key, Pool, S) -> S#{pools => (maps:get(pools, S))#{Key => Pool}}.

cancel_timer(undefined) -> ok;
cancel_timer(TRef) -> _ = erlang:cancel_timer(TRef), ok.

observe_rate_limit(Pool, Key, #{response := Response}, OnRL) when is_map(Response) ->
    Meta = maps:get(metadata, Response, #{}),
    case is_map(Meta) andalso parse_rate_limit(maps:get(rate_limit, Meta, undefined)) of
        Snap when is_map(Snap) ->
            gen_server:cast(Pool, {rate_limit, Key, Snap}),
            case OnRL of
                F when is_function(F, 2) -> try F(Key, Snap) catch _:_ -> ok end;
                _ -> ok
            end;
        _ ->
            ok
    end;
observe_rate_limit(_Pool, _Key, _Resp, _OnRL) ->
    ok.

first_value([N | Rest], M) ->
    case maps:find(N, M) of
        {ok, V} -> V;
        error -> first_value(Rest, M)
    end;
first_value([], _M) ->
    undefined.

convert(text, V) ->
    case string:trim(text(V)) of
        <<>> -> undefined;
        T -> T
    end;
convert(number, V) when is_integer(V) -> V;
convert(number, V) when is_float(V) -> round(V);
convert(number, V) ->
    T = string:trim(text(V)),
    case string:to_integer(T) of
        {I, <<>>} when is_integer(I) -> I;
        _ ->
            case string:to_float(T) of
                {F, <<>>} when is_float(F) -> round(F);
                _ -> case T of <<>> -> undefined; _ -> T end
            end
    end.

provider_text(undefined) -> <<>>;
provider_text({custom, Mod}) when is_atom(Mod) -> atom_to_binary(Mod, utf8);
provider_text(P) -> text(P).

text(B) when is_binary(B) -> B;
text(A) when is_atom(A) -> atom_to_binary(A, utf8);
text(L) when is_list(L) ->
    try unicode:characters_to_binary(L) of
        B when is_binary(B) -> B;
        _ -> iolist_to_binary(io_lib:format("~p", [L]))
    catch _:_ -> iolist_to_binary(io_lib:format("~p", [L]))
    end;
text(I) when is_integer(I) -> integer_to_binary(I);
text(T) -> iolist_to_binary(io_lib:format("~p", [T])).
