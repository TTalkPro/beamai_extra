%%%-------------------------------------------------------------------
%%% @doc Process-monitored registry for MCP 2026 subscriptions/listen.
%%%
%%% A subscription is tied to the Cowboy loop process that owns the open SSE
%%% response. Registry callers publish semantic events; delivery is filtered
%%% by the client's negotiated listen capabilities and requested filters.
%%%
%%% == 广播 hub（legacy 也收得到）==
%%%
%%% 同一个 registry 也是 legacy（2025-11-25 及更早）推送流的广播 hub：
%%% Streamable HTTP 的 GET 推送流、SSE 传输的会话流经 subscribe_legacy/3
%%% 登记，收**全部** list_changed / resources/updated（legacy 没有订阅过滤，
%%% 能力位里的 `listChanged' 就是承诺）；modern 监听者仍只收它订阅的类型。
%%% legacy 事件用 SSE `message' 事件类型（legacy 客户端只认它），modern 保持
%%% `notification'。
%%%
%%% 收尾：close_all/1（停机 / 「断开全部」）让每条流优雅结束；registry 自己
%%% 退出时同样通知全部 owner（owner 收到 `subscription_closed'）。
%%% 事件不缓存、不重放：没人在听时发的通知直接丢。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_mcp_subscriptions).

-behaviour(gen_server).

-export([
    start_link/0,
    subscribe/4,
    subscribe_legacy/3,
    unsubscribe/2,
    count/1,
    notify/3,
    close_all/1,
    publish_tool_changed/1,
    publish_prompt_changed/1,
    publish_resource_list_changed/1,
    publish_resource_updated/2
]).

-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2,
         code_change/3]).

-record(subscription, {
    id :: binary(),
    owner :: pid(),
    %% modern：已接受的 listen filter；legacy：原子 legacy（收全部）
    filters :: map() | legacy,
    monitor :: reference()
}).

-record(state, {subscriptions = #{} :: #{binary() => #subscription{}}}).

%%====================================================================
%% API
%%====================================================================

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link(?MODULE, [], []).

%% @doc Register an open SSE stream owner for an already-generated id.
-spec subscribe(pid(), binary(), pid(), map()) -> ok.
subscribe(Registry, Id, Owner, Filters) when is_binary(Id), is_pid(Owner) ->
    gen_server:call(Registry, {subscribe, Id, Owner, Filters}).

%% @doc Register a legacy push stream owner (HTTP GET push stream / SSE
%% transport session). Legacy listeners receive every list_changed and
%% resources/updated notification as SSE `message' events.
-spec subscribe_legacy(pid(), binary(), pid()) -> ok.
subscribe_legacy(Registry, Id, Owner) when is_binary(Id), is_pid(Owner) ->
    gen_server:call(Registry, {subscribe, Id, Owner, legacy}).

%% @doc Remove one listener; unknown ids are ignored.
-spec unsubscribe(pid(), binary()) -> ok.
unsubscribe(Registry, Id) ->
    gen_server:call(Registry, {unsubscribe, Id}).

%% @doc Number of open listeners (modern + legacy).
-spec count(pid()) -> non_neg_integer().
count(Registry) ->
    gen_server:call(Registry, count).

%% @doc Synchronously deliver one notification and return how many listeners
%% received it. The publish_* casts remain the fire-and-forget variants.
-spec notify(pid(), binary(), map()) -> non_neg_integer().
notify(Registry, Method, Params) when is_binary(Method), is_map(Params) ->
    gen_server:call(Registry, {notify, Method, Params}).

%% @doc Gracefully end every open stream (shutdown / "disconnect all") and
%% clear the registry. Returns the number of streams asked to close.
-spec close_all(pid()) -> non_neg_integer().
close_all(Registry) ->
    gen_server:call(Registry, close_all).

%% @doc Tool-list events reach toolsListChanged listeners and all legacy ones.
-spec publish_tool_changed(pid()) -> ok.
publish_tool_changed(Registry) ->
    gen_server:cast(Registry,
                    {publish, <<"notifications/tools/list_changed">>, #{}}).

%% @doc Prompt-list events use the same opt-in stream model.
-spec publish_prompt_changed(pid()) -> ok.
publish_prompt_changed(Registry) ->
    gen_server:cast(Registry,
                    {publish, <<"notifications/prompts/list_changed">>, #{}}).

%% @doc Resource-list events; legacy listeners receive them unconditionally.
-spec publish_resource_list_changed(pid()) -> ok.
publish_resource_list_changed(Registry) ->
    gen_server:cast(Registry,
                    {publish, <<"notifications/resources/list_changed">>, #{}}).

%% @doc Resource content updates are filtered by requested URIs.
-spec publish_resource_updated(pid(), binary()) -> ok.
publish_resource_updated(Registry, Uri) when is_binary(Uri) ->
    gen_server:cast(Registry,
                    {publish, <<"notifications/resources/updated">>,
                     #{<<"uri">> => Uri}}).

%%====================================================================
%% gen_server callbacks
%%====================================================================

-spec init([]) -> {ok, #state{}}.
init([]) ->
    {ok, #state{}}.

-spec handle_call(term(), {pid(), term()}, #state{}) ->
    {reply, term(), #state{}}.
handle_call({subscribe, Id, Owner, Filters}, _From, State) ->
    %% Replace an id defensively; normal clients create unique ids.
    State1 = remove_id(Id, State),
    Monitor = erlang:monitor(process, Owner),
    Sub = #subscription{id = Id, owner = Owner, filters = Filters,
                        monitor = Monitor},
    State2 = State1#state{
        subscriptions = (State1#state.subscriptions)#{Id => Sub}
    },
    {reply, ok, State2};
handle_call({unsubscribe, Id}, _From, State) ->
    {reply, ok, remove_id(Id, State)};
handle_call(count, _From, State) ->
    {reply, subscription_count(State), State};
handle_call({notify, Method, Params}, _From, State) ->
    {reply, deliver(Method, Params, State), State};
handle_call(close_all, _From, State) ->
    Closed = close_owners(State),
    {reply, Closed, State#state{subscriptions = #{}}};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

-spec handle_cast(term(), #state{}) -> {noreply, #state{}}.
handle_cast({publish, Method, Params}, State) ->
    _ = deliver(Method, Params, State),
    {noreply, State};
handle_cast(_Request, State) ->
    {noreply, State}.

-spec handle_info(term(), #state{}) -> {noreply, #state{}}.
handle_info({'DOWN', Monitor, process, _Owner, _Reason}, State) ->
    {noreply, remove_monitor(Monitor, State)};
handle_info(_Info, State) ->
    {noreply, State}.

%% registry 退出（停机 / 崩溃）时让开着的流优雅收尾，而不是挂到对端超时。
-spec terminate(term(), #state{}) -> ok.
terminate(_Reason, State) ->
    _ = close_owners(State),
    ok.

-spec code_change(term(), #state{}, term()) -> {ok, #state{}}.
code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%====================================================================
%% Internal functions
%%====================================================================

subscriptions(#state{subscriptions = Subs}) -> Subs.

%% @private 投递给匹配的监听者，返回投递个数。
deliver(Method, Params, State) ->
    Notification = beamai_mcp_jsonrpc:encode_notification(Method, Params),
    lists:foldl(fun(#subscription{owner = Owner} = Sub, N) ->
        case matches(Method, Params, Sub) of
            true ->
                Event = beamai_mcp_handler:format_sse_response(
                    event_type(Sub), Notification),
                Owner ! {subscription_event, Event},
                N + 1;
            false ->
                N
        end
    end, 0, maps:values(subscriptions(State))).

event_type(#subscription{filters = legacy}) -> <<"message">>;
event_type(#subscription{}) -> <<"notification">>.

%% @private 通知全部 owner 收尾（owner 自己写 fin 并退出）。
close_owners(#state{subscriptions = Subs}) ->
    maps:fold(fun(_Id, #subscription{owner = Owner, monitor = M}, N) ->
        erlang:demonitor(M, [flush]),
        Owner ! subscription_closed,
        N + 1
    end, 0, Subs).

subscription_count(#state{subscriptions = Subs}) -> map_size(Subs).

remove_id(Id, #state{subscriptions = Subs} = State) ->
    case maps:take(Id, Subs) of
        {Sub, Remaining} ->
            erlang:demonitor(Sub#subscription.monitor, [flush]),
            State#state{subscriptions = Remaining};
        error ->
            State
    end.

remove_monitor(Monitor, #state{subscriptions = Subs} = State) ->
    Removed = [Id || #subscription{id = Id, monitor = M}
                       <- maps:values(Subs), M =:= Monitor],
    State#state{subscriptions = maps:without(Removed, Subs)}.

matches(Method, _Params, #subscription{filters = legacy}) ->
    lists:member(Method, [<<"notifications/tools/list_changed">>,
                          <<"notifications/prompts/list_changed">>,
                          <<"notifications/resources/list_changed">>,
                          <<"notifications/resources/updated">>]);
matches(<<"notifications/tools/list_changed">>, _Params,
        #subscription{filters = Filters}) ->
    enabled(Filters, <<"toolsListChanged">>);
matches(<<"notifications/prompts/list_changed">>, _Params,
        #subscription{filters = Filters}) ->
    enabled(Filters, <<"promptsListChanged">>);
matches(<<"notifications/resources/list_changed">>, _Params,
        #subscription{filters = Filters}) ->
    enabled(Filters, <<"resourcesListChanged">>);
matches(<<"notifications/resources/updated">>, #{<<"uri">> := Uri},
        #subscription{filters = Filters}) ->
    enabled(Filters, <<"resourceSubscriptions">>) andalso uri_matches(Uri,
        Filters);
matches(_, _, _) ->
    false.

enabled(Filters, Key) ->
    maps:get(Key, Filters, false) =:= true.

uri_matches(Uri, Filters) ->
    case maps:get(<<"resourceUris">>, Filters, undefined) of
        undefined -> true;
        Uris when is_list(Uris) -> lists:member(Uri, Uris);
        _ -> false
    end.
