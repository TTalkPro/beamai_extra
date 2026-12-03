%%%-------------------------------------------------------------------
%%% @doc A2A 内存存储（缺省实现）
%%%
%%% 两张 public ETS 表：任务（按 id）与推送配置（按 `{TaskId, Id}'）。
%%% 表归调用 `init/1' 的进程所有——即 server 进程，server 退出时数据随之消失。
%%%
%%% 选项：
%%% - `ttl'：终态任务保留多久（毫秒，缺省 infinity）。过期记录在读与列时剔除，
%%%   不另起清理进程；
%%% - `max_tasks'：最多保留多少任务（缺省 infinity）。写入新任务超限时，
%%%   淘汰最早到终态的任务。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_store_memory).

-behaviour(beamai_a2a_store).

-export([
    init/1,
    terminate/1,
    put_task/2,
    get_task/2,
    list_tasks/2,
    delete_task/2,
    put_push_config/3,
    get_push_config/3,
    list_push_configs/2,
    delete_push_config/3
]).

-record(mem, {
    tasks :: ets:tid(),
    push :: ets:tid(),
    ttl :: non_neg_integer() | infinity,
    max_tasks :: pos_integer() | infinity
}).

init(Opts) ->
    {ok, #mem{
        tasks = ets:new(beamai_a2a_tasks, [set, public, {read_concurrency, true},
                                            {write_concurrency, true}]),
        push = ets:new(beamai_a2a_push_configs, [set, public, {read_concurrency, true}]),
        ttl = maps:get(ttl, Opts, infinity),
        max_tasks = maps:get(max_tasks, Opts, infinity)
    }}.

terminate(#mem{tasks = T, push = P}) ->
    catch ets:delete(T),
    catch ets:delete(P),
    ok.

put_task(#mem{tasks = T} = M, #{id := Id} = Rec) ->
    New = not ets:member(T, Id),
    ets:insert(T, {Id, Rec}),
    New andalso enforce_max(M),
    ok.

get_task(#mem{tasks = T} = M, Id) ->
    case ets:lookup(T, Id) of
        [{_, Rec}] ->
            case expired(Rec, M) of
                true -> delete_task(M, Id), {error, not_found};
                false -> {ok, Rec}
            end;
        [] ->
            {error, not_found}
    end.

list_tasks(#mem{tasks = T} = M, Q) ->
    #{owner := Owner, tenant := Tenant, context_id := Ctx, state := State,
      since := After, offset := Offset, limit := Limit} = Q,
    Match = [Rec || {_, #{owner := O, tenant := Tn} = Rec} <- ets:tab2list(T),
                    O =:= Owner, Tn =:= Tenant,
                    Ctx =:= any orelse maps:get(context_id, Rec) =:= Ctx,
                    State =:= any orelse maps:get(state, Rec) =:= State,
                    After =:= undefined orelse maps:get(status_timestamp, Rec) >= After,
                    not expired(Rec, M)],
    Sorted = lists:sort(fun(A, B) ->
        {maps:get(status_timestamp, A), maps:get(id, A)} >=
            {maps:get(status_timestamp, B), maps:get(id, B)}
    end, Match),
    {ok, lists:sublist(Sorted, Offset + 1, Limit), length(Sorted)}.

delete_task(#mem{tasks = T, push = P}, Id) ->
    ets:delete(T, Id),
    ets:match_delete(P, {{Id, '_'}, '_', '_'}),
    ok.

put_push_config(#mem{push = P}, TaskId, #{<<"id">> := Id} = Cfg) ->
    Seq = case ets:lookup(P, {TaskId, Id}) of
        [{_, _, S}] -> S;
        [] -> erlang:unique_integer([monotonic])
    end,
    ets:insert(P, {{TaskId, Id}, Cfg, Seq}),
    ok.

get_push_config(#mem{push = P}, TaskId, Id) ->
    case ets:lookup(P, {TaskId, Id}) of
        [{_, Cfg, _}] -> {ok, Cfg};
        [] -> {error, not_found}
    end.

list_push_configs(#mem{push = P}, TaskId) ->
    Rows = ets:match(P, {{TaskId, '_'}, '$1', '$2'}),
    {ok, [Cfg || {_, Cfg} <- lists:keysort(1, [{S, C} || [C, S] <- Rows])]}.

delete_push_config(#mem{push = P}, TaskId, Id) ->
    ets:delete(P, {TaskId, Id}),
    ok.

%%====================================================================
%% 内部
%%====================================================================

expired(_Rec, #mem{ttl = infinity}) ->
    false;
expired(#{state := S, status_timestamp := Ts}, #mem{ttl = Ttl}) ->
    beamai_a2a_types:is_terminal_state(S) andalso
        beamai_a2a_types:now_ms() - Ts > Ttl.

enforce_max(#mem{max_tasks = infinity}) ->
    ok;
enforce_max(#mem{tasks = T, max_tasks = Max} = M) ->
    case ets:info(T, size) > Max of
        false -> ok;
        true ->
            Terminal = [{Ts, Id} || {Id, #{state := S, status_timestamp := Ts}} <- ets:tab2list(T),
                                    beamai_a2a_types:is_terminal_state(S)],
            case lists:sort(Terminal) of
                [{_, Oldest} | _] -> delete_task(M, Oldest);
                [] -> ok
            end
    end.
