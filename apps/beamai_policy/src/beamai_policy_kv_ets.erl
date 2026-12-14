%%%-------------------------------------------------------------------
%%% @doc 进程内 KV（beamai_policy_kv 的缺省实现）：ETS + 按最近访问淘汰。
%%%
%%% ```
%%% KV = beamai_policy_kv_ets:new(),                 %% 缺省上限 1024 条
%%% KV2 = beamai_policy_kv_ets:new(#{max => 10000}),
%%% ok = beamai_policy_kv:put(KV, key, value),
%%% 1 = beamai_policy_kv_ets:size(KV),
%%% ok = beamai_policy_kv_ets:close(KV).
%%% '''
%%%
%%% 两张 public ETS 表由一个只负责持有它们的进程拥有（`new/0,1' 起、`close/1' 停，
%%% 同 beamai_privacy_store）；读写在调用进程里直接做，并行的工具进程也能用。
%%% 超过上限时淘汰最久没访问的那条。两个写者同时触发淘汰可能多淘汰一条，无害。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_policy_kv_ets).

-behaviour(beamai_policy_kv).

-export([new/0, new/1, close/1, size/1]).
-export([get/2, put/3, delete/2]).

-export_type([ref/0]).

-define(DEFAULT_MAX, 1024).

-opaque ref() :: #{data := ets:tid(), order := ets:tid(), seq := atomics:atomics_ref(),
                   owner := pid(), max := pos_integer()}.

%% @doc 新 KV（缺省上限 1024 条），返回 `{beamai_policy_kv_ets, Ref}' 句柄。
-spec new() -> beamai_policy_kv:kv().
new() -> new(#{}).

%% @doc 新 KV；Opts `#{max => N}'（条数上限）。
-spec new(map()) -> beamai_policy_kv:kv().
new(Opts) when is_map(Opts) ->
    Max = case maps:get(max, Opts, ?DEFAULT_MAX) of
              N when is_integer(N), N > 0 -> N;
              _ -> ?DEFAULT_MAX
          end,
    Parent = self(),
    Tag = make_ref(),
    Owner = spawn(fun() ->
        Data = ets:new(beamai_policy_kv_data, [set, public, {read_concurrency, true},
                                               {write_concurrency, true}]),
        Order = ets:new(beamai_policy_kv_order, [ordered_set, public]),
        Parent ! {Tag, Data, Order},
        receive {stop, From, StopRef} -> From ! {StopRef, ok} end
    end),
    receive
        {Tag, Data, Order} ->
            {?MODULE, #{data => Data, order => Order, seq => atomics:new(1, []),
                        owner => Owner, max => Max}}
    after 5000 ->
        exit(Owner, kill),
        error(kv_start_timeout)
    end.

%% @doc 关掉 KV（表随持有进程一起消失）。
-spec close(beamai_policy_kv:kv()) -> ok.
close({?MODULE, #{owner := Owner}}) ->
    MRef = monitor(process, Owner),
    Owner ! {stop, self(), MRef},
    receive
        {MRef, ok} -> demonitor(MRef, [flush]), ok;
        {'DOWN', MRef, process, Owner, _} -> ok
    after 5000 ->
        demonitor(MRef, [flush]),
        exit(Owner, kill),
        ok
    end.

%% @doc 当前条数（观测用）。
-spec size(beamai_policy_kv:kv()) -> non_neg_integer().
size({?MODULE, #{data := Data}}) -> ets:info(Data, size).

%%====================================================================
%% beamai_policy_kv 回调
%%====================================================================

%% @doc 取值并刷新访问次序。
-spec get(ref(), term()) -> {ok, term()} | undefined.
get(#{data := Data} = R, Key) ->
    case ets:lookup(Data, Key) of
        [{_, Value, Seq}] -> touch(R, Key, Seq), {ok, Value};
        [] -> undefined
    end.

%% @doc 写值；超上限淘汰最久没访问的。
-spec put(ref(), term(), term()) -> ok.
put(#{data := Data, order := Order, max := Max} = R, Key, Value) ->
    Seq = next_seq(R),
    case ets:lookup(Data, Key) of
        [{_, _, Old}] -> ets:delete(Order, Old);
        [] -> ok
    end,
    ets:insert(Data, {Key, Value, Seq}),
    ets:insert(Order, {Seq, Key}),
    evict(R, Max),
    ok.

%% @doc 删键。
-spec delete(ref(), term()) -> ok.
delete(#{data := Data, order := Order}, Key) ->
    case ets:lookup(Data, Key) of
        [{_, _, Seq}] -> ets:delete(Order, Seq), ets:delete(Data, Key);
        [] -> ok
    end,
    ok.

%%====================================================================
%% 内部
%%====================================================================

next_seq(#{seq := Seq}) -> atomics:add_get(Seq, 1, 1).

%% 只改次序列（⛔ 整条重插：会盖掉并发 put 刚写的新值）
touch(#{data := Data, order := Order} = R, Key, OldSeq) ->
    Seq = next_seq(R),
    case ets:update_element(Data, Key, {3, Seq}) of
        true ->
            ets:delete(Order, OldSeq),
            ets:insert(Order, {Seq, Key});
        false ->
            ok
    end.

evict(#{data := Data, order := Order} = R, Max) ->
    case ets:info(Data, size) > Max of
        false -> ok;
        true ->
            case ets:first(Order) of
                '$end_of_table' -> ok;
                Seq ->
                    case ets:lookup(Order, Seq) of
                        [{_, Key}] ->
                            ets:delete(Order, Seq),
                            %% 次序项可能已过时（并发 touch）：只删序号对得上的那条
                            case ets:lookup(Data, Key) of
                                [{_, _, Seq}] -> ets:delete(Data, Key);
                                _ -> ok
                            end;
                        [] ->
                            ok
                    end,
                    evict(R, Max)
            end
    end.
