%%%-------------------------------------------------------------------
%%% @doc 占位符映射表。
%%%
%%% 只在内存里（⛔ 落盘）：占位符 ⇒ {类型, 原值}，按访问次序 LRU，缺省上限
%%% 20 万条，超了一次淘汰最旧的一半。
%%%
%%% ═══ 已知值 ═══ 不短于 8 字节的原值记进「已知值」：之后在任何正文里出现都照遮
%%% （模型识别器这一轮没认出来、或者被切在两块之间的，靠它补上）。查找用
%%% `binary:matches/2' 的多模式匹配（内部即 Aho–Corasick），编好的模式按版本号
%%% 缓存，已知值变了才重编。
%%%
%%% ═══ 并发 ═══ 三张 public ETS 表，由一个只负责持有它们的进程拥有（`new/1' 起，
%%% `close/1' 停）；读写在调用进程里直接做。淘汰可能被两个写者同时触发，多淘汰
%%% 一些无害（被淘汰的占位符再出现时会被重新遮成同一个，HMAC 确定性）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_privacy_store).

-export([new/0, new/1, close/1, remember/4, lookup/2, size/1, known_hits/2]).

-export_type([store/0]).

-define(DEFAULT_MAX, 200000).
-define(KNOWN_MIN_BYTES, 8).

-opaque store() :: #{map := ets:tid(), order := ets:tid(), meta := ets:tid(),
                     owner := pid(), max := pos_integer()}.

%% @doc 新映射表（缺省上限）
-spec new() -> store().
new() -> new(#{}).

%% @doc 新映射表；Opts `#{max => N}'
-spec new(map()) -> store().
new(Opts) ->
    Max = maps:get(max, Opts, ?DEFAULT_MAX),
    Parent = self(),
    Ref = make_ref(),
    Owner = spawn(fun() ->
        Map = ets:new(beamai_privacy_map, [set, public, {read_concurrency, true}]),
        Order = ets:new(beamai_privacy_order, [ordered_set, public]),
        Meta = ets:new(beamai_privacy_meta, [set, public, {read_concurrency, true}]),
        ets:insert(Meta, [{seq, 0}, {known_version, 0}]),
        Parent ! {Ref, Map, Order, Meta},
        receive {stop, From, StopRef} -> From ! {StopRef, ok} end
    end),
    receive
        {Ref, Map, Order, Meta} ->
            #{map => Map, order => Order, meta => Meta, owner => Owner, max => Max}
    after 5000 ->
        exit(Owner, kill),
        error(store_start_timeout)
    end.

%% @doc 关掉映射表（表随持有进程一起消失）
-spec close(store()) -> ok.
close(#{owner := Owner}) ->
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

%% @doc 记一条（已有就只刷新访问次序）
-spec remember(store(), binary(), binary(), binary()) -> ok.
remember(#{map := Map, order := Order, max := Max} = S, Placeholder, Kind, Value) ->
    case ets:lookup(Map, Placeholder) of
        [{_, _, _, OldSeq}] ->
            touch(S, Placeholder, OldSeq);
        [] ->
            Seq = next_seq(S),
            ets:insert(Map, {Placeholder, Kind, Value, Seq}),
            ets:insert(Order, {Seq, Placeholder}),
            byte_size(Value) >= ?KNOWN_MIN_BYTES andalso known_changed(S),
            case ets:info(Map, size) > Max of
                true -> evict_half(S);
                false -> ok
            end
    end,
    ok.

%% @doc 规范形占位符 ⇒ 原值（顺带刷新访问次序）；不认识 ⇒ undefined
-spec lookup(store(), binary()) -> binary() | undefined.
lookup(#{map := Map} = S, Placeholder) ->
    case ets:lookup(Map, Placeholder) of
        [{_, _, Value, Seq}] -> touch(S, Placeholder, Seq), Value;
        [] -> undefined
    end.

%% @doc 条数
-spec size(store()) -> non_neg_integer().
size(#{map := Map}) -> ets:info(Map, size).

%% @doc 正文里出现的已知值 ⇒ 命中（字节区间；不重叠，同起点取最长）
-spec known_hits(store(), binary()) -> [beamai_privacy_mask:span()].
known_hits(S, Text) ->
    case known_pattern(S) of
        none -> [];
        {CP, Kinds} ->
            [#{start => St, 'end' => St + L, kind => maps:get(binary:part(Text, St, L), Kinds),
               finder => known}
             || {St, L} <- binary:matches(Text, CP)]
    end.

%%====================================================================
%% 内部
%%====================================================================

next_seq(#{meta := Meta}) -> ets:update_counter(Meta, seq, 1).

touch(#{map := Map, order := Order} = S, Placeholder, OldSeq) ->
    Seq = next_seq(S),
    ets:delete(Order, OldSeq),
    ets:insert(Order, {Seq, Placeholder}),
    ets:update_element(Map, Placeholder, {4, Seq}).

known_changed(#{meta := Meta}) -> ets:update_counter(Meta, known_version, 1).

evict_half(#{map := Map, order := Order} = S) ->
    N = ets:info(Map, size) div 2,
    Evicted = evict(Map, Order, ets:first(Order), N, false),
    Evicted andalso known_changed(S),
    ok.

evict(_Map, _Order, '$end_of_table', _N, Acc) -> Acc;
evict(_Map, _Order, _Seq, 0, Acc) -> Acc;
evict(Map, Order, Seq, N, Acc) ->
    Next = ets:next(Order, Seq),
    Known = case ets:lookup(Order, Seq) of
                [{_, Ph}] ->
                    K = case ets:lookup(Map, Ph) of
                            [{_, _, V, _}] -> byte_size(V) >= ?KNOWN_MIN_BYTES;
                            [] -> false
                        end,
                    ets:delete(Map, Ph),
                    K;
                [] -> false
            end,
    ets:delete(Order, Seq),
    evict(Map, Order, Next, N - 1, Acc orelse Known).

%% 已知值的编好的模式（按版本号缓存在 meta 表里）
known_pattern(#{map := Map, meta := Meta}) ->
    [{_, Version}] = ets:lookup(Meta, known_version),
    case ets:lookup(Meta, known_cp) of
        [{_, Version, Cached}] ->
            Cached;
        _ ->
            Kinds = ets:foldl(fun({_, Kind, Value, _}, Acc) when byte_size(Value) >= ?KNOWN_MIN_BYTES ->
                                      Acc#{Value => Kind};
                                 (_, Acc) -> Acc
                              end, #{}, Map),
            Cached = case maps:keys(Kinds) of
                         [] -> none;
                         Values -> {binary:compile_pattern(Values), Kinds}
                     end,
            ets:insert(Meta, {known_cp, Version, Cached}),
            Cached
    end.
