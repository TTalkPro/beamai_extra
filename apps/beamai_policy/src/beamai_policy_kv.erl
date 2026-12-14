%%%-------------------------------------------------------------------
%%% @doc 策略状态 KV 接口（可替换挂点）。
%%%
%%% 本应用的几处「需要跨调用记住点东西」的策略都只要一个最小 KV：
%%%
%%% - 上下文压缩：每会话的摘要缓存 + 摘要器连续失败数
%%%   （beamai_policy_compaction 的 `store' 选项）；
%%% - 工具结果截断：被截掉的全文（beamai_policy_tool_output 的 `store' 选项，
%%%   `read_tool_output' 工具按 id 读回）；
%%% - 审批：「本会话都批准」的键与拒绝熔断计数（beamai_policy_approval 的 `cache'）。
%%%
%%% 句柄约定 `{Module, Ref}`，Module 实现下面三个 callback。缺省实现是进程内的
%%% beamai_policy_kv_ets（LRU，进程停即丢）；要跨重启就由外部库给一个落盘实现
%%% （本库不做持久化，同 clj-agent `CompactionStore` 的取舍）。
%%%
%%% ```
%%% KV = beamai_policy_kv_ets:new(#{max => 1024}),
%%% ok = beamai_policy_kv:put(KV, <<"k">>, #{n => 1}),
%%% {ok, #{n := 1}} = beamai_policy_kv:get(KV, <<"k">>),
%%% ok = beamai_policy_kv:delete(KV, <<"k">>).
%%% '''
%%%
%%% 值是纯数据（map / binary / 数字 / 列表），实现方可以 term_to_binary 落盘。
%%% 调用发生在请求路径上，要快；实现抛异常时调用方一律当作「没有」/「本次不记」。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_policy_kv).

-export([get/2, put/3, delete/2]).

-export_type([kv/0]).

-type kv() :: {module(), term()}.

%% @doc 取值；没有返回 `undefined'。
-callback get(Ref :: term(), Key :: term()) -> {ok, term()} | undefined.

%% @doc 整体替换某键的值。
-callback put(Ref :: term(), Key :: term(), Value :: term()) -> ok.

%% @doc 删除某键（不存在也返回 ok）。
-callback delete(Ref :: term(), Key :: term()) -> ok.

%% @doc 取值（`{Module, Ref}' 句柄转发）。
-spec get(kv(), term()) -> {ok, term()} | undefined.
get({Module, Ref}, Key) -> Module:get(Ref, Key).

%% @doc 写值（`{Module, Ref}' 句柄转发）。
-spec put(kv(), term(), term()) -> ok.
put({Module, Ref}, Key, Value) -> Module:put(Ref, Key, Value).

%% @doc 删键（`{Module, Ref}' 句柄转发）。
-spec delete(kv(), term()) -> ok.
delete({Module, Ref}, Key) -> Module:delete(Ref, Key).
