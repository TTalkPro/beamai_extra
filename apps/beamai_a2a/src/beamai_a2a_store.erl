%%%-------------------------------------------------------------------
%%% @doc A2A 任务存储接口
%%%
%%% 任务与推送配置的持久层抽象。server 启动时按配置初始化一个存储，
%%% 得到句柄 `{Module, State}'；之后所有读写都经本模块分派到实现模块。
%%%
%%% ```erlang
%%% beamai_a2a_server:start_link(#{..., store => {my_pg_store, #{pool => db}}})
%%% %% 缺省：{beamai_a2a_store_memory, #{}}
%%% '''
%%%
%%% == 写入模型 ==
%%%
%%% - 每个任务只有一个写者：它自己的任务进程。任务的每次变化（状态、历史、
%%%   产物）都整条写一次 `put_task/2'（写穿），所以存储里的记录始终是最新的；
%%% - 推送配置由操作层写入；
%%% - 实现必须允许多个进程并发调用（句柄会被任务进程、请求进程共享）。
%%%
%%% == 任务记录 ==
%%%
%%% ```
%%% #{id, context_id, owner, tenant, state, status_message, status_timestamp,
%%%   history => [Message], artifacts => [Artifact], metadata,
%%%   created_at, updated_at}
%%% '''
%%% `state' 是 atom，时间戳是毫秒整数，Message / Artifact 是线上 JSON map。
%%% 需要序列化的实现可用 {@link record_to_json/1} / {@link record_from_json/1}
%%% 转成纯 JSON 再存。
%%%
%%% == 查询 ==
%%%
%%% `list_tasks/2' 的 Query：
%%% ```
%%% #{owner := binary(), tenant := binary() | undefined,
%%%   context_id := binary() | any, state := atom() | any,
%%%   since := integer() | undefined,          %% status_timestamp >= since
%%%   offset := non_neg_integer(), limit := pos_integer()}
%%% '''
%%% 结果按 `status_timestamp' 倒序、同时间按 `id' 倒序，返回当前页与总数。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_store).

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
    delete_push_config/3,

    %% 序列化辅助
    record_to_json/1,
    record_from_json/1
]).

-type handle() :: {module(), term()}.
-type record() :: map().
-type query() :: #{owner := binary(), tenant := binary() | undefined,
                   context_id := binary() | any, state := atom() | any,
                   since := integer() | undefined,
                   offset := non_neg_integer(), limit := pos_integer()}.

-export_type([handle/0, record/0, query/0]).

-callback init(Opts :: map()) -> {ok, State :: term()} | {error, term()}.
-callback put_task(State :: term(), record()) -> ok | {error, term()}.
-callback get_task(State :: term(), TaskId :: binary()) -> {ok, record()} | {error, not_found}.
-callback list_tasks(State :: term(), query()) -> {ok, [record()], Total :: non_neg_integer()}.
-callback delete_task(State :: term(), TaskId :: binary()) -> ok.
-callback put_push_config(State :: term(), TaskId :: binary(), Config :: map()) -> ok | {error, term()}.
-callback get_push_config(State :: term(), TaskId :: binary(), Id :: binary()) ->
    {ok, map()} | {error, not_found}.
-callback list_push_configs(State :: term(), TaskId :: binary()) -> {ok, [map()]}.
-callback delete_push_config(State :: term(), TaskId :: binary(), Id :: binary()) -> ok.
-callback terminate(State :: term()) -> ok.
-optional_callbacks([terminate/1]).

%%====================================================================
%% 分派
%%====================================================================

%% @doc 初始化存储：`{Module, Opts}' 或 `Module'
-spec init({module(), map()} | module()) -> {ok, handle()} | {error, term()}.
init({Module, Opts}) when is_atom(Module), is_map(Opts) ->
    case Module:init(Opts) of
        {ok, State} -> {ok, {Module, State}};
        {error, _} = Error -> Error
    end;
init(Module) when is_atom(Module) ->
    init({Module, #{}}).

%% @doc 释放存储（实现可选）
-spec terminate(handle()) -> ok.
terminate({Module, State}) ->
    case erlang:function_exported(Module, terminate, 1) of
        true -> Module:terminate(State);
        false -> ok
    end.

-spec put_task(handle(), record()) -> ok | {error, term()}.
put_task({M, S}, Record) -> M:put_task(S, Record).

-spec get_task(handle(), binary()) -> {ok, record()} | {error, not_found}.
get_task({M, S}, TaskId) -> M:get_task(S, TaskId).

-spec list_tasks(handle(), query()) -> {ok, [record()], non_neg_integer()}.
list_tasks({M, S}, Query) -> M:list_tasks(S, Query).

-spec delete_task(handle(), binary()) -> ok.
delete_task({M, S}, TaskId) -> M:delete_task(S, TaskId).

-spec put_push_config(handle(), binary(), map()) -> ok | {error, term()}.
put_push_config({M, S}, TaskId, Cfg) -> M:put_push_config(S, TaskId, Cfg).

-spec get_push_config(handle(), binary(), binary()) -> {ok, map()} | {error, not_found}.
get_push_config({M, S}, TaskId, Id) -> M:get_push_config(S, TaskId, Id).

-spec list_push_configs(handle(), binary()) -> {ok, [map()]}.
list_push_configs({M, S}, TaskId) -> M:list_push_configs(S, TaskId).

-spec delete_push_config(handle(), binary(), binary()) -> ok.
delete_push_config({M, S}, TaskId, Id) -> M:delete_push_config(S, TaskId, Id).

%%====================================================================
%% 序列化辅助
%%====================================================================

%% @doc 任务记录 → 纯 JSON map（binary key，状态写 proto 枚举名）
-spec record_to_json(record()) -> map().
record_to_json(R) ->
    #{
        <<"id">> => maps:get(id, R),
        <<"contextId">> => maps:get(context_id, R),
        <<"owner">> => maps:get(owner, R),
        <<"tenant">> => null_if_undefined(maps:get(tenant, R, undefined)),
        <<"state">> => beamai_a2a_types:task_state_to_binary(maps:get(state, R)),
        <<"statusMessage">> => null_if_undefined(maps:get(status_message, R, undefined)),
        <<"statusTimestamp">> => maps:get(status_timestamp, R),
        <<"history">> => maps:get(history, R, []),
        <<"artifacts">> => maps:get(artifacts, R, []),
        <<"metadata">> => maps:get(metadata, R, #{}),
        <<"createdAt">> => maps:get(created_at, R),
        <<"updatedAt">> => maps:get(updated_at, R, maps:get(status_timestamp, R))
    }.

%% @doc 纯 JSON map → 任务记录
-spec record_from_json(map()) -> record().
record_from_json(J) ->
    #{
        id => maps:get(<<"id">>, J),
        context_id => maps:get(<<"contextId">>, J),
        owner => maps:get(<<"owner">>, J),
        tenant => undefined_if_null(maps:get(<<"tenant">>, J, null)),
        state => beamai_a2a_types:binary_to_task_state(maps:get(<<"state">>, J)),
        status_message => undefined_if_null(maps:get(<<"statusMessage">>, J, null)),
        status_timestamp => maps:get(<<"statusTimestamp">>, J),
        history => maps:get(<<"history">>, J, []),
        artifacts => maps:get(<<"artifacts">>, J, []),
        metadata => maps:get(<<"metadata">>, J, #{}),
        created_at => maps:get(<<"createdAt">>, J),
        updated_at => maps:get(<<"updatedAt">>, J, maps:get(<<"statusTimestamp">>, J))
    }.

null_if_undefined(undefined) -> null;
null_if_undefined(V) -> V.

undefined_if_null(null) -> undefined;
undefined_if_null(V) -> V.
