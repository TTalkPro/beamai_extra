%%%-------------------------------------------------------------------
%%% @doc 沙盒的进程级登记处：
%%%
%%% - **合成挂载点**：不存在的受保护名（如可写根下还没有 `.git'）会被挂成只读空
%%%   目录，bwrap 在宿主上建出挂载点；按路径计数，最后一个用它的沙盒进程退出后删掉
%%%   空目录。计数与「生成参数时判断哪些是合成的」要在同一把锁里（`locked/1'）。
%%% - **遮罩文件**：遮 deny 文件用的空文件，权限 000，放在本节点私有的临时目录里，
%%%   节点停时删掉。
%%% - **探测缓存**：bwrap 探测要起两次进程，按选项缓存结果。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_sandbox_registry).

-behaviour(gen_server).

-include_lib("kernel/include/file.hrl").

-export([start_link/0, locked/1, release_synthetic/1, is_synthetic/1, mask_file/0,
         cached_probe/2, forget_probes/0]).
-export([init/1, handle_call/3, handle_cast/2, terminate/2]).

-define(TAB, beamai_sandbox_registry).

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() -> gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

%% @doc 在锁里跑 Fun；Fun 回 `{Result, SyntheticTargets}'，这些挂载点在同一把锁里计数
-spec locked(fun(() -> {term(), [binary()]})) -> term().
locked(Fun) ->
    case gen_server:call(?MODULE, {locked, Fun}, infinity) of
        {ok, R} -> R;
        {raise, C, R, St} -> erlang:raise(C, R, St)
    end.

%% @doc 沙盒进程退出后注销它的合成挂载点（计数归零且是空目录 ⇒ 删掉）
-spec release_synthetic([binary()]) -> ok.
release_synthetic([]) -> ok;
release_synthetic(Paths) -> gen_server:call(?MODULE, {release, Paths}, infinity).

%% @doc 这个路径是本节点的合成挂载点（还有沙盒在用）
-spec is_synthetic(binary()) -> boolean().
is_synthetic(Path) ->
    case ets:lookup(?TAB, {synthetic, Path}) of
        [_] -> true;
        [] -> false
    end.

%% @doc 遮罩文件的路径（第一次用时建）
-spec mask_file() -> binary().
mask_file() -> gen_server:call(?MODULE, mask_file, infinity).

%% @doc 按 Key 缓存的探测结果（没有就在调用进程里算一次）
-spec cached_probe(term(), fun(() -> map())) -> map().
cached_probe(Key, Fun) ->
    case ets:lookup(?TAB, {probe, Key}) of
        [{_, Caps}] -> Caps;
        [] ->
            Caps = Fun(),
            ets:insert(?TAB, {{probe, Key}, Caps}),
            Caps
    end.

%% @doc 清掉探测缓存（测试用；装了 / 卸了 bwrap 之后）
-spec forget_probes() -> ok.
forget_probes() ->
    ets:match_delete(?TAB, {{probe, '_'}, '_'}),
    ok.

%%====================================================================
%% gen_server
%%====================================================================

init([]) ->
    process_flag(trap_exit, true),
    ?TAB = ets:new(?TAB, [named_table, public, set, {read_concurrency, true}]),
    {ok, #{mask_dir => undefined}}.

handle_call({locked, Fun}, _From, St) ->
    Reply = try Fun() of
                {Result, Targets} ->
                    [ets:update_counter(?TAB, {synthetic, T}, 1, {{synthetic, T}, 0}) || T <- Targets],
                    {ok, Result}
            catch C:R:Stack ->
                {raise, C, R, Stack}
            end,
    {reply, Reply, St};
handle_call({release, Paths}, _From, St) ->
    [release_one(P) || P <- Paths],
    {reply, ok, St};
handle_call(mask_file, _From, #{mask_dir := undefined} = St) ->
    Dir = filename:join(tmp_dir(), "beamai-bwrap-" ++ os:getpid() ++ "-"
                        ++ integer_to_list(erlang:unique_integer([positive]))),
    ok = file:make_dir(Dir),
    ok = file:change_mode(Dir, 8#700),
    File = filename:join(Dir, "masked"),
    ok = file:write_file(File, <<>>),
    ok = file:change_mode(File, 8#000),
    {reply, unicode:characters_to_binary(File), St#{mask_dir => Dir}};
handle_call(mask_file, _From, #{mask_dir := Dir} = St) ->
    {reply, unicode:characters_to_binary(filename:join(Dir, "masked")), St}.

handle_cast(_Msg, St) -> {noreply, St}.

terminate(_Reason, #{mask_dir := undefined}) -> ok;
terminate(_Reason, #{mask_dir := Dir}) ->
    _ = file:change_mode(filename:join(Dir, "masked"), 8#600),
    _ = file:del_dir_r(Dir),
    ok.

release_one(Path) ->
    Key = {synthetic, Path},
    case ets:lookup(?TAB, Key) of
        [{_, N}] when N > 1 -> ets:insert(?TAB, {Key, N - 1});
        [{_, _}] ->
            ets:delete(?TAB, Key),
            case file:read_link_info(Path) of
                {ok, #file_info{type = directory}} ->
                    case file:list_dir(Path) of
                        {ok, []} -> _ = file:del_dir(Path);
                        _ -> ok
                    end;
                _ -> ok
            end;
        [] -> ok
    end.

tmp_dir() ->
    case os:getenv("TMPDIR") of
        false -> "/tmp";
        "" -> "/tmp";
        D -> D
    end.
