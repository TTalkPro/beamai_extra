%%%-------------------------------------------------------------------
%%% @doc 起一个外部进程并收完输出。
%%%
%%% 请求 `#{argv := [binary()], cwd => binary(), env => #{Name => Value | false},
%%% timeout_ms => pos_integer() | infinity, max_output => pos_integer()}'
%%% （env 里 false = 删掉这个继承来的变量）。
%%% 结果 `#{exit_code, output, timed_out, truncated}'：output 是 stdout 与 stderr
%%% 按到达次序交错的全文（端口只能合流；拒判看的就是它）。超过 max_output（缺省
%%% 1 MiB）时头尾各留一半、中间换成标记。
%%%
%%% ═══ stdin ═══ 端口以 `in' 模式打开：子进程的 stdin 是写端已关的管道，读它立刻
%%% EOF（不会像交互命令那样挂住）。
%%% ═══ 时限 ═══ 到点杀**整棵进程树**（按 /proc 的父子关系找后代），保留已收到的
%%% 输出，`timed_out => true'，退出码回 124。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_sandbox_exec).

-export([run/1, find_executable/1, kill_tree/1]).

-define(TIMEOUT_EXIT, 124).
-define(DEFAULT_MAX_OUTPUT, 1048576).
-define(MARKER, <<"\n...[output truncated]...\n">>).

%% @doc 跑一个进程（阻塞）
-spec run(map()) -> map().
run(#{argv := [Prog | Args]} = Req) ->
    case find_executable(Prog) of
        undefined ->
            #{exit_code => 127, output => <<"command not found: ", Prog/binary>>,
              timed_out => false, truncated => false};
        Exe ->
            PortOpts = [{args, [binary_to_list(A) || A <- Args]}, exit_status, binary, stderr_to_stdout,
                        in, hide]
                ++ [{cd, binary_to_list(D)} || D <- [maps:get(cwd, Req, undefined)], D =/= undefined]
                ++ [{env, env_list(maps:get(env, Req, #{}))}],
            Port = open_port({spawn_executable, Exe}, PortOpts),
            Timeout = maps:get(timeout_ms, Req, infinity),
            Max = maps:get(max_output, Req, ?DEFAULT_MAX_OUTPUT),
            Deadline = case Timeout of
                           infinity -> infinity;
                           T when is_integer(T), T > 0 -> erlang:monotonic_time(millisecond) + T;
                           _ -> error({bad_timeout, Timeout})
                       end,
            collect(Port, Deadline, new_buf(Max))
    end;
run(_) ->
    error(empty_argv).

%% @doc 程序名 ⇒ 可执行文件路径（含 `/' 的原样用）
-spec find_executable(binary()) -> string() | undefined.
find_executable(Prog) ->
    case binary:match(Prog, <<"/">>) of
        nomatch ->
            case os:find_executable(binary_to_list(Prog)) of
                false -> undefined;
                Path -> Path
            end;
        _ ->
            binary_to_list(Prog)
    end.

%% @doc 杀掉 OsPid 和它的全部后代（SIGKILL）
-spec kill_tree(non_neg_integer()) -> ok.
kill_tree(OsPid) ->
    Pids = descendants(OsPid) ++ [OsPid],
    _ = os:cmd("kill -KILL " ++ lists:join(" ", [integer_to_list(P) || P <- Pids]) ++ " 2>/dev/null"),
    ok.

%%====================================================================
%% 内部
%%====================================================================

env_list(Env) ->
    [{unicode:characters_to_list(K), case V of false -> false; _ -> unicode:characters_to_list(V) end}
     || {K, V} <- maps:to_list(Env)].

collect(Port, Deadline, Buf) ->
    Wait = case Deadline of
               infinity -> infinity;
               _ -> max(0, Deadline - erlang:monotonic_time(millisecond))
           end,
    receive
        {Port, {data, D}} ->
            collect(Port, Deadline, add(Buf, D));
        {Port, {exit_status, Status}} ->
            result(Status, false, Buf)
    after Wait ->
        case erlang:port_info(Port, os_pid) of
            {os_pid, OsPid} -> kill_tree(OsPid);
            undefined -> ok
        end,
        Buf1 = drain(Port, Buf),
        catch port_close(Port),
        result(?TIMEOUT_EXIT, true, Buf1)
    end.

%% 杀掉之后再收一小会儿已经在路上的输出
drain(Port, Buf) ->
    receive
        {Port, {data, D}} -> drain(Port, add(Buf, D));
        {Port, {exit_status, _}} -> Buf
    after 500 ->
        Buf
    end.

result(Code, TimedOut, Buf) ->
    {Out, Truncated} = finish_buf(Buf),
    #{exit_code => Code, output => Out, timed_out => TimedOut, truncated => Truncated}.

%% 输出缓冲：头留 Half 字节，尾只留最近的 Half 字节（超过 2×Half 时修剪）
new_buf(Max) -> #{half => max(1, (Max - byte_size(?MARKER)) div 2), max => Max,
                  head => <<>>, tail => <<>>, total => 0}.

add(#{half := Half, head := Head, tail := Tail, total := Total} = B, D) ->
    {Head1, Rest} = case byte_size(Head) < Half of
                        true ->
                            Need = Half - byte_size(Head),
                            case byte_size(D) =< Need of
                                true -> {<<Head/binary, D/binary>>, <<>>};
                                false -> {<<Head/binary, (binary:part(D, 0, Need))/binary>>,
                                          binary:part(D, Need, byte_size(D) - Need)}
                            end;
                        false -> {Head, D}
                    end,
    Tail1 = <<Tail/binary, Rest/binary>>,
    Tail2 = case byte_size(Tail1) > 2 * Half of
                true -> binary:part(Tail1, byte_size(Tail1) - Half, Half);
                false -> Tail1
            end,
    B#{head => Head1, tail => Tail2, total => Total + byte_size(D)}.

finish_buf(#{half := Half, max := Max, head := Head, tail := Tail, total := Total}) ->
    case Total =< Max of
        true -> {<<Head/binary, Tail/binary>>, false};
        false ->
            T = case byte_size(Tail) > Half of
                    true -> binary:part(Tail, byte_size(Tail) - Half, Half);
                    false -> Tail
                end,
            {<<Head/binary, ?MARKER/binary, T/binary>>, true}
    end.

%% /proc 里 OsPid 的全部后代（广度优先）
descendants(OsPid) ->
    Children = children_map(),
    bfs([OsPid], Children, []).

bfs([], _Children, Acc) -> lists:reverse(Acc);
bfs([P | Rest], Children, Acc) ->
    Kids = maps:get(P, Children, []),
    bfs(Rest ++ Kids, Children, lists:reverse(Kids) ++ Acc).

children_map() ->
    case file:list_dir("/proc") of
        {ok, Names} ->
            lists:foldl(fun(N, Acc) ->
                            case string:to_integer(N) of
                                {Pid, []} ->
                                    case ppid(Pid) of
                                        undefined -> Acc;
                                        PP -> maps:update_with(PP, fun(L) -> [Pid | L] end, [Pid], Acc)
                                    end;
                                _ -> Acc
                            end
                        end, #{}, Names);
        {error, _} -> #{}
    end.

%% /proc/<pid>/stat 的第 4 列（comm 可能带空格和括号，从最后一个 `)' 之后数）
ppid(Pid) ->
    case file:read_file("/proc/" ++ integer_to_list(Pid) ++ "/stat") of
        {ok, Bin} ->
            case binary:matches(Bin, <<")">>) of
                [] -> undefined;
                Ms ->
                    {Pos, _} = lists:last(Ms),
                    Rest = binary:part(Bin, Pos + 1, byte_size(Bin) - Pos - 1),
                    case string:lexemes(Rest, " ") of
                        [_State, PPid | _] -> binary_to_integer(PPid);
                        _ -> undefined
                    end
            end;
        {error, _} -> undefined
    end.
