%%%-------------------------------------------------------------------
%%% @doc 词法路径运算（POSIX）。
%%%
%%% 全部是**词法**的：不碰文件系统、不跟符号链接（后端自己解真实目标）。路径是
%%% 二进制；`normalize/1' 去掉 `.'、`..'、重复的 `/' 和结尾的 `/'。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_sandbox_paths).

-export([absolute/1, normalize/1, join/2, resolve/2, under/2, same/2, depth/1,
         dirname/1, basename/1, relative/2, join_scoped/2, distinct/1, root/0]).

%% @doc 文件系统根
-spec root() -> binary().
root() -> <<"/">>.

%% @doc 绝对路径？
-spec absolute(binary()) -> boolean().
absolute(<<"/", _/binary>>) -> true;
absolute(_) -> false.

%% @doc 词法规范化
-spec normalize(binary()) -> binary().
normalize(P) ->
    Abs = absolute(P),
    Parts = lists:foldl(fun(<<>>, Acc) -> Acc;
                           (<<".">>, Acc) -> Acc;
                           (<<"..">>, [H | T]) when H =/= <<"..">> -> T;
                           (<<"..">>, []) when Abs -> [];
                           (Seg, Acc) -> [Seg | Acc]
                        end, [], binary:split(P, <<"/">>, [global])),
    Body = iolist_to_binary(lists:join(<<"/">>, lists:reverse(Parts))),
    case {Abs, Body} of
        {true, _} -> <<"/", Body/binary>>;
        {false, <<>>} -> <<".">>;
        {false, _} -> Body
    end.

%% @doc 拼接（B 是绝对路径 ⇒ B）
-spec join(binary(), binary()) -> binary().
join(A, B) ->
    case absolute(B) of
        true -> normalize(B);
        false -> normalize(<<A/binary, "/", B/binary>>)
    end.

%% @doc 相对 Cwd 解析成绝对路径
-spec resolve(binary(), binary()) -> binary().
resolve(P, Cwd) -> join(Cwd, P).

%% @doc P 在 Root 之下（含相等）
-spec under(binary(), binary()) -> boolean().
under(P, Root) ->
    NP = normalize(P),
    case normalize(Root) of
        <<"/">> -> absolute(NP);
        NR ->
            NP =:= NR orelse begin
                L = byte_size(NR),
                byte_size(NP) > L andalso binary:part(NP, 0, L + 1) =:= <<NR/binary, "/">>
            end
    end.

%% @doc 同一个路径（词法）
-spec same(binary(), binary()) -> boolean().
same(A, B) -> normalize(A) =:= normalize(B).

%% @doc 分量数（`/' 是 0）
-spec depth(binary()) -> non_neg_integer().
depth(P) -> length([S || S <- binary:split(normalize(P), <<"/">>, [global]), S =/= <<>>]).

%% @doc 父目录；根 / 单段相对路径 ⇒ undefined
-spec dirname(binary()) -> binary() | undefined.
dirname(P) ->
    case normalize(P) of
        <<"/">> -> undefined;
        N ->
            case binary:matches(N, <<"/">>) of
                [] -> undefined;
                Ms ->
                    {Last, _} = lists:last(Ms),
                    case Last of
                        0 -> <<"/">>;
                        _ -> binary:part(N, 0, Last)
                    end
            end
    end.

%% @doc 最后一段
-spec basename(binary()) -> binary().
basename(P) ->
    case normalize(P) of
        <<"/">> -> <<>>;
        N -> lists:last(binary:split(N, <<"/">>, [global]))
    end.

%% @doc Root 之下的 P ⇒ 相对部分（P 不在 Root 下 ⇒ P）
-spec relative(binary(), binary()) -> binary().
relative(Root, P) ->
    NR = normalize(Root), NP = normalize(P),
    case {NR, under(NP, NR)} of
        {_, false} -> NP;
        {_, true} when NP =:= NR -> <<".">>;
        {<<"/">>, true} -> binary:part(NP, 1, byte_size(NP) - 1);
        {_, true} -> binary:part(NP, byte_size(NR) + 1, byte_size(NP) - byte_size(NR) - 1)
    end.

%% @doc Root 下的子路径；拼出来跑到 Root 外面（`../x'、绝对路径）⇒ undefined
-spec join_scoped(binary(), binary()) -> binary() | undefined.
join_scoped(Root, Sub) ->
    J = join(Root, Sub),
    case under(J, Root) of
        true -> J;
        false -> undefined
    end.

%% @doc 去重（规范化后比，保序）
-spec distinct([binary()]) -> [binary()].
distinct(Paths) ->
    {Out, _} = lists:foldl(fun(P, {Acc, Seen}) ->
                               N = normalize(P),
                               case maps:is_key(N, Seen) of
                                   true -> {Acc, Seen};
                                   false -> {[N | Acc], Seen#{N => true}}
                               end
                           end, {[], #{}}, Paths),
    lists:reverse(Out).
