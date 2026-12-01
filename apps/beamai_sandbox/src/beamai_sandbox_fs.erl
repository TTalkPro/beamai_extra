%%%-------------------------------------------------------------------
%%% @doc 文件系统探查：stat / access / realpath 的近似实现，用 file 模块与 /proc 自己算。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_sandbox_fs).

-include_lib("kernel/include/file.hrl").

-export([stat/2, lexists/1, is_dir/1, is_regular/1, is_symlink/1, real_path/1,
         access/2, effective_uid/0, effective_gids/0, is_linux/0]).

-define(MAX_LINKS, 40).

%% @doc stat；Follow = true 跟符号链接。不存在 / 读不了 ⇒ undefined
-spec stat(binary(), boolean()) -> #file_info{} | undefined.
stat(Path, Follow) ->
    R = case Follow of
            true -> file:read_file_info(Path, [{time, posix}]);
            false -> file:read_link_info(Path, [{time, posix}])
        end,
    case R of
        {ok, Info} -> Info;
        {error, _} -> undefined
    end.

%% @doc 路径本身存在（符号链接不跟，坏链接也算存在）
-spec lexists(binary()) -> boolean().
lexists(Path) -> stat(Path, false) =/= undefined.

-spec is_dir(#file_info{} | undefined) -> boolean().
is_dir(#file_info{type = directory}) -> true;
is_dir(_) -> false.

-spec is_regular(#file_info{} | undefined) -> boolean().
is_regular(#file_info{type = regular}) -> true;
is_regular(_) -> false.

-spec is_symlink(#file_info{} | undefined) -> boolean().
is_symlink(#file_info{type = symlink}) -> true;
is_symlink(_) -> false.

%% @doc 全解符号链接后的真实路径；某一级不存在 / 链接成环 ⇒ undefined
-spec real_path(binary()) -> binary() | undefined.
real_path(Path) ->
    case beamai_sandbox_paths:absolute(Path) of
        false -> undefined;
        true ->
            Segs = [S || S <- binary:split(beamai_sandbox_paths:normalize(Path), <<"/">>, [global]), S =/= <<>>],
            walk(<<"/">>, Segs, 0)
    end.

walk(Acc, [], _Hops) -> Acc;
walk(_Acc, _Segs, Hops) when Hops > ?MAX_LINKS -> undefined;
walk(Acc, [Seg | Rest], Hops) ->
    Next = beamai_sandbox_paths:join(Acc, Seg),
    case file:read_link_info(Next) of
        {ok, #file_info{type = symlink}} ->
            case file:read_link_all(Next) of
                {ok, Target0} ->
                    Target = unicode:characters_to_binary(Target0),
                    Resolved = beamai_sandbox_paths:join(Acc, Target),
                    Segs = [S || S <- binary:split(Resolved, <<"/">>, [global]), S =/= <<>>],
                    walk(<<"/">>, Segs ++ Rest, Hops + 1);
                {error, _} -> undefined
            end;
        {ok, _} -> walk(Next, Rest, Hops);
        {error, _} -> undefined
    end.

%% @doc 按有效身份判能不能写 / 执行（access(2) 的近似：模式位 + 属主 / 属组；
%% root 执行要求至少一个 x 位）⇒ ok | eacces | enoent
-spec access(binary(), write | execute) -> ok | eacces | enoent.
access(Path, Mode) ->
    case stat(Path, true) of
        undefined -> enoent;
        #file_info{mode = M, uid = Uid, gid = Gid} ->
            Bits = case Mode of write -> 2; execute -> 1 end,
            Euid = effective_uid(),
            Ok = case Euid of
                     0 when Mode =:= write -> true;
                     0 -> M band 8#111 =/= 0;
                     Uid -> (M bsr 6) band Bits =/= 0;
                     _ ->
                         case lists:member(Gid, effective_gids()) of
                             true -> (M bsr 3) band Bits =/= 0;
                             false -> M band Bits =/= 0
                         end
                 end,
            case Ok of true -> ok; false -> eacces end
    end.

%% @doc 本进程的有效 uid（读 /proc/self/status）
-spec effective_uid() -> integer().
effective_uid() ->
    case status_ids(<<"Uid:">>) of
        [_Real, Eff | _] -> Eff;
        _ -> -1
    end.

%% @doc 本进程的有效 gid 与附加组
-spec effective_gids() -> [non_neg_integer()].
effective_gids() ->
    Egid = case status_ids(<<"Gid:">>) of
               [_, E | _] -> [E];
               _ -> []
           end,
    Egid ++ status_ids(<<"Groups:">>).

%% @doc 在 Linux 上？
-spec is_linux() -> boolean().
is_linux() -> os:type() =:= {unix, linux}.

status_ids(Field) ->
    case file:read_file("/proc/self/status") of
        {ok, Bin} ->
            Lines = binary:split(Bin, <<"\n">>, [global]),
            case [L || L <- Lines, binary:longest_common_prefix([L, Field]) =:= byte_size(Field)] of
                [Line | _] ->
                    Rest = binary:part(Line, byte_size(Field), byte_size(Line) - byte_size(Field)),
                    [binary_to_integer(T) || T <- string:lexemes(Rest, " \t"), T =/= <<>>];
                [] -> []
            end;
        {error, _} -> []
    end.
