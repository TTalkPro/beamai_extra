%%%-------------------------------------------------------------------
%%% @doc HMAC 密钥的来处。
%%%
%%% 32 字节随机数，第一次用时生成、写进宿主给的存处，之后一直用它（占位符要
%%% 跨重启稳定，历史消息才能每轮重遮成同样的字节）。存处由宿主决定：
%%%
%%% - `file(Path)'：文件（权限 0600，父目录不存在就建）；
%%% - `#{read := fun(() -> {ok, Bin} | not_found | {error, R}),
%%%      write := fun((Bin) -> ok | {error, R})}'：钥匙串、密钥服务等。
%%%
%%% ⛔ 读失败（不是「没有」，而是「读不出」）时**不**重新生成：那会让所有已发出
%%% 的占位符失效，且掩盖了存处坏掉这件事——返回 `{error, {key_unreadable, R}}'，
%%% 调用方据此拦下请求。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_privacy_key).

-export([random_key/0, file/1, load_or_create/1]).

-export_type([storage/0]).

-type storage() :: #{read := fun(() -> {ok, binary()} | not_found | {error, term()}),
                     write := fun((binary()) -> ok | {error, term()})}.

%% @doc 新的随机钥匙
-spec random_key() -> binary().
random_key() -> crypto:strong_rand_bytes(beamai_privacy_placeholder:key_bytes()).

%% @doc 文件存处
-spec file(file:filename_all()) -> storage().
file(Path) ->
    #{read => fun() ->
                  case file:read_file(Path) of
                      {ok, Bin} -> {ok, Bin};
                      {error, enoent} -> not_found;
                      {error, R} -> {error, R}
                  end
              end,
      write => fun(Bin) ->
                   ok = filelib:ensure_dir(Path),
                   Tmp = iolist_to_binary([Path, <<".tmp">>]),
                   case file:write_file(Tmp, Bin, [exclusive, raw]) of
                       ok ->
                           _ = file:change_mode(Tmp, 8#600),
                           file:rename(Tmp, Path);
                       {error, eexist} ->
                           _ = file:delete(Tmp),
                           {error, {stale_tmp, Tmp}};
                       {error, R} ->
                           {error, R}
                   end
               end}.

%% @doc 读出钥匙；没有就生成并写进去
-spec load_or_create(storage()) -> {ok, binary()} | {error, term()}.
load_or_create(#{read := Read, write := Write}) ->
    case Read() of
        {ok, Key} ->
            case beamai_privacy_placeholder:check_key(Key) of
                {ok, _} = Ok -> Ok;
                {error, R} -> {error, {key_unreadable, R}}
            end;
        not_found ->
            Key = random_key(),
            case Write(Key) of
                ok -> {ok, Key};
                {error, R} -> {error, {key_unwritable, R}}
            end;
        {error, R} ->
            {error, {key_unreadable, R}}
    end.
