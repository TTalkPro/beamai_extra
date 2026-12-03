%%%-------------------------------------------------------------------
%%% @doc A2A 认证与限流中间件
%%%
%%% 在请求进入操作层之前做两件事：
%%% 1. API Key 认证（{@link beamai_a2a_auth}，Bearer / X-API-Key）；
%%% 2. 限流（{@link beamai_a2a_rate_limit}，按 Key 或客户端 IP）。
%%%
%%% 成功返回调用者主体：
%%% ```
%%% {ok, #{owner => binary(), authenticated => boolean()}, RateLimitInfo}
%%% '''
%%% `owner' 用于任务隔离：已认证调用者是 API Key 的 SHA-256 前缀
%%% （`key:<hex>'，不保存原始 Key），否则为 `anonymous'。
%%%
%%% 失败返回 `{error, beamai_a2a_errors:error(), RateLimitInfo}'
%%% （类型 unauthenticated / permission_denied / rate_limited）。
%%%
%%% 认证与限流两个服务进程都没起时（未启动 beamai_a2a 应用），视为都关闭。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_middleware).

-export([
    check/1,
    principal/1,
    client_key/1
]).

%% @doc 认证 + 限流
-spec check([{binary(), binary()}]) ->
    {ok, map(), map()} | {error, beamai_a2a_errors:error(), map()}.
check(Headers) ->
    case authenticate(Headers) of
        {ok, Principal, RateKey} ->
            case rate_limit(RateKey) of
                {ok, Info} -> {ok, Principal, Info};
                {error, Info} -> {error, rate_limit_error(Info), Info}
            end;
        {error, Err} ->
            {error, Err, #{enabled => false}}
    end.

%% @doc 认证信息 → 主体
-spec principal(map()) -> map().
principal(#{key := Key}) when is_binary(Key) ->
    Hash = binary:encode_hex(binary:part(crypto:hash(sha256, Key), 0, 12), lowercase),
    #{owner => <<"key:", Hash/binary>>, authenticated => true};
principal(_) ->
    #{owner => <<"anonymous">>, authenticated => false}.

%% @doc 认证关闭时的限流键（取 X-Forwarded-For / X-Real-IP 的首个地址）
-spec client_key([{binary(), binary()}]) -> binary().
client_key(Headers) ->
    case header(Headers, <<"x-forwarded-for">>) of
        undefined ->
            case header(Headers, <<"x-real-ip">>) of
                undefined -> <<"anonymous">>;
                Ip -> <<"ip:", (string:trim(Ip))/binary>>
            end;
        Fwd ->
            [First | _] = binary:split(Fwd, <<",">>),
            <<"ip:", (string:trim(First))/binary>>
    end.

%%====================================================================
%% 内部
%%====================================================================

authenticate(Headers) ->
    case running(beamai_a2a_auth) andalso beamai_a2a_auth:is_enabled() of
        false ->
            {ok, principal(#{}), client_key(Headers)};
        true ->
            case beamai_a2a_auth:authenticate(Headers) of
                {ok, #{key := Key} = Info} ->
                    {ok, principal(Info), Key};
                {ok, Info} ->
                    {ok, principal(Info), client_key(Headers)};
                {error, missing_api_key} ->
                    {error, beamai_a2a_errors:new(unauthenticated, <<"Authentication required">>,
                        #{hint => <<"Provide an API key via Authorization: Bearer <key> or X-API-Key">>})};
                {error, insufficient_permissions} ->
                    {error, beamai_a2a_errors:new(permission_denied, <<"Insufficient permissions">>)};
                {error, key_expired} ->
                    {error, beamai_a2a_errors:new(unauthenticated, <<"API key expired">>)};
                {error, _} ->
                    {error, beamai_a2a_errors:new(unauthenticated, <<"Invalid API key">>)}
            end
    end.

rate_limit(Key) ->
    case running(beamai_a2a_rate_limit) andalso beamai_a2a_rate_limit:is_enabled() of
        false ->
            {ok, #{enabled => false}};
        true ->
            case beamai_a2a_rate_limit:check_and_consume(Key) of
                {ok, Info} -> {ok, Info};
                {error, rate_limited, Info} -> {error, Info}
            end
    end.

rate_limit_error(Info) ->
    beamai_a2a_errors:new(rate_limited, <<"Rate limit exceeded">>,
                          #{retryAfter => maps:get(retry_after, Info, 0),
                            limit => maps:get(limit, Info, 0)}).

running(Name) ->
    whereis(Name) =/= undefined.

header(Headers, Name) ->
    case [V || {K, V} <- Headers, string:lowercase(K) =:= Name] of
        [V | _] -> V;
        [] -> undefined
    end.
