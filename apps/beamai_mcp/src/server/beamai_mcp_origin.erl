%%%-------------------------------------------------------------------
%%% @doc 浏览器 Origin 的放行判定（MCP HTTP 端点用）。
%%%
%%% 路由配置 `origin_allowed' 决定策略：
%%%
%%% - 不配（`undefined'，缺省）：不检查 Origin，CORS 回 `*'——与历史行为一致，
%%%   已部署的端点不受影响；
%%% - `loopback'：只放行 `http(s)://' + 回环主机名（localhost、127.0.0.0/8、
%%%   `[::1]'，端口随意）。给只在本机用的端点：本机网页能连，别的站点经
%%%   DNS rebinding 连不上；`null' 与别的 scheme 都拒；
%%% - `[Origin]'：白名单（逐字比，区分大小写）；
%%% - `fun((binary()) -> boolean())'：宿主自定义谓词（抛异常 ⇒ 拒）；
%%% - `any'：全部放行（只给开发用）。
%%%
%%% 配了策略后：没有 Origin 头的请求（curl、服务端到服务端）照常放行；
%%% 带 Origin 且不放行 ⇒ 403；放行 ⇒ CORS 回显该 Origin（并带 `vary: origin'）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_mcp_origin).

-export([check/2, is_loopback/1, allow_origin_header/2]).

-type policy() :: undefined | any | loopback | [binary()]
                | fun((binary()) -> boolean()).

-export_type([policy/0]).

%% @doc 这个 Origin 放不放行。Origin 为 `undefined'（请求没带）一律放行。
-spec check(policy(), binary() | undefined) -> boolean().
check(_Policy, undefined) ->
    true;
check(undefined, _Origin) ->
    true;
check(any, _Origin) ->
    true;
check(loopback, Origin) ->
    is_loopback(Origin);
check(List, Origin) when is_list(List) ->
    lists:member(Origin, List);
check(Fun, Origin) when is_function(Fun, 1) ->
    try Fun(Origin) =:= true
    catch _:_ -> false
    end;
check(_Policy, _Origin) ->
    false.

%% @doc 是否为 `http(s)://' + 回环主机名（localhost、127.0.0.0/8、`[::1]'）。
-spec is_loopback(binary()) -> boolean().
is_loopback(Origin) when is_binary(Origin) ->
    Trimmed = string:trim(Origin),
    case strip_scheme(Trimmed) of
        {ok, HostPort} ->
            no_path(HostPort) andalso loopback_hostport(HostPort);
        error ->
            false
    end;
is_loopback(_) ->
    false.

%% @doc 放行后 CORS `access-control-allow-origin' 应回的值：
%% 未配策略 ⇒ `*'（历史行为）；配了策略且请求带 Origin ⇒ 回显；
%% 配了策略但请求没带 Origin ⇒ `undefined'（不发该头）。
-spec allow_origin_header(policy(), binary() | undefined) -> binary() | undefined.
allow_origin_header(undefined, _Origin) -> <<"*">>;
allow_origin_header(_Policy, undefined) -> undefined;
allow_origin_header(_Policy, Origin) -> Origin.

%%====================================================================
%% 内部函数
%%====================================================================

strip_scheme(<<"http://", Rest/binary>>) -> {ok, Rest};
strip_scheme(<<"https://", Rest/binary>>) -> {ok, Rest};
strip_scheme(_) -> error.

no_path(HostPort) ->
    HostPort =/= <<>> andalso
        binary:match(HostPort, [<<"/">>, <<"@">>, <<"?">>, <<"#">>]) =:= nomatch.

loopback_hostport(<<"[", Rest/binary>>) ->
    case binary:split(Rest, <<"]">>) of
        [Host, PortPart] ->
            string:lowercase(Host) =:= <<"::1">> andalso optional_port(PortPart);
        _ ->
            false
    end;
loopback_hostport(HostPort) ->
    case binary:split(HostPort, <<":">>) of
        [Host] -> loopback_name(Host);
        [Host, Port] -> loopback_name(Host) andalso valid_port(Port)
    end.

optional_port(<<>>) -> true;
optional_port(<<":", Port/binary>>) -> valid_port(Port);
optional_port(_) -> false.

valid_port(Port) when byte_size(Port) > 0, byte_size(Port) =< 5 ->
    lists:all(fun(C) -> C >= $0 andalso C =< $9 end, binary_to_list(Port));
valid_port(_) ->
    false.

loopback_name(Host) ->
    case string:lowercase(Host) of
        <<"localhost">> -> true;
        Lower ->
            case inet:parse_ipv4strict_address(binary_to_list(Lower)) of
                {ok, {127, _, _, _}} -> true;
                _ -> false
            end
    end.
