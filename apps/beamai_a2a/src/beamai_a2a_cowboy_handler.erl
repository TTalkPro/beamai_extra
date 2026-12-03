%%%-------------------------------------------------------------------
%%% @doc A2A 1.0 Cowboy 适配器（可选）
%%%
%%% 把 Cowboy 请求交给 {@link beamai_a2a_http_handler}。server 进程常驻，
%%% 路由状态里只带它的 pid 或注册名——每个请求都打到同一个 server，任务
%%% 跨请求可见。
%%%
%%% ```erlang
%%% {ok, _} = beamai_a2a_server:start_link(#{name => my_agent, card => Card,
%%%                                          executor => Executor}),
%%% Routes = beamai_a2a_cowboy_handler:routes(my_agent, #{}),
%%% %% => /.well-known/agent-card.json、/a2a（JSON-RPC）、/a2a/rest/...（HTTP+JSON）
%%% Dispatch = cowboy_router:compile([{'_', Routes}]),
%%% {ok, _} = cowboy:start_clear(a2a, [{port, 8080}], #{env => #{dispatch => Dispatch}}).
%%% '''
%%%
%%% 名片里的接口 URL 要和这里的挂载路径一致，例如：
%%% ```erlang
%%% interfaces => [#{url => <<"https://host/a2a">>, binding => jsonrpc},
%%%                #{url => <<"https://host/a2a/rest">>, binding => http_json}]
%%% '''
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_cowboy_handler).

-export([init/2, routes/2]).

-define(MAX_BODY, 10 * 1024 * 1024).

%% @doc 生成路由
%%
%% Opts：
%% - `jsonrpc_path'（缺省 "/a2a"，undefined 关闭）
%% - `rest_path'（缺省 "/a2a/rest"，undefined 关闭）
%% - `card_path'（缺省 "/.well-known/agent-card.json"）
%% - `cors'、`keepalive'、`max_body'：透传给处理器
-spec routes(beamai_a2a_server:server(), map()) -> list().
routes(Server, Opts) ->
    Base = maps:with([cors, keepalive, max_body], Opts),
    St = Base#{server => Server},
    Card = [{maps:get(card_path, Opts, "/.well-known/agent-card.json"), ?MODULE,
             St#{binding => agent_card}}],
    Rpc = case maps:get(jsonrpc_path, Opts, "/a2a") of
        undefined -> [];
        P -> [{P, ?MODULE, St#{binding => jsonrpc}}]
    end,
    Rest = case maps:get(rest_path, Opts, "/a2a/rest") of
        undefined -> [];
        R -> [{R ++ "/[...]", ?MODULE, St#{binding => rest}}]
    end,
    Card ++ Rpc ++ Rest.

%% @doc Cowboy 回调
init(Req0, State) ->
    case cowboy_req:method(Req0) of
        <<"OPTIONS">> ->
            Req = cowboy_req:reply(204, #{
                <<"access-control-allow-origin">> => <<"*">>,
                <<"access-control-allow-methods">> => <<"GET, POST, DELETE, OPTIONS">>,
                <<"access-control-allow-headers">> =>
                    <<"content-type, authorization, x-api-key, a2a-version, a2a-extensions, if-none-match">>,
                <<"access-control-max-age">> => <<"86400">>
            }, <<>>, Req0),
            {ok, Req, State};
        Method ->
            case read_body(Req0, maps:get(max_body, State, ?MAX_BODY)) of
                {ok, Body, Req1} ->
                    Request = #{
                        method => Method,
                        path => rest_path(Req1),
                        query => cowboy_req:parse_qs(Req1),
                        headers => maps:to_list(cowboy_req:headers(Req1)),
                        body => Body
                    },
                    respond(beamai_a2a_http_handler:handle(Request, State), Req1, State);
                {error, too_large, Req1} ->
                    Req = cowboy_req:reply(413, #{}, <<>>, Req1),
                    {ok, Req, State}
            end
    end.

%%====================================================================
%% 内部
%%====================================================================

respond({reply, Status, Headers, Body}, Req0, State) ->
    {ok, cowboy_req:reply(Status, Headers, Body, Req0), State};
respond({stream, Status, Headers, Stream}, Req0, State) ->
    Req = cowboy_req:stream_reply(Status, Headers, Req0),
    stream_loop(Stream, Req),
    {ok, Req, State}.

stream_loop(Stream, Req) ->
    case beamai_a2a_http_handler:next_chunk(Stream) of
        {data, Data, Stream1} ->
            ok = cowboy_req:stream_body(Data, nofin, Req),
            stream_loop(Stream1, Req);
        done ->
            cowboy_req:stream_body(<<>>, fin, Req)
    end.

rest_path(Req) ->
    case cowboy_req:path_info(Req) of
        undefined -> <<"/">>;
        Segs -> iolist_to_binary([[<<"/">>, uri_string:quote(S)] || S <- Segs])
    end.

read_body(Req, Max) ->
    read_body(Req, Max, <<>>).

read_body(Req0, Max, Acc) ->
    case cowboy_req:read_body(Req0, #{length => 1024 * 1024}) of
        {ok, Data, Req} when byte_size(Acc) + byte_size(Data) =< Max ->
            {ok, <<Acc/binary, Data/binary>>, Req};
        {more, Data, Req} when byte_size(Acc) + byte_size(Data) =< Max ->
            read_body(Req, Max, <<Acc/binary, Data/binary>>);
        {_, _, Req} ->
            {error, too_large, Req}
    end.
