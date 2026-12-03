%%%-------------------------------------------------------------------
%%% @doc 端到端：真起 Cowboy，用本仓客户端走 JSON-RPC 与 HTTP+JSON 两种绑定
%%%
%%% 另用 httpc 直接打原始请求，核对线上细节（版本协商、扩展、名片 ETag、
%%% 错误体格式），并起一个本地 webhook 接收端核对推送投递。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_e2e_tests).

-include_lib("eunit/include/eunit.hrl").

%% 本模块兼作 webhook 接收端的 Cowboy 处理器
-export([init/2]).

-define(LISTENER, beamai_a2a_e2e_listener).
-define(KEY, <<"sk-e2e-key">>).

%%====================================================================
%% 夹具
%%====================================================================

setup() ->
    {ok, _} = application:ensure_all_started(beamai_core),
    {ok, _} = application:ensure_all_started(cowboy),
    {ok, _} = application:ensure_all_started(gun),
    {ok, _} = application:ensure_all_started(inets),
    start_unlinked(beamai_a2a_push, fun() -> beamai_a2a_push:start_link(#{retries => 0}) end),
    start_unlinked(beamai_a2a_auth, fun() ->
        beamai_a2a_auth:start_link(#{enabled => true, allow_anonymous => true}) end),
    {ok, _} = beamai_a2a_auth:add_key(?KEY, #{name => <<"e2e">>}),
    register(e2e_hook_sink, spawn(fun hook_sink/0)),
    %% 先起监听拿端口，再按端口生成名片
    Dispatch0 = cowboy_router:compile([{'_', [{"/placeholder", ?MODULE, #{}}]}]),
    {ok, _} = cowboy:start_clear(?LISTENER, [{port, 0}], #{env => #{dispatch => Dispatch0}}),
    Port = ranch:get_port(?LISTENER),
    Base = <<"http://127.0.0.1:", (integer_to_binary(Port))/binary>>,
    {ok, Server} = beamai_a2a_server:start(#{
        card => #{
            name => <<"e2e">>, description => <<"e2e agent">>,
            interfaces => [#{url => <<Base/binary, "/a2a">>, binding => jsonrpc},
                           #{url => <<Base/binary, "/a2a/rest">>, binding => http_json}],
            extensions => [#{uri => <<"urn:e2e:opt">>}]
        },
        extended_card => #{description => <<"for authenticated callers">>},
        executor => fun executor/1,
        allow_private_webhooks => true,
        blocking_timeout => 5000
    }),
    Routes = beamai_a2a_cowboy_handler:routes(Server, #{keepalive => 1000})
             ++ [{"/hook", ?MODULE, #{}}],
    cowboy:set_env(?LISTENER, dispatch, cowboy_router:compile([{'_', Routes}])),
    #{server => Server, base => Base}.

cleanup(#{server := Server}) ->
    ok = cowboy:stop_listener(?LISTENER),
    beamai_a2a_server:stop(Server),
    exit(whereis(e2e_hook_sink), kill),
    ok.

start_unlinked(Name, Start) ->
    case whereis(Name) of
        undefined -> {ok, P} = Start(), unlink(P);
        _ -> ok
    end.

executor(#{message := Msg} = Ctx) ->
    case beamai_a2a_convert:message_text(Msg) of
        <<"ask">> -> {input_required, <<"name?">>};
        <<"block">> -> receive never -> ok end;
        <<"slow">> ->
            T = maps:get(task, Ctx),
            ok = beamai_a2a_task:working(T, <<"thinking">>),
            timer:sleep(100),
            ok = beamai_a2a_task:add_artifact(T, <<"slow result">>),
            {ok, <<"final">>};
        <<"ext">> -> {ok, iolist_to_binary(lists:join(<<",">>, maps:get(extensions, Ctx)))};
        <<"msg">> -> {message, <<"just a message">>};
        Text -> {ok, <<"echo: ", Text/binary>>}
    end.

e2e_test_() ->
    {setup, fun setup/0, fun cleanup/1,
     fun(Env) ->
         [{atom_to_list(B) ++ ": " ++ Name, {timeout, 30, fun() -> F(client(Env, B)) end}}
          || B <- [jsonrpc, http_json], {Name, F} <- client_cases()]
         ++ [{Name, {timeout, 30, fun() -> F(Env) end}} || {Name, F} <- raw_cases()]
     end}.

client(#{base := Base}, Binding) ->
    {ok, C} = beamai_a2a_client:connect(Base, #{bindings => [Binding]}),
    C.

msg(Text) -> beamai_a2a_client:text_message(Text).

state(#{<<"status">> := #{<<"state">> := S}}) -> S.

%%====================================================================
%% 客户端用例（两种绑定各跑一遍）
%%====================================================================

client_cases() -> [
    {"发现时按偏好选中绑定", fun(C) ->
        ?assert(lists:member(maps:get(binding, C), [<<"JSONRPC">>, <<"HTTP+JSON">>]))
    end},
    {"阻塞发送", fun(C) ->
        {ok, #{<<"task">> := T}} = beamai_a2a_client:send_message(C, msg(<<"hello">>)),
        ?assertEqual(<<"TASK_STATE_COMPLETED">>, state(T)),
        [A] = maps:get(<<"artifacts">>, T),
        ?assertEqual([#{<<"text">> => <<"echo: hello">>}], maps:get(<<"parts">>, A))
    end},
    {"input-required 多轮", fun(C) ->
        {ok, #{<<"task">> := T1}} = beamai_a2a_client:send_message(C, msg(<<"ask">>)),
        ?assertEqual(<<"TASK_STATE_INPUT_REQUIRED">>, state(T1)),
        {ok, #{<<"task">> := T2}} = beamai_a2a_client:send_message(
            C, msg(<<"Ada">>), #{task_id => maps:get(<<"id">>, T1),
                                 context_id => maps:get(<<"contextId">>, T1)}),
        ?assertEqual(<<"TASK_STATE_COMPLETED">>, state(T2))
    end},
    {"流式发送：回调逐个收事件，返回聚合任务", fun(C) ->
        Self = self(),
        {ok, #{<<"task">> := T}} = beamai_a2a_client:send_streaming_message(
            C, msg(<<"slow">>), fun(Ev) -> Self ! {ev, Ev} end),
        ?assertEqual(<<"TASK_STATE_COMPLETED">>, state(T)),
        ?assertEqual(2, length(maps:get(<<"artifacts">>, T))),
        Evs = collect_events(),
        ?assertMatch([#{<<"task">> := _} | _], Evs),
        ?assert(length(Evs) >= 5)
    end},
    {"Get / List / Cancel / Subscribe", fun(C) ->
        {ok, #{<<"task">> := T}} = beamai_a2a_client:send_message(
            C, msg(<<"block">>), #{return_immediately => true}),
        Id = maps:get(<<"id">>, T),
        {ok, G} = beamai_a2a_client:get_task(C, Id, #{history_length => 1}),
        ?assertEqual(Id, maps:get(<<"id">>, G)),
        {ok, L} = beamai_a2a_client:list_tasks(C, #{context_id => maps:get(<<"contextId">>, T),
                                                    page_size => 10, include_artifacts => false}),
        ?assertEqual(1, maps:get(<<"totalSize">>, L)),
        Self = self(),
        Sub = spawn_link(fun() ->
            Self ! {sub_done, beamai_a2a_client:subscribe_to_task(C, Id, fun(E) -> Self ! {sub_ev, E} end)}
        end),
        receive {sub_ev, #{<<"task">> := _}} -> ok after 5000 -> error(no_first_event) end,
        {ok, Canceled} = beamai_a2a_client:cancel_task(C, Id),
        ?assertEqual(<<"TASK_STATE_CANCELED">>, state(Canceled)),
        receive {sub_done, {ok, #{<<"task">> := Final}}} ->
            ?assertEqual(<<"TASK_STATE_CANCELED">>, state(Final))
        after 5000 -> error({subscribe_not_closed, Sub})
        end,
        ?assertMatch({error, {a2a_error, task_not_cancelable, _, _}},
                     beamai_a2a_client:cancel_task(C, Id)),
        ?assertMatch({error, {a2a_error, task_not_found, _, _}},
                     beamai_a2a_client:get_task(C, <<"task_missing">>))
    end},
    {"推送配置 CRUD + 投递到 webhook（带认证头与 token）", fun(C) ->
        {ok, #{<<"task">> := T}} = beamai_a2a_client:send_message(C, msg(<<"ask">>)),
        Id = maps:get(<<"id">>, T),
        Hook = hook_url(C),
        {ok, Cfg} = beamai_a2a_client:create_push_config(C, Id, #{
            <<"url">> => Hook, <<"token">> => <<"tok-1">>,
            <<"authentication">> => #{<<"scheme">> => <<"Bearer">>, <<"credentials">> => <<"hook-secret">>}}),
        Cid = maps:get(<<"id">>, Cfg),
        {ok, #{<<"configs">> := [_]}} = beamai_a2a_client:list_push_configs(C, Id, #{}),
        {ok, _} = beamai_a2a_client:get_push_config(C, Id, Cid),
        e2e_hook_sink ! {subscribe, self()},
        {ok, _} = beamai_a2a_client:send_message(C, msg(<<"Ada">>), #{task_id => Id}),
        Posts = collect_hooks(),
        ?assert(length(Posts) >= 2),
        [{Headers, _} | _] = Posts,
        ?assertEqual(<<"Bearer hook-secret">>, maps:get(<<"authorization">>, Headers)),
        ?assertEqual(<<"tok-1">>, maps:get(<<"x-a2a-notification-token">>, Headers)),
        ?assertEqual(<<"application/a2a+json">>, maps:get(<<"content-type">>, Headers)),
        {_, LastBody} = lists:last(Posts),
        #{<<"statusUpdate">> := Ev} = json:decode(LastBody),
        ?assertEqual(<<"TASK_STATE_COMPLETED">>, state(Ev)),
        {ok, _} = beamai_a2a_client:delete_push_config(C, Id, Cid),
        ?assertMatch({ok, #{<<"configs">> := []}}, beamai_a2a_client:list_push_configs(C, Id, #{}))
    end},
    {"扩展名片：匿名被拒，带 Key 可取", fun(C) ->
        ?assertMatch({error, {a2a_error, unauthenticated, _, _}},
                     beamai_a2a_client:get_extended_agent_card(C)),
        {ok, Card} = beamai_a2a_client:get_extended_agent_card(C#{api_key => ?KEY}),
        ?assertEqual(<<"for authenticated callers">>, maps:get(<<"description">>, Card))
    end},
    {"不同调用者互相隔离", fun(C) ->
        {ok, #{<<"task">> := T}} = beamai_a2a_client:send_message(C#{api_key => ?KEY}, msg(<<"mine">>)),
        Id = maps:get(<<"id">>, T),
        ?assertMatch({ok, _}, beamai_a2a_client:get_task(C#{api_key => ?KEY}, Id)),
        ?assertMatch({error, {a2a_error, task_not_found, _, _}}, beamai_a2a_client:get_task(C, Id))
    end},
    {"扩展协商：声明的扩展交给执行器并在响应头回显", fun(C) ->
        {ok, #{<<"task">> := T}} = beamai_a2a_client:send_message(
            C#{extensions => [<<"urn:e2e:opt">>, <<"urn:unknown">>]}, msg(<<"ext">>)),
        [A] = maps:get(<<"artifacts">>, T),
        ?assertEqual([#{<<"text">> => <<"urn:e2e:opt">>}], maps:get(<<"parts">>, A))
    end},
    {"只回 Message：阻塞与流式都拿到 message", fun(C) ->
        {ok, #{<<"message">> := M}} = beamai_a2a_client:send_message(C, msg(<<"msg">>)),
        ?assertEqual(<<"just a message">>, beamai_a2a_convert:message_text(M)),
        Self = self(),
        {ok, #{<<"message">> := _}} = beamai_a2a_client:send_streaming_message(
            C, msg(<<"msg">>), fun(Ev) -> Self ! {ev, Ev} end),
        ?assertMatch([#{<<"message">> := _}], collect_events())
    end},
    {"参数错误映射为 InvalidParams", fun(C) ->
        ?assertMatch({error, {a2a_error, invalid_params, _, _}},
                     beamai_a2a_client:call(C, send_message,
                                            #{<<"message">> => #{<<"role">> => <<"ROLE_USER">>}}))
    end}
].

%%====================================================================
%% 原始 HTTP 用例
%%====================================================================

raw_cases() -> [
    {"名片：well-known 路径、ETag、304", fun(#{base := Base}) ->
        Url = <<Base/binary, "/.well-known/agent-card.json">>,
        {200, H, Body} = http(get, Url, [], <<>>),
        Card = json:decode(Body),
        ?assertMatch([#{<<"protocolVersion">> := <<"1.0">>} | _], maps:get(<<"supportedInterfaces">>, Card)),
        ETag = proplists:get_value("etag", H),
        ?assertNotEqual(undefined, ETag),
        {304, _, <<>>} = http(get, Url, [{"if-none-match", ETag}], <<>>)
    end},
    {"版本：缺头按 1.0；明确写别的版本 → VersionNotSupported", fun(#{base := Base}) ->
        Req = rpc_body(<<"GetTask">>, #{<<"id">> => <<"x">>}),
        {200, _, B0} = http(post, <<Base/binary, "/a2a">>, [], Req),
        ?assertMatch(#{<<"error">> := #{<<"code">> := -32001}}, json:decode(B0)),
        {200, _, B} = http(post, <<Base/binary, "/a2a">>, [{"a2a-version", "0.3"}], Req),
        #{<<"error">> := E} = json:decode(B),
        ?assertEqual(-32009, maps:get(<<"code">>, E)),
        {400, _, RB} = http(get, <<Base/binary, "/a2a/rest/tasks/x?A2A-Version=0.3">>, [], <<>>),
        ?assertMatch(#{<<"error">> := #{<<"status">> := <<"FAILED_PRECONDITION">>}}, json:decode(RB)),
        {404, _, _} = http(get, <<Base/binary, "/a2a/rest/tasks/x">>, [], <<>>)
    end},
    {"JSON-RPC：解析错误 / 未知方法 / 批量", fun(#{base := Base}) ->
        V = [{"a2a-version", "1.0"}],
        {200, _, B1} = http(post, <<Base/binary, "/a2a">>, V, <<"{not json">>),
        ?assertMatch(#{<<"error">> := #{<<"code">> := -32700}}, json:decode(B1)),
        {200, _, B2} = http(post, <<Base/binary, "/a2a">>, V, rpc_body(<<"message/send">>, #{})),
        ?assertMatch(#{<<"error">> := #{<<"code">> := -32601}}, json:decode(B2)),
        Batch = iolist_to_binary([<<"[">>, rpc_body(<<"GetTask">>, #{<<"id">> => <<"a">>}), <<",">>,
                                  rpc_body(<<"ListTasks">>, #{}), <<",1]">>]),
        {200, _, B3} = http(post, <<Base/binary, "/a2a">>, V, Batch),
        ?assertMatch([#{<<"error">> := #{<<"code">> := -32001}},
                      #{<<"result">> := #{<<"tasks">> := _}},
                      #{<<"error">> := #{<<"code">> := -32600}}],
                     json:decode(B3))
    end},
    {"REST 错误体是 google.rpc.Status", fun(#{base := Base}) ->
        {404, H, B} = http(get, <<Base/binary, "/a2a/rest/tasks/none">>, [{"a2a-version", "1.0"}], <<>>),
        ?assertEqual("application/a2a+json", proplists:get_value("content-type", H)),
        #{<<"error">> := E} = json:decode(B),
        ?assertEqual(404, maps:get(<<"code">>, E)),
        ?assertEqual(<<"NOT_FOUND">>, maps:get(<<"status">>, E)),
        ?assertMatch([#{<<"reason">> := <<"TASK_NOT_FOUND">>}], maps:get(<<"details">>, E))
    end},
    {"JSON-RPC 流式帧：只有 data 行，result 是 StreamResponse", fun(#{base := Base}) ->
        Req = rpc_body(<<"SendStreamingMessage">>, #{<<"message">> => msg(<<"hi">>)}),
        {200, H, B} = http(post, <<Base/binary, "/a2a">>, [{"a2a-version", "1.0"}], Req),
        ?assertEqual("text/event-stream", proplists:get_value("content-type", H)),
        Frames = [F || F <- binary:split(B, <<"\n\n">>, [global]), F =/= <<>>],
        [<<"data: ", First/binary>> | _] = Frames,
        ?assertMatch(#{<<"jsonrpc">> := <<"2.0">>, <<"id">> := 1, <<"result">> := #{<<"task">> := _}},
                     json:decode(First)),
        [?assertMatch(<<"data: ", _/binary>>, F) || F <- Frames]
    end},
    {"扩展响应头回显", fun(#{base := Base}) ->
        Req = rpc_body(<<"ListTasks">>, #{}),
        {200, H, _} = http(post, <<Base/binary, "/a2a">>,
                           [{"a2a-version", "1.0"}, {"a2a-extensions", "urn:e2e:opt, urn:nope"}], Req),
        ?assertEqual("urn:e2e:opt", proplists:get_value("a2a-extensions", H))
    end}
].

%%====================================================================
%% 工具
%%====================================================================

rpc_body(Method, Params) ->
    beamai_utils:encode_json(#{<<"jsonrpc">> => <<"2.0">>, <<"id">> => 1,
                               <<"method">> => Method, <<"params">> => Params}).

http(Method, Url, Headers, Body) ->
    Req = case Method of
        get -> {binary_to_list(Url), Headers};
        _ -> {binary_to_list(Url), Headers, "application/json", Body}
    end,
    {ok, {{_, Status, _}, RespH, RespB}} =
        httpc:request(Method, Req, [{timeout, 10000}], [{body_format, binary}]),
    {Status, RespH, RespB}.

hook_url(#{url := Url}) ->
    #{scheme := S, host := H, port := P} = uri_string:parse(Url),
    iolist_to_binary([S, "://", H, ":", integer_to_binary(P), "/hook"]).

collect_events() ->
    receive {ev, E} -> [E | collect_events()]
    after 200 -> []
    end.

collect_hooks() ->
    receive
        {hook, H, B} ->
            [{H, B} | case is_terminal(B) of
                          true -> [];
                          false -> collect_hooks()
                      end]
    after 5000 -> []
    end.

is_terminal(Body) ->
    case json:decode(Body) of
        #{<<"statusUpdate">> := #{<<"status">> := #{<<"state">> := <<"TASK_STATE_COMPLETED">>}}} -> true;
        _ -> false
    end.

hook_sink() ->
    hook_sink(undefined).
hook_sink(Sub) ->
    receive
        {subscribe, Pid} -> hook_sink(Pid);
        {hook, _, _} = M when is_pid(Sub) -> Sub ! M, hook_sink(Sub);
        {hook, _, _} -> hook_sink(Sub)
    end.

%% webhook 接收端
init(Req0, State) ->
    {ok, Body, Req1} = cowboy_req:read_body(Req0),
    e2e_hook_sink ! {hook, cowboy_req:headers(Req1), Body},
    {ok, cowboy_req:reply(200, #{}, <<>>, Req1), State}.
