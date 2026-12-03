%%%-------------------------------------------------------------------
%%% @doc 操作层（绑定无关）测试：进程内直接调 beamai_a2a_handler
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_handler_tests).

-include_lib("eunit/include/eunit.hrl").

-define(H, beamai_a2a_handler).

%%====================================================================
%% 夹具
%%====================================================================

start_server(Extra) ->
    ensure_push(),
    Opts = maps:merge(#{
        card => #{name => <<"t">>, description => <<"test agent">>,
                  url => <<"http://localhost/a2a">>},
        executor => fun executor/1,
        allow_private_webhooks => true
    }, Extra),
    {ok, S} = beamai_a2a_server:start(Opts),
    S.

ensure_push() ->
    case whereis(beamai_a2a_push) of
        undefined ->
            {ok, P} = beamai_a2a_push:start_link(#{retries => 0}),
            unlink(P);
        _ -> ok
    end.

%% 按消息文本选行为
executor(#{message := Msg} = Ctx) ->
    case beamai_a2a_convert:message_text(Msg) of
        <<"ask">> -> {input_required, <<"what is your name?">>};
        <<"auth">> -> {auth_required, <<"please sign in">>};
        <<"reject">> -> {rejected, <<"no">>};
        <<"fail">> -> {error, broken};
        <<"crash">> -> error(boom);
        <<"block">> -> receive never -> ok end;
        <<"msg">> -> {message, <<"quick answer">>};
        <<"emit-then-msg">> ->
            ok = beamai_a2a_task:working(maps:get(task, Ctx), <<"thinking">>),
            {message, <<"done thinking">>};
        <<"slow-msg">> -> timer:sleep(300), {message, <<"late">>};
        <<"silent">> -> ok;
        <<"stream">> ->
            T = maps:get(task, Ctx),
            ok = beamai_a2a_task:working(T, <<"step 1">>),
            Art = beamai_a2a_convert:new_artifact(<<"part-1">>, #{artifact_id => <<"a1">>}),
            ok = beamai_a2a_task:append_artifact(T, Art, false, false),
            ok = beamai_a2a_task:append_artifact(T, Art#{<<"parts">> => [beamai_a2a_convert:text_part(<<"part-2">>)]},
                                                 true, true),
            ok = beamai_a2a_task:complete(T, undefined),
            ok;
        Text -> {ok, <<"echo: ", Text/binary>>}
    end.

msg(Text) -> beamai_a2a_convert:text_message(user, Text).

send(S, Text) -> send(S, Text, #{}).
send(S, Text, Extra) ->
    ?H:call(S, send_message, maps:merge(#{<<"message">> => msg(Text)}, Extra)).

state(#{<<"status">> := #{<<"state">> := St}}) -> St.

with_server(Extra, Tests) ->
    {setup, fun() -> start_server(Extra) end, fun beamai_a2a_server:stop/1,
     fun(S) -> [{Name, fun() -> F(S) end} || {Name, F} <- Tests] end}.

%%====================================================================
%% SendMessage
%%====================================================================

send_message_test_() ->
    with_server(#{}, [
        {"阻塞发送等到终态，产物与历史齐全", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"hi">>),
            ?assertEqual(<<"TASK_STATE_COMPLETED">>, state(T)),
            [Art] = maps:get(<<"artifacts">>, T),
            ?assertEqual([#{<<"text">> => <<"echo: hi">>}], maps:get(<<"parts">>, Art)),
            [UserMsg] = maps:get(<<"history">>, T),
            ?assertEqual(<<"ROLE_USER">>, maps:get(<<"role">>, UserMsg)),
            ?assertEqual(maps:get(<<"id">>, T), maps:get(<<"taskId">>, UserMsg)),
            ?assert(is_binary(maps:get(<<"contextId">>, T))),
            ?assertMatch(<<_:4/binary, "-", _/binary>>,
                         maps:get(<<"timestamp">>, maps:get(<<"status">>, T)))
        end},
        {"returnImmediately 立即返回未完成任务", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"block">>,
                #{<<"configuration">> => #{<<"returnImmediately">> => true}}),
            ?assertNotEqual(<<"TASK_STATE_COMPLETED">>, state(T)),
            {ok, C} = ?H:call(S, cancel_task, #{<<"id">> => maps:get(<<"id">>, T)}),
            ?assertEqual(<<"TASK_STATE_CANCELED">>, state(C))
        end},
        {"historyLength = 0 不出 history", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"hi">>,
                #{<<"configuration">> => #{<<"historyLength">> => 0}}),
            ?assertNot(maps:is_key(<<"history">>, T))
        end},
        {"客户端给的 contextId 被沿用", fun(S) ->
            M = (msg(<<"hi">>))#{<<"contextId">> => <<"ctx-1">>},
            {ok, #{<<"task">> := T}} = ?H:call(S, send_message, #{<<"message">> => M}),
            ?assertEqual(<<"ctx-1">>, maps:get(<<"contextId">>, T))
        end},
        {"各种结果映射到对应状态", fun(S) ->
            Cases = [{<<"ask">>, <<"TASK_STATE_INPUT_REQUIRED">>},
                     {<<"auth">>, <<"TASK_STATE_AUTH_REQUIRED">>},
                     {<<"reject">>, <<"TASK_STATE_REJECTED">>},
                     {<<"fail">>, <<"TASK_STATE_FAILED">>},
                     {<<"crash">>, <<"TASK_STATE_FAILED">>}],
            [begin
                 {ok, #{<<"task">> := T}} = send(S, In),
                 ?assertEqual({In, Want}, {In, state(T)})
             end || {In, Want} <- Cases]
        end},
        {"input-required 多轮：带 taskId 续接", fun(S) ->
            {ok, #{<<"task">> := T1}} = send(S, <<"ask">>),
            ?assertEqual(<<"TASK_STATE_INPUT_REQUIRED">>, state(T1)),
            Q = maps:get(<<"message">>, maps:get(<<"status">>, T1)),
            ?assertEqual(<<"what is your name?">>, beamai_a2a_convert:message_text(Q)),
            Id = maps:get(<<"id">>, T1),
            M = (msg(<<"Ada">>))#{<<"taskId">> => Id},
            {ok, #{<<"task">> := T2}} = ?H:call(S, send_message, #{<<"message">> => M}),
            ?assertEqual(Id, maps:get(<<"id">>, T2)),
            ?assertEqual(<<"TASK_STATE_COMPLETED">>, state(T2)),
            %% 历史：用户 → agent 提问 → 用户
            Roles = [maps:get(<<"role">>, H) || H <- maps:get(<<"history">>, T2)],
            ?assertEqual([<<"ROLE_USER">>, <<"ROLE_AGENT">>, <<"ROLE_USER">>], Roles)
        end},
        {"终态任务再发消息 → UnsupportedOperation", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"hi">>),
            M = (msg(<<"again">>))#{<<"taskId">> => maps:get(<<"id">>, T)},
            ?assertMatch({error, {a2a_error, unsupported_operation, _, _}},
                         ?H:call(S, send_message, #{<<"message">> => M}))
        end},
        {"未知 taskId → TaskNotFound", fun(S) ->
            M = (msg(<<"x">>))#{<<"taskId">> => <<"task_nope">>},
            ?assertMatch({error, {a2a_error, task_not_found, _, _}},
                         ?H:call(S, send_message, #{<<"message">> => M}))
        end},
        {"contextId 与任务不符 → InvalidParams", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"ask">>),
            M = (msg(<<"x">>))#{<<"taskId">> => maps:get(<<"id">>, T), <<"contextId">> => <<"other">>},
            ?assertMatch({error, {a2a_error, invalid_params, _, _}},
                         ?H:call(S, send_message, #{<<"message">> => M}))
        end},
        {"消息校验：缺 messageId / 空 parts / 多内容 Part", fun(S) ->
            Bad = [#{<<"role">> => <<"ROLE_USER">>, <<"parts">> => [#{<<"text">> => <<"x">>}]},
                   #{<<"messageId">> => <<"m">>, <<"role">> => <<"ROLE_USER">>, <<"parts">> => []},
                   #{<<"messageId">> => <<"m">>, <<"role">> => <<"user">>,
                     <<"parts">> => [#{<<"text">> => <<"x">>}]},
                   #{<<"messageId">> => <<"m">>, <<"role">> => <<"ROLE_USER">>,
                     <<"parts">> => [#{<<"text">> => <<"x">>, <<"url">> => <<"u">>}]}],
            [?assertMatch({error, {a2a_error, invalid_params, _, _}},
                          ?H:call(S, send_message, #{<<"message">> => B})) || B <- Bad]
        end},
        {"acceptedOutputModes 不兼容 → ContentTypeNotSupported", fun(S) ->
            ?assertMatch({error, {a2a_error, content_type_not_supported, _, _}},
                         send(S, <<"hi">>, #{<<"configuration">> =>
                                                #{<<"acceptedOutputModes">> => [<<"image/png">>]}}))
        end}
    ]).

%%====================================================================
%% Get / List / Cancel
%%====================================================================

task_ops_test_() ->
    with_server(#{}, [
        {"GetTask 与 historyLength", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"ask">>),
            Id = maps:get(<<"id">>, T),
            {ok, G} = ?H:call(S, get_task, #{<<"id">> => Id, <<"historyLength">> => 1}),
            ?assertEqual(1, length(maps:get(<<"history">>, G))),
            ?assertMatch({error, {a2a_error, task_not_found, _, _}},
                         ?H:call(S, get_task, #{<<"id">> => <<"nope">>})),
            ?assertMatch({error, {a2a_error, invalid_params, _, _}},
                         ?H:call(S, get_task, #{}))
        end},
        {"CancelTask：终态不可取消", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"hi">>),
            ?assertMatch({error, {a2a_error, task_not_cancelable, _, _}},
                         ?H:call(S, cancel_task, #{<<"id">> => maps:get(<<"id">>, T)}))
        end},
        {"CancelTask：杀掉执行器并置 CANCELED", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"block">>,
                #{<<"configuration">> => #{<<"returnImmediately">> => true}}),
            Id = maps:get(<<"id">>, T),
            {ok, C} = ?H:call(S, cancel_task, #{<<"id">> => Id}),
            ?assertEqual(<<"TASK_STATE_CANCELED">>, state(C))
        end}
    ]).

list_tasks_test_() ->
    with_server(#{}, [
        {"ListTasks：过滤、分页、artifacts 开关", fun(S) ->
            Ctx = <<"list-ctx">>,
            [begin
                 M = (msg(<<"hi">>))#{<<"contextId">> => Ctx},
                 {ok, _} = ?H:call(S, send_message, #{<<"message">> => M})
             end || _ <- lists:seq(1, 5)],
            {ok, _} = send(S, <<"ask">>),
            {ok, P1} = ?H:call(S, list_tasks, #{<<"contextId">> => Ctx, <<"pageSize">> => 2}),
            ?assertEqual(5, maps:get(<<"totalSize">>, P1)),
            ?assertEqual(2, length(maps:get(<<"tasks">>, P1))),
            Next = maps:get(<<"nextPageToken">>, P1),
            ?assertNotEqual(<<>>, Next),
            [?assertNot(maps:is_key(<<"artifacts">>, T)) || T <- maps:get(<<"tasks">>, P1)],
            {ok, P2} = ?H:call(S, list_tasks, #{<<"contextId">> => Ctx, <<"pageSize">> => 2,
                                                <<"pageToken">> => Next}),
            {ok, P3} = ?H:call(S, list_tasks, #{<<"contextId">> => Ctx, <<"pageSize">> => 2,
                                                <<"pageToken">> => maps:get(<<"nextPageToken">>, P2)}),
            ?assertEqual(<<>>, maps:get(<<"nextPageToken">>, P3)),
            Ids = [maps:get(<<"id">>, T) || P <- [P1, P2, P3], T <- maps:get(<<"tasks">>, P)],
            ?assertEqual(5, length(lists:usort(Ids))),
            {ok, Inp} = ?H:call(S, list_tasks, #{<<"status">> => <<"TASK_STATE_INPUT_REQUIRED">>}),
            ?assertEqual(1, maps:get(<<"totalSize">>, Inp)),
            {ok, WithArts} = ?H:call(S, list_tasks, #{<<"contextId">> => Ctx,
                                                     <<"includeArtifacts">> => true}),
            [?assert(maps:is_key(<<"artifacts">>, T)) || T <- maps:get(<<"tasks">>, WithArts)]
        end},
        {"ListTasks 参数校验", fun(S) ->
            [?assertMatch({error, {a2a_error, invalid_params, _, _}}, ?H:call(S, list_tasks, P))
             || P <- [#{<<"pageSize">> => 0}, #{<<"pageSize">> => 101},
                      #{<<"status">> => <<"done">>}, #{<<"pageToken">> => <<"garbage!">>},
                      #{<<"statusTimestampAfter">> => <<"yesterday">>}]]
        end},
        {"statusTimestampAfter 过滤", fun(S) ->
            Future = beamai_a2a_types:timestamp_to_iso8601(beamai_a2a_types:now_ms() + 60000),
            {ok, R} = ?H:call(S, list_tasks, #{<<"statusTimestampAfter">> => Future}),
            ?assertEqual(0, maps:get(<<"totalSize">>, R))
        end}
    ]).

%%====================================================================
%% 隔离
%%====================================================================

isolation_test_() ->
    with_server(#{}, [
        {"不同 owner / tenant 互相看不到任务", fun(S) ->
            Alice = #{owner => <<"key:alice">>, authenticated => true, extensions => []},
            Bob = #{owner => <<"key:bob">>, authenticated => true, extensions => []},
            {ok, #{<<"task">> := T}} = ?H:handle(S, send_message, #{<<"message">> => msg(<<"hi">>)}, Alice),
            Id = maps:get(<<"id">>, T),
            ?assertMatch({ok, _}, ?H:handle(S, get_task, #{<<"id">> => Id}, Alice)),
            ?assertMatch({error, {a2a_error, task_not_found, _, _}},
                         ?H:handle(S, get_task, #{<<"id">> => Id}, Bob)),
            ?assertMatch({error, {a2a_error, task_not_found, _, _}},
                         ?H:handle(S, cancel_task, #{<<"id">> => Id}, Bob)),
            {ok, #{<<"totalSize">> := 0}} = ?H:handle(S, list_tasks, #{}, Bob),
            %% 同一 owner 换 tenant 也看不到
            ?assertMatch({error, {a2a_error, task_not_found, _, _}},
                         ?H:handle(S, get_task, #{<<"id">> => Id, <<"tenant">> => <<"t2">>}, Alice))
        end}
    ]).

%%====================================================================
%% 流式
%%====================================================================

stream_test_() ->
    with_server(#{}, [
        {"SendStreamingMessage：Task 起头，状态 / 产物分块，终态关流", fun(S) ->
            {stream, St} = ?H:call(S, send_streaming_message, #{<<"message">> => msg(<<"stream">>)}),
            Events = drain(St),
            [First | Rest] = Events,
            %% 临时任务在执行器发出第一条带消息的状态时提交：首事件是提交时的 Task 快照
            ?assertMatch(#{<<"task">> := #{<<"status">> := #{<<"state">> := <<"TASK_STATE_WORKING">>}}}, First),
            Kinds = [hd(maps:keys(E)) || E <- Rest],
            ?assertEqual([<<"statusUpdate">>, <<"artifactUpdate">>,
                          <<"artifactUpdate">>, <<"statusUpdate">>], Kinds),
            #{<<"artifactUpdate">> := A2} = lists:nth(3, Rest),
            ?assertEqual(true, maps:get(<<"append">>, A2)),
            ?assertEqual(true, maps:get(<<"lastChunk">>, A2)),
            #{<<"statusUpdate">> := Last} = lists:last(Rest),
            ?assertEqual(<<"TASK_STATE_COMPLETED">>, state(Last)),
            %% 合并后的产物
            Id = maps:get(<<"id">>, maps:get(<<"task">>, First)),
            {ok, T} = ?H:call(S, get_task, #{<<"id">> => Id}),
            [Art] = maps:get(<<"artifacts">>, T),
            ?assertEqual([<<"part-1">>, <<"part-2">>],
                         [P || #{<<"text">> := P} <- maps:get(<<"parts">>, Art)])
        end},
        {"流式在中断态关流", fun(S) ->
            {stream, St} = ?H:call(S, send_streaming_message, #{<<"message">> => msg(<<"ask">>)}),
            #{<<"statusUpdate">> := Last} = lists:last(drain(St)),
            ?assertEqual(<<"TASK_STATE_INPUT_REQUIRED">>, state(Last))
        end},
        {"SubscribeToTask：首事件是当前 Task，终态关流；终态任务不可订阅", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"block">>,
                #{<<"configuration">> => #{<<"returnImmediately">> => true}}),
            Id = maps:get(<<"id">>, T),
            {stream, St} = ?H:call(S, subscribe_to_task, #{<<"id">> => Id}),
            {event, #{<<"task">> := Cur}, St1} = ?H:stream_next(St, 1000),
            ?assertEqual(Id, maps:get(<<"id">>, Cur)),
            {ok, _} = ?H:call(S, cancel_task, #{<<"id">> => Id}),
            {event, #{<<"statusUpdate">> := Ev}, St2} = ?H:stream_next(St1, 1000),
            ?assertEqual(<<"TASK_STATE_CANCELED">>, state(Ev)),
            ?assertEqual(done, ?H:stream_next(St2, 1000)),
            ?assertMatch({error, {a2a_error, unsupported_operation, _, _}},
                         ?H:call(S, subscribe_to_task, #{<<"id">> => Id}))
        end}
    ]).

streaming_disabled_test_() ->
    with_server(#{streaming => false, push_notifications => false}, [
        {"能力关闭时流式 / 推送报规范错误", fun(S) ->
            ?assertMatch({error, {a2a_error, unsupported_operation, _, _}},
                         ?H:call(S, send_streaming_message, #{<<"message">> => msg(<<"x">>)})),
            {ok, #{<<"task">> := T}} = send(S, <<"hi">>),
            ?assertMatch({error, {a2a_error, push_notification_not_supported, _, _}},
                         ?H:call(S, create_push_config,
                                 #{<<"taskId">> => maps:get(<<"id">>, T), <<"url">> => <<"http://x/">>})),
            ?assertMatch({error, {a2a_error, unsupported_operation, _, _}},
                         ?H:call(S, get_extended_agent_card, #{}))
        end}
    ]).

%%====================================================================
%% 推送配置 / 扩展名片
%%====================================================================

push_config_test_() ->
    with_server(#{max_push_configs => 2}, [
        {"推送配置 CRUD、credentials 打码、上限", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"ask">>),
            Id = maps:get(<<"id">>, T),
            Cfg = #{<<"taskId">> => Id, <<"url">> => <<"http://127.0.0.1:1/hook">>,
                    <<"authentication">> => #{<<"scheme">> => <<"Bearer">>, <<"credentials">> => <<"s3">>}},
            {ok, C1} = ?H:call(S, create_push_config, Cfg),
            ?assertEqual(<<"***">>, maps:get(<<"credentials">>, maps:get(<<"authentication">>, C1))),
            Cid = maps:get(<<"id">>, C1),
            {ok, G} = ?H:call(S, get_push_config, #{<<"taskId">> => Id, <<"id">> => Cid}),
            ?assertEqual(Cid, maps:get(<<"id">>, G)),
            {ok, _} = ?H:call(S, create_push_config, Cfg#{<<"id">> => <<"second">>}),
            ?assertMatch({error, {a2a_error, invalid_params, _, _}},
                         ?H:call(S, create_push_config, Cfg#{<<"id">> => <<"third">>})),
            {ok, #{<<"configs">> := L}} = ?H:call(S, list_push_configs, #{<<"taskId">> => Id}),
            ?assertEqual(2, length(L)),
            {ok, #{}} = ?H:call(S, delete_push_config, #{<<"taskId">> => Id, <<"id">> => Cid}),
            {ok, #{}} = ?H:call(S, delete_push_config, #{<<"taskId">> => Id, <<"id">> => Cid}),
            ?assertMatch({error, {a2a_error, task_not_found, _, _}},
                         ?H:call(S, get_push_config, #{<<"taskId">> => Id, <<"id">> => Cid}))
        end}
    ]).

ssrf_test_() ->
    with_server(#{allow_private_webhooks => false}, [
        {"缺省拒绝私网 webhook", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"ask">>),
            [?assertMatch({error, {a2a_error, invalid_params, _, _}},
                          ?H:call(S, create_push_config,
                                  #{<<"taskId">> => maps:get(<<"id">>, T), <<"url">> => U}))
             || U <- [<<"http://127.0.0.1/h">>, <<"http://localhost/h">>, <<"http://10.1.2.3/h">>,
                      <<"http://[::1]/h">>, <<"ftp://example.com/h">>]]
        end}
    ]).

extended_card_test_() ->
    with_server(#{extended_card => #{description => <<"secret details">>}}, [
        {"扩展名片：要求认证，返回覆盖后的名片", fun(S) ->
            ?assertMatch({error, {a2a_error, unauthenticated, _, _}},
                         ?H:call(S, get_extended_agent_card, #{})),
            {ok, Card} = ?H:handle(S, get_extended_agent_card, #{},
                                   #{owner => <<"key:x">>, authenticated => true}),
            ?assertEqual(<<"secret details">>, maps:get(<<"description">>, Card)),
            {ok, Public} = beamai_a2a_server:get_agent_card(S),
            ?assertEqual(<<"test agent">>, maps:get(<<"description">>, Public)),
            ?assert(beamai_a2a_card:capability(Public, <<"extendedAgentCard">>))
        end}
    ]).

%%====================================================================
%% 只回 Message
%%====================================================================

message_only_test_() ->
    with_server(#{}, [
        {"执行器只回 Message：结果是 message，不留任务", fun(S) ->
            {ok, #{<<"message">> := M}} = send(S, <<"msg">>),
            ?assertEqual(<<"quick answer">>, beamai_a2a_convert:message_text(M)),
            ?assertEqual(<<"ROLE_AGENT">>, maps:get(<<"role">>, M)),
            ?assert(is_binary(maps:get(<<"contextId">>, M))),
            ?assertNot(maps:is_key(<<"taskId">>, M)),
            ?assertMatch({ok, #{<<"totalSize">> := 0}}, ?H:call(S, list_tasks, #{}))
        end},
        {"流式只回 Message：单个 message 事件后关流", fun(S) ->
            {stream, St} = ?H:call(S, send_streaming_message, #{<<"message">> => msg(<<"msg">>)}),
            ?assertMatch([#{<<"message">> := _}], drain(St))
        end},
        {"先发了带消息的状态再回 Message：任务已提交，以该消息完成", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"emit-then-msg">>),
            ?assertEqual(<<"TASK_STATE_COMPLETED">>, state(T)),
            StatusMsg = maps:get(<<"message">>, maps:get(<<"status">>, T)),
            ?assertEqual(<<"done thinking">>, beamai_a2a_convert:message_text(StatusMsg))
        end},
        {"returnImmediately 下任务一开始就提交，回 Message 退化为完成", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"msg">>,
                #{<<"configuration">> => #{<<"returnImmediately">> => true}}),
            Id = maps:get(<<"id">>, T),
            wait_until(fun() ->
                {ok, G} = ?H:call(S, get_task, #{<<"id">> => Id}),
                state(G) =:= <<"TASK_STATE_COMPLETED">>
            end)
        end}
    ]).

message_timeout_test_() ->
    with_server(#{blocking_timeout => 100}, [
        {"阻塞等待超时：临时任务被提交并返回；之后再回的 Message 让任务完成", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"slow-msg">>),
            ?assertEqual(<<"TASK_STATE_WORKING">>, state(T)),
            Id = maps:get(<<"id">>, T),
            wait_until(fun() ->
                {ok, G} = ?H:call(S, get_task, #{<<"id">> => Id}),
                state(G) =:= <<"TASK_STATE_COMPLETED">>
            end)
        end},
        {"执行器什么也没说就结束：任务被提交，等到超时返回 WORKING", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"silent">>),
            ?assertEqual(<<"TASK_STATE_WORKING">>, state(T))
        end}
    ]).

%%====================================================================
%% 存储与重建
%%====================================================================

persistence_test_() ->
    with_server(#{task_retention => 0, task_idle_timeout => 50}, [
        {"任务进程退休后仍可查询（读存储）", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"hi">>),
            Id = maps:get(<<"id">>, T),
            wait_until(fun() -> beamai_a2a_server:live_pid(S, Id) =:= error end),
            {ok, G} = ?H:call(S, get_task, #{<<"id">> => Id}),
            ?assertEqual(<<"TASK_STATE_COMPLETED">>, state(G)),
            ?assertEqual(maps:get(<<"artifacts">>, T), maps:get(<<"artifacts">>, G)),
            {ok, #{<<"totalSize">> := 1}} = ?H:call(S, list_tasks, #{<<"contextId">> => maps:get(<<"contextId">>, T)}),
            ?assertMatch({error, {a2a_error, task_not_cancelable, _, _}},
                         ?H:call(S, cancel_task, #{<<"id">> => Id}))
        end},
        {"中断态任务空闲退休后，续接时从存储重建", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"ask">>),
            Id = maps:get(<<"id">>, T),
            wait_until(fun() -> beamai_a2a_server:live_pid(S, Id) =:= error end),
            M = (msg(<<"Ada">>))#{<<"taskId">> => Id},
            {ok, #{<<"task">> := T2}} = ?H:call(S, send_message, #{<<"message">> => M}),
            ?assertEqual(<<"TASK_STATE_COMPLETED">>, state(T2)),
            ?assertEqual(3, length(maps:get(<<"history">>, T2)))
        end},
        {"推送配置存在存储里，进程退休后仍可读", fun(S) ->
            {ok, #{<<"task">> := T}} = send(S, <<"ask">>),
            Id = maps:get(<<"id">>, T),
            {ok, _} = ?H:call(S, create_push_config,
                              #{<<"taskId">> => Id, <<"url">> => <<"http://127.0.0.1:1/h">>, <<"id">> => <<"p1">>}),
            wait_until(fun() -> beamai_a2a_server:live_pid(S, Id) =:= error end),
            ?assertMatch({ok, #{<<"id">> := <<"p1">>}},
                         ?H:call(S, get_push_config, #{<<"taskId">> => Id, <<"id">> => <<"p1">>}))
        end},
        {"孤儿任务（记录停在 WORKING、进程不在）读取时置 FAILED", fun(S) ->
            Store = maps:get(store, beamai_a2a_server:config(S)),
            Now = beamai_a2a_types:now_ms(),
            ok = beamai_a2a_store:put_task(Store, #{
                id => <<"task_orphan">>, context_id => <<"c">>, owner => <<"anonymous">>,
                tenant => undefined, state => working, status_message => undefined,
                status_timestamp => Now, history => [], artifacts => [], metadata => #{},
                created_at => Now, updated_at => Now}),
            {ok, G} = ?H:call(S, get_task, #{<<"id">> => <<"task_orphan">>}),
            ?assertEqual(<<"TASK_STATE_FAILED">>, state(G))
        end}
    ]).

%%====================================================================
%% 工具
%%====================================================================

wait_until(F) -> wait_until(F, 100).
wait_until(_F, 0) -> error(condition_never_met);
wait_until(F, N) ->
    case F() of
        true -> ok;
        false -> timer:sleep(20), wait_until(F, N - 1)
    end.

drain(St) ->
    case ?H:stream_next(St, 2000) of
        {event, E, St1} -> [E | drain(St1)];
        done -> [];
        {timeout, _} -> error(stream_timeout)
    end.
