%%%-------------------------------------------------------------------
%%% @doc 缺省执行器的 HITL：暂停按任务存进 pause_store，同一任务回话续跑
%%%
%%% 跨进程的用例里，两个「进程」各自新建 chat client / agent 配置 / 执行器 /
%%% DETS 存储进程，只共享磁盘上的那个 DETS 文件 —— 第一个跑到暂停后把存储停掉，
%%% 第二个换个注册名重新打开同一个文件接着跑。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_pause_tests).

-include_lib("eunit/include/eunit.hrl").

-define(H, beamai_a2a_handler).

%% 用例经 fun ?MODULE:F/0 进超时包装，需要导出
-export([approval_resumes_in_another_process/0,
         rejection_resumes_in_another_process/0,
         data_part_decision_with_args/0,
         confirmation_resumes_with_per_call_decisions/0,
         confirmation_text_approve_applies_to_all/0,
         env_retry_resumes_in_another_process/0,
         env_retry_proceed_hands_error_to_model/0,
         missing_pause_runs_message_as_new_input/0,
         claimed_pause_is_an_error/0,
         no_store_keeps_stateless_behaviour/0,
         server_round_trip/0]).

%%====================================================================
%% 被测 agent
%%====================================================================

%% 模型：看到本轮的工具结果 ⇒ 收尾（复述结果）；否则按用户的话调对应工具
mock_llm() ->
    meck:new(beamai_chat_model, [passthrough]),
    meck:expect(beamai_chat_model, chat,
        fun(_Config, Messages, _Opts) ->
            case tool_results(Messages) of
                [_ | _] = Results ->
                    {ok, beamai_chat_response:new(
                           #{content => iolist_to_binary(
                                          [<<"result: ">>, lists:join(<<" | ">>, Results)]),
                             finish_reason => <<"stop">>})};
                [] ->
                    respond_to(last_user_text(Messages))
            end
        end).

respond_to(Text) ->
    Calls = case Text of
        <<"delete", _/binary>> -> [tc(<<"d1">>, <<"delete_files">>, <<"{\"path\":\"/tmp/x\"}">>)];
        <<"fetch", _/binary>> -> [tc(<<"f1">>, <<"fetch_data">>, <<"{}">>)];
        <<"batch", _/binary>> -> [tc(<<"c1">>, <<"rm">>, <<"{\"path\":\"a\"}">>),
                                  tc(<<"c2">>, <<"rm">>, <<"{\"path\":\"b\"}">>)];
        _ -> []
    end,
    case Calls of
        [] ->
            {ok, beamai_chat_response:new(#{content => <<"echo: ", Text/binary>>,
                                            finish_reason => <<"stop">>})};
        _ ->
            {ok, beamai_chat_response:new(#{content => null, tool_calls => Calls,
                                            finish_reason => <<"tool_calls">>})}
    end.

tc(Id, Name, Args) ->
    #{id => Id, type => <<"function">>, function => #{name => Name, arguments => Args}}.

%% 最后一条用户消息之后的工具结果
tool_results(Messages) ->
    After = lists:takewhile(fun(M) -> role(M) =/= user end, lists:reverse(Messages)),
    [content(M) || M <- lists:reverse(After), role(M) =:= tool].

last_user_text(Messages) ->
    case [content(M) || M <- lists:reverse(Messages), role(M) =:= user] of
        [Text | _] -> Text;
        [] -> <<>>
    end.

role(M) ->
    case maps:get(role, M, maps:get(<<"role">>, M, undefined)) of
        R when is_binary(R) -> binary_to_atom(R, utf8);
        R -> R
    end.

content(M) ->
    case maps:get(content, M, maps:get(<<"content">>, M, <<>>)) of
        C when is_binary(C) -> C;
        C -> iolist_to_binary(io_lib:format("~p", [C]))
    end.

%% 一个「进程」的 agent 配置：全部新建（闭包里的计数器也是这个进程自己的）
agent_config(Kind, Counter) ->
    K0 = beamai_chat_client:add_chat_model(beamai_chat_client:new(),
                                           beamai_chat_model:create(mock, #{})),
    agent_config(Kind, Counter, K0).

agent_config(approval, Counter, K0) ->
    K = beamai_chat_client:add_tool(K0, #{
            name => <<"delete_files">>, parameters => #{},
            handler => fun(Args, _C) ->
                           counters:add(Counter, 1, 1),
                           {ok, <<"deleted ", (maps:get(<<"path">>, Args, <<"?">>))/binary>>}
                       end}),
    #{chat_client => K, memory => false,
      interrupt_tools => [#{name => <<"delete_files">>, description => <<"needs approval">>,
                            parameters => #{}}]};
agent_config(confirmation, Counter, K0) ->
    K = beamai_chat_client:add_tool(K0, #{
            name => <<"rm">>, parameters => #{}, requires_confirmation => true,
            handler => fun(Args, _C) ->
                           counters:add(Counter, 1, 1),
                           {ok, <<"removed ", (maps:get(<<"path">>, Args, <<"?">>))/binary>>}
                       end}),
    #{chat_client => K, memory => false};
agent_config({env, EnvOk}, Counter, K0) ->
    K = beamai_chat_client:add_tool(K0, #{
            name => <<"fetch_data">>, parameters => #{},
            handler => fun(_Args, _C) ->
                           counters:add(Counter, 1, 1),
                           case EnvOk of
                               true -> {ok, <<"data ok">>};
                               false -> error(#{error_class => environment,
                                                message => <<"credentials expired">>})
                           end
                       end}),
    #{chat_client => K, memory => false, on_env_error => pause}.

%%====================================================================
%% 「进程」
%%====================================================================

dets_file() ->
    File = filename:join("/tmp", "beamai_a2a_pause_" ++
                         integer_to_list(erlang:unique_integer([positive])) ++ ".dets"),
    _ = file:delete(File),
    File.

%% 起一个「进程」：新的 DETS 存储进程（新注册名，同一个文件）+ 新的执行器
start_process(Kind, File) ->
    Name = list_to_atom("beamai_a2a_pause_t" ++
                        integer_to_list(erlang:unique_integer([positive]))),
    {ok, Pid} = beamai_pause_store_dets:start_link(Name, #{file => File}),
    unlink(Pid),
    Counter = counters:new(1, []),
    Store = beamai_pause_store_dets:handle(Name),
    Exec = beamai_a2a_executor:default_executor(agent_config(Kind, Counter),
                                                #{pause_store => Store}),
    #{name => Name, store => Store, exec => Exec, counter => Counter}.

stop_process(#{name := Name}) ->
    ok = beamai_pause_store_dets:stop(Name).

send(#{exec := Exec}, TaskId, Message) ->
    Exec(#{task_id => TaskId, context_id => <<"ctx-1">>, message => Message}).

text(T) -> beamai_a2a_convert:text_message(user, T).

data(D) -> beamai_a2a_convert:new_message(user, [beamai_a2a_convert:data_part(D)]).

executed(#{counter := C}) -> counters:get(C, 1).

pause_of(#{store := Store}, TaskId) ->
    beamai_pause_store:pause_load(Store, beamai_a2a_pause:key(TaskId)).

%% 进程 1 跑到暂停后退出，返回 {暂停说明, 进程 2}
pause_across_restart(Kind1, Kind2, File, TaskId, Message) ->
    P1 = start_process(Kind1, File),
    Paused = send(P1, TaskId, Message),
    ok = stop_process(P1),
    {Paused, start_process(Kind2, File)}.

with_mock(Fun) ->
    mock_llm(),
    File = dets_file(),
    try
        Fun(File)
    after
        meck:unload(beamai_chat_model),
        _ = file:delete(File)
    end.

%====================================================================
% 用例清单（机器负载高时 meck 编译慢，统一放宽超时）
%====================================================================

pause_test_() ->
    [{timeout, 120, {atom_to_list(F), fun ?MODULE:F/0}} || F <- [
        approval_resumes_in_another_process,
        rejection_resumes_in_another_process,
        data_part_decision_with_args,
        confirmation_resumes_with_per_call_decisions,
        confirmation_text_approve_applies_to_all,
        env_retry_resumes_in_another_process,
        env_retry_proceed_hands_error_to_model,
        missing_pause_runs_message_as_new_input,
        claimed_pause_is_an_error,
        no_store_keeps_stateless_behaviour,
        server_round_trip]].

%%====================================================================
%% 用例：跨进程续跑
%%====================================================================

approval_resumes_in_another_process() ->
    with_mock(fun(File) ->
        {Paused, P2} = pause_across_restart(approval, approval, File, <<"t-approve">>,
                                            text(<<"delete temp files">>)),
        try
            {input_required, [TextPart, DataPart]} = Paused,
            ?assertMatch({_, _}, binary:match(maps:get(<<"text">>, TextPart), <<"delete_files">>)),
            ?assertMatch(#{<<"interruptType">> := <<"tool_request">>,
                           <<"pendingToolCalls">> := [#{<<"id">> := <<"d1">>,
                                                        <<"name">> := <<"delete_files">>}]},
                         maps:get(<<"data">>, DataPart)),
            ?assertMatch({ok, _}, pause_of(P2, <<"t-approve">>)),
            %% 新进程里回 approve：执行挂起的工具并收尾
            ?assertEqual({ok, <<"result: deleted /tmp/x">>},
                         send(P2, <<"t-approve">>, text(<<"approve">>))),
            ?assertEqual(1, executed(P2)),
            %% 续跑完成后快照清掉
            ?assertEqual(none, pause_of(P2, <<"t-approve">>))
        after
            stop_process(P2)
        end
    end).

rejection_resumes_in_another_process() ->
    with_mock(fun(File) ->
        {{input_required, _}, P2} =
            pause_across_restart(approval, approval, File, <<"t-reject">>,
                                 text(<<"delete temp files">>)),
        try
            {ok, Content} = send(P2, <<"t-reject">>, text(<<"no, keep them">>)),
            ?assertEqual(0, executed(P2)),
            %% 模型拿到的是拒绝结果，非关键词的回话整段当理由
            ?assertMatch({_, _}, binary:match(Content, <<"no, keep them">>)),
            ?assertEqual(none, pause_of(P2, <<"t-reject">>))
        after
            stop_process(P2)
        end
    end).

data_part_decision_with_args() ->
    with_mock(fun(File) ->
        {{input_required, _}, P2} =
            pause_across_restart(approval, approval, File, <<"t-args">>,
                                 text(<<"delete temp files">>)),
        try
            ?assertEqual({ok, <<"result: deleted /tmp/y">>},
                         send(P2, <<"t-args">>,
                              data(#{<<"approve">> => true,
                                     <<"args">> => #{<<"path">> => <<"/tmp/y">>}}))),
            ?assertEqual(1, executed(P2))
        after
            stop_process(P2)
        end
    end).

confirmation_resumes_with_per_call_decisions() ->
    with_mock(fun(File) ->
        {Paused, P2} = pause_across_restart(confirmation, confirmation, File, <<"t-confirm">>,
                                            text(<<"batch remove">>)),
        try
            {input_required, [_Text, DataPart]} = Paused,
            #{<<"interruptType">> := <<"confirmation">>, <<"pendingToolCalls">> := Calls} =
                maps:get(<<"data">>, DataPart),
            ?assertEqual([<<"c1">>, <<"c2">>], [maps:get(<<"id">>, C) || C <- Calls]),
            {ok, Content} = send(P2, <<"t-confirm">>,
                                 data(#{<<"decisions">> =>
                                            #{<<"c1">> => true,
                                              <<"c2">> => #{<<"approve">> => false,
                                                            <<"reason">> => <<"keep b">>}}})),
            ?assertEqual(1, executed(P2)),
            ?assertMatch({_, _}, binary:match(Content, <<"removed a">>)),
            ?assertMatch({_, _}, binary:match(Content, <<"keep b">>)),
            ?assertEqual(nomatch, binary:match(Content, <<"removed b">>))
        after
            stop_process(P2)
        end
    end).

confirmation_text_approve_applies_to_all() ->
    with_mock(fun(File) ->
        {{input_required, _}, P2} =
            pause_across_restart(confirmation, confirmation, File, <<"t-confirm-all">>,
                                 text(<<"batch remove">>)),
        try
            ?assertEqual({ok, <<"result: removed a | removed b">>},
                         send(P2, <<"t-confirm-all">>, text(<<"同意"/utf8>>))),
            ?assertEqual(2, executed(P2))
        after
            stop_process(P2)
        end
    end).

env_retry_resumes_in_another_process() ->
    with_mock(fun(File) ->
        {Paused, P2} = pause_across_restart({env, false}, {env, true}, File, <<"t-env">>,
                                            text(<<"fetch it">>)),
        try
            {input_required, [_Text, DataPart]} = Paused,
            ?assertMatch(#{<<"interruptType">> := <<"env_retry">>},
                         maps:get(<<"data">>, DataPart)),
            %% 环境修好后在新进程里回 approve ⇒ 重跑失败的调用
            ?assertEqual({ok, <<"result: data ok">>},
                         send(P2, <<"t-env">>, text(<<"approve">>))),
            ?assertEqual(1, executed(P2))
        after
            stop_process(P2)
        end
    end).

env_retry_proceed_hands_error_to_model() ->
    with_mock(fun(File) ->
        {{input_required, _}, P2} =
            pause_across_restart({env, false}, {env, true}, File, <<"t-env-skip">>,
                                 text(<<"fetch it">>)),
        try
            {ok, Content} = send(P2, <<"t-env-skip">>, text(<<"skip it">>)),
            ?assertEqual(0, executed(P2)),
            ?assertMatch({_, _}, binary:match(Content, <<"credentials expired">>))
        after
            stop_process(P2)
        end
    end).

%% 没有暂停快照（从没停过 / 已续跑完 / 存储丢了）：回话当新输入跑，不报错
missing_pause_runs_message_as_new_input() ->
    with_mock(fun(File) ->
        P = start_process(approval, File),
        try
            ?assertEqual({ok, <<"echo: approve">>}, send(P, <<"t-none">>, text(<<"approve">>))),
            ?assertEqual(0, executed(P))
        after
            stop_process(P)
        end
    end).

%% 快照已被另一次回话认领走（看得见、认领不到）：如实报错，工具不执行
claimed_pause_is_an_error() ->
    with_mock(fun(File) ->
        P = start_process(approval, File),
        try
            {input_required, _} = send(P, <<"t-claimed">>, text(<<"delete temp files">>)),
            meck:new(beamai_agent, [passthrough]),
            meck:expect(beamai_agent, resume,
                        fun(Agent, Decision, Payload) ->
                                %% 另一次回话抢先认领
                                {ok, _} = beamai_pause_store:pause_take(
                                            maps:get(store, P),
                                            beamai_a2a_pause:key(<<"t-claimed">>)),
                                meck:passthrough([Agent, Decision, Payload])
                        end),
            try
                ?assertEqual({error, {pause_already_claimed, <<"t-claimed">>}},
                             send(P, <<"t-claimed">>, text(<<"approve">>)))
            after
                meck:unload(beamai_agent)
            end,
            ?assertEqual(0, executed(P))
        after
            stop_process(P)
        end
    end).

%% `pause_store => none'：老行为（无状态，中断即 FAILED）
no_store_keeps_stateless_behaviour() ->
    with_mock(fun(_File) ->
        Exec = beamai_a2a_executor:default_executor(agent_config(approval, counters:new(1, [])),
                                                    #{pause_store => none}),
        ?assertEqual({error, {agent_interrupted, tool_request}},
                     Exec(#{task_id => <<"t-x">>, context_id => <<"c">>,
                            message => text(<<"delete temp files">>)}))
    end).

%%====================================================================
%% 用例：决策解析
%%====================================================================

decision_parsing_test_() ->
    D = fun beamai_a2a_pause:decision/1,
    [?_assertEqual(#{action => approve}, D(text(<<"  Approve ">>))),
     ?_assertEqual(#{action => approve}, D(text(<<"批准"/utf8>>))),
     ?_assertEqual(#{action => reject}, D(text(<<"reject">>))),
     ?_assertEqual(#{action => reject, reason => <<"not now">>}, D(text(<<"not now">>))),
     ?_assertEqual(#{action => reject, reason => <<"why">>},
                   D(data(#{<<"approve">> => false, <<"reason">> => <<"why">>}))),
     ?_assertEqual(#{action => reply, text => <<"Alice">>},
                   D(data(#{<<"decision">> => <<"reply">>, <<"reply">> => <<"Alice">>}))),
     ?_assertEqual(#{action => reject, calls => #{<<"c1">> => #{action => approve},
                                                  <<"c2">> => #{action => reject}}},
                   D(data(#{<<"decisions">> => #{<<"c1">> => <<"approved">>,
                                                 <<"c2">> => false}})))].

%%====================================================================
%% 用例：经 A2A 服务端（缺省执行器 + 进程内 ETS 缺省存储）
%%====================================================================

server_round_trip() ->
    mock_llm(),
    Store = ensure_default_store(),
    ensure_push(),
    Counter = counters:new(1, []),
    {ok, S} = beamai_a2a_server:start(#{
                card => #{name => <<"t">>, description => <<"ops agent">>,
                          url => <<"http://localhost/a2a">>},
                agent_config => agent_config(approval, Counter)}),
    try
        {ok, #{<<"task">> := T1}} =
            ?H:call(S, send_message, #{<<"message">> => text(<<"delete temp files">>)}),
        ?assertEqual(<<"TASK_STATE_INPUT_REQUIRED">>, state(T1)),
        #{<<"status">> := #{<<"message">> := #{<<"parts">> := [_, #{<<"data">> := Pending}]}}} = T1,
        ?assertMatch(#{<<"pendingToolCalls">> := [#{<<"id">> := <<"d1">>}]}, Pending),
        TaskId = maps:get(<<"id">>, T1),
        {ok, #{<<"task">> := T2}} =
            ?H:call(S, send_message,
                    #{<<"message">> => (text(<<"approve">>))#{<<"taskId">> => TaskId}}),
        ?assertEqual(<<"TASK_STATE_COMPLETED">>, state(T2)),
        [Art] = maps:get(<<"artifacts">>, T2),
        ?assertEqual(<<"result: deleted /tmp/x">>, beamai_a2a_convert:message_text(Art)),
        ?assertEqual(1, counters:get(Counter, 1))
    after
        beamai_a2a_server:stop(S),
        meck:unload(beamai_chat_model),
        stop_default_store(Store)
    end.

state(#{<<"status">> := #{<<"state">> := St}}) -> St.

ensure_default_store() ->
    Name = beamai_a2a_pause:default_store_name(),
    case whereis(Name) of
        undefined ->
            {ok, Pid} = beamai_pause_store_ets:start_link(Name),
            unlink(Pid),
            {started, Name};
        _ ->
            existing
    end.

stop_default_store({started, Name}) -> beamai_pause_store_ets:stop(Name);
stop_default_store(existing) -> ok.

ensure_push() ->
    case whereis(beamai_a2a_push) of
        undefined ->
            {ok, P} = beamai_a2a_push:start_link(#{retries => 0}),
            unlink(P);
        _ -> ok
    end.
