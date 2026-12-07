%%%-------------------------------------------------------------------
%%% @doc 缺省执行器（beamai_agent）对中断的处理
%%%
%%% `beamai_agent:run/2` 可能返回 `{interrupt, Info, Agent}`（中断工具、
%%% beamai 2.2.0 的工具确认等）。缺省执行器无状态、续不了跑，应当干净地报
%%% `{error, {agent_interrupted, InterruptType}}`（任务 FAILED），而不是
%%% case_clause 崩掉，也不伪装成 input_required。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_executor_tests).

-include_lib("eunit/include/eunit.hrl").

tc(Id, Name) ->
    #{id => Id, type => <<"function">>,
      function => #{name => Name, arguments => <<"{}">>}}.

%% mock：每次都要调同一个工具（执行器只跑一轮就该停在中断上）
mock_llm(ToolName) ->
    meck:new(beamai_chat_model, [passthrough]),
    meck:expect(beamai_chat_model, chat,
                fun(_Config, _Messages, _Opts) ->
                    {ok, beamai_chat_response:new(
                           #{content => null, tool_calls => [tc(<<"c1">>, ToolName)],
                             finish_reason => <<"tool_calls">>})}
                end).

chat_client(Tools) ->
    K0 = beamai_chat_client:add_chat_model(beamai_chat_client:new(),
                                           beamai_chat_model:create(mock, #{})),
    lists:foldl(fun(T, K) -> beamai_chat_client:add_tool(K, T) end, K0, Tools).

execute(AgentConfig) ->
    Exec = beamai_a2a_executor:default_executor(AgentConfig),
    Msg = beamai_a2a_convert:new_message(user, beamai_a2a_convert:to_parts(<<"go">>)),
    Exec(#{message => Msg}).

interrupt_tool_maps_to_agent_interrupted_test() ->
    mock_llm(<<"ask_human">>),
    try
        Config = #{chat_client => chat_client([]), memory => false,
                   interrupt_tools => [#{name => <<"ask_human">>,
                                         description => <<"ask">>, parameters => #{}}]},
        ?assertEqual({error, {agent_interrupted, tool_request}}, execute(Config))
    after
        meck:unload(beamai_chat_model)
    end.

confirmation_maps_to_agent_interrupted_test() ->
    mock_llm(<<"rm">>),
    try
        Rm = #{name => <<"rm">>, parameters => #{}, requires_confirmation => true,
               handler => fun(_A, _C) -> {ok, <<"REMOVED">>} end},
        Config = #{chat_client => chat_client([Rm]), memory => false},
        ?assertEqual({error, {agent_interrupted, confirmation}}, execute(Config))
    after
        meck:unload(beamai_chat_model)
    end.
