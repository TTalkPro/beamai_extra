%%%-------------------------------------------------------------------
%%% @doc 测试桩：脚本化的假 LLM。
%%%
%%% beamai_chat_client 的最内层用 `maps:get(module, LlmConfig)' 决定调谁；把 module
%%% 设成本模块，`script' 设成 `fun(Messages, Opts) -> {ok, Resp} | {error, R}'。
%%% @end
%%%-------------------------------------------------------------------
-module(policy_test_llm).

-export([config/1, chat/3, chat_client/2, chat_client/3, agent/2, agent/3,
         tool_call/3, tool_resp/1, text_resp/1, counter/0, bump/1, count/1,
         scripted/1]).

config(Script) ->
    #{module => ?MODULE, provider => mock, model => <<"m">>, script => Script}.

chat(#{script := Script}, Messages, Opts) ->
    Script(Messages, Opts).

chat_client(Filters, Script) -> chat_client(Filters, Script, []).

chat_client(Filters, Script, Tools) ->
    CC0 = beamai_chat_client:new(#{}, Filters),
    CC1 = beamai_chat_client:add_tools(CC0, Tools),
    beamai_chat_client:add_chat_model(CC1, config(Script)).

agent(CC, Extra) -> agent(CC, Extra, #{}).

agent(CC, Extra, More) ->
    {ok, A} = beamai_agent:new(maps:merge(maps:merge(#{chat_client => CC, memory => false},
                                                     Extra), More)),
    A.

tool_call(Id, Name, Args) ->
    #{id => Id, type => <<"function">>,
      function => #{name => Name, arguments => iolist_to_binary(json:encode(Args))}}.

tool_resp(Calls) ->
    {ok, #{content => null, tool_calls => Calls, finish_reason => <<"tool_calls">>}}.

text_resp(Text) ->
    {ok, #{content => Text, tool_calls => [], finish_reason => <<"stop">>}}.

counter() -> counters:new(1, []).
bump(C) -> counters:add(C, 1, 1), counters:get(C, 1).
count(C) -> counters:get(C, 1).

%% 按调用次序依次回放 Responses（列表用完后重复最后一个）；同时把每次收到的消息发给测试进程
scripted(Responses) ->
    Self = self(),
    C = counter(),
    fun(Msgs, _Opts) ->
        N = bump(C),
        Self ! {llm_request, N, Msgs},
        R = case N =< length(Responses) of
                true -> lists:nth(N, Responses);
                false -> lists:last(Responses)
            end,
        case R of
            F when is_function(F, 1) -> F(Msgs);
            _ -> R
        end
    end.
