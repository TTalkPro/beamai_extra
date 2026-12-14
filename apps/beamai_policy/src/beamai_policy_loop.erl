%%%-------------------------------------------------------------------
%%% @doc 几个策略 filter 共用的工具循环小件：调用指纹、一轮新增的调用记录、
%%% 改写某条工具结果、合成「停回合」的 step 响应、临时提醒消息。
%%%
%%% beamai 的工具链（around_tool）回写不了私有状态（工具结果的 context 不穿线），
%%% 也没有 clj-agent 那样的 `:loop/stop'、`:notes' 框架挂点。所以需要跨调用记账、
%%% 要停回合、要给下一次模型调用挂临时提醒的策略，都按同一个办法做：
%%%
%%% - **记账放 around_step**：一轮迭代（该轮 LLM 调用 + 该轮全部工具）结束后，
%%%   从 step 响应的 `tool_calls_made' 里取出本轮新增的调用记录
%%%   （`#{name, args, result, tool_call_id, error => #{class, message}}'）记账，
%%%   状态写进本 filter 的私有上下文（step 链的 FCtx 在一个 turn 内逐轮穿线，
%%%   随暂停快照走，下一 turn 从 init 起算 ⇒ 作用域天然是「一个回合」）；
%%% - **around_tool 只读**：工具链看到的 context 就是该轮的 step context，FCtx 即
%%%   上一轮结束时的账（同一批内的调用读到同一份快照）；
%%% - **停回合 = step 改判 final**：把 `status => continue' 换成 `final'，
%%%   合成一条说明为什么停下的响应（`metadata.stopped_by'）；本轮工具结果已经
%%%   落进消息与记忆，不丢；
%%% - **临时提醒 = around_chat 末尾追加一条 user 消息**：只进这一次请求，
%%%   不进记忆（tool loop 只持久化 assistant 回合与工具结果）。
%%%
%%% ```
%%% FP = beamai_policy_loop:fingerprint(<<"read_file">>, #{<<"path">> => <<"a">>}),
%%% Canon = beamai_policy_loop:canonical(#{b => 1, a => 2}),
%%% Calls = beamai_policy_loop:new_calls(StepReq, StepResp),
%%% Msgs1 = beamai_policy_loop:rewrite_tool_result(Msgs, <<"call_1">>, <<"别再重试"/utf8>>),
%%% Final = beamai_policy_loop:stop_step(StepResp, <<"到此为止"/utf8>>, tool_guard),
%%% Reminder = beamai_policy_loop:reminder_message(<<"换个办法"/utf8>>),
%%% Scope = beamai_policy_loop:scope(Ctx),
%%% Latest = beamai_policy_loop:latest_fctx(StepResp, <<"dead_loop">>, FCtx).
%%% '''
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_policy_loop).

-export([canonical/1, fingerprint/2, new_calls/2, rewrite_tool_result/3,
         stop_step/3, reminder_message/1, scope/1, latest_fctx/3]).

%% @doc 参数规范化文本：map 键（atom 与 binary 一视同仁）递归排序后打印
%% （键序不同、同值的两次调用规范化结果相同）。
-spec canonical(term()) -> binary().
canonical(Term) ->
    unicode:characters_to_binary(io_lib:format("~0tp", [sortify(Term)])).

%% @doc 调用指纹：工具名 + `\0' + 规范化参数。
-spec fingerprint(binary() | atom(), term()) -> binary().
fingerprint(Name, Args) ->
    N = case Name of
            A when is_atom(A) -> atom_to_binary(A, utf8);
            B -> B
        end,
    <<N/binary, 0, (canonical(case Args of undefined -> #{}; _ -> Args end))/binary>>.

%% @doc 本轮 step 新增的工具调用记录（step 响应的 `tool_calls_made' 去掉请求里已有的前缀）。
-spec new_calls(map(), map()) -> [map()].
new_calls(StepReq, StepResp) ->
    Before = length(maps:get(tool_calls_made, StepReq, [])),
    After = maps:get(tool_calls_made, StepResp, []),
    case length(After) > Before of
        true -> lists:nthtail(Before, After);
        false -> []
    end.

%% @doc 把 tool_call_id 对应的那条工具结果消息的内容换掉（找不到原样返回）。
-spec rewrite_tool_result([map()], binary(), binary()) -> [map()].
rewrite_tool_result(Msgs, Id, Content) ->
    [case M of
         #{role := Role, tool_call_id := Id} when Role =:= tool; Role =:= <<"tool">> ->
             M#{content => Content};
         _ ->
             M
     end || M <- Msgs].

%% @doc 把一个 continue 的 step 响应改判为 final（停回合）。
%%
%% 合成的响应 content 为 Note，`metadata' 带 `stopped_by => By' 与 `stop_reason => Note'。
-spec stop_step(map(), binary(), atom()) -> map().
stop_step(StepResp, Note, By) ->
    Response = beamai_chat_response:new(#{
        content => Note,
        finish_reason => complete,
        metadata => #{stopped_by => By, stop_reason => Note}
    }),
    StepResp#{status => final, response => Response,
              messages => maps:get(messages, StepResp, []),
              tool_calls_made => maps:get(tool_calls_made, StepResp, [])}.

%% @doc 临时提醒消息（user 角色、`<system-reminder>' 包装）。
-spec reminder_message(binary()) -> map().
reminder_message(Text) ->
    #{role => user,
      content => <<"<system-reminder>\n", Text/binary, "\n</system-reminder>">>}.

%% @doc 状态作用域：context 的 conversation_id（没有则 `<<>>'，即所有无会话的请求共用一格）。
-spec scope(beamai_context:t() | term()) -> binary().
scope(Ctx) ->
    case catch beamai_context:conversation_id(Ctx) of
        B when is_binary(B) -> B;
        _ -> <<>>
    end.

%% @doc 从 step 响应的 context 里读本 filter 最新的私有状态（内层 chat hook 可能已改过；
%% 读不到用 Default）。
-spec latest_fctx(map(), binary(), map()) -> map().
latest_fctx(#{context := Ctx}, Name, Default) when is_map(Ctx) ->
    beamai_context:filter_state(Ctx, Name, Default);
latest_fctx(_, _Name, Default) ->
    Default.

%%====================================================================
%% 内部
%%====================================================================

sortify(M) when is_map(M) ->
    lists:sort([{key_text(K), sortify(V)} || {K, V} <- maps:to_list(M)]);
sortify(L) when is_list(L) ->
    [sortify(X) || X <- L];
sortify(X) ->
    X.

key_text(K) when is_atom(K) -> atom_to_binary(K, utf8);
key_text(K) -> K.
