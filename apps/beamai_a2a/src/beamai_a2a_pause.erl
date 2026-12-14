%%%-------------------------------------------------------------------
%%% @doc A2A 任务的 HITL 暂停：快照按任务存进 pause_store，续跑认决策
%%%
%%% 缺省执行器（{@link beamai_a2a_executor:default_executor/2}）靠它把 agent 的
%%% 中断（`interrupt_tools'、`on_tool_call' 返回 interrupt、`requires_confirmation'
%%% 的确认暂停、`on_env_error => pause' 的环境暂停）变成 A2A 的
%%% `TASK_STATE_INPUT_REQUIRED'，客户端带同一个 taskId 回话时接着跑。
%%%
%%% == 按任务存，而不是按会话存 ==
%%%
%%% 上游 `beamai_agent' 按 agent 的 `conversation_id' 存暂停快照，而 A2A 里能对上
%%% 那次暂停的只有 taskId（同一 contextId 下可以有好几个任务）。这里的
%%% {@link task_handle/2} 把任意 pause_store 句柄包一层：agent 存 / 取 / 认领快照时，
%%% 一律改用 key `a2a-task:<taskId>'（{@link key/1}），`conversation_id' 照旧只管
%%% 对话历史。配持久后端（`beamai_pause_store_dets'）时进程重启后也接得上：快照里
%%% 带着暂停时的完整消息序列，续跑不依赖 ChatMemory。
%%%
%%% == 续跑的决策 ==
%%%
%%% {@link decision/1} 从回话里读决定（与 clj-agent 的 a2a 执行器同口径）：
%%%
%%% | 回话 | 决定 |
%%% |---|---|
%%% | data Part `{"approve": true \| false}' | 批准 / 拒绝 |
%%% | data Part `{"decision": "approve" \| "reject" \| "reply"}' | 同名动作 |
%%% | data Part 另带 `"reason"' / `"args"' / `"reply"' | 拒绝理由 / 批准时换参数 / 答复文本 |
%%% | data Part `{"decisions": {"<toolCallId>": true \| false \| {...}}}' | 确认暂停逐个调用的决定 |
%%% | 文本 approve / approved / yes / y / ok / 同意 / 批准 / 可以 | 批准 |
%%% | 其他文本 | 拒绝；不是 reject / no 这类关键词时整段文本当拒绝理由 |
%%%
%%% 三种暂停各自的落法：
%%% - 审批（`phase = approval'）：批准 ⇒ 执行被中断的工具（`args' 换参数）；
%%%   拒绝 ⇒ 「已拒绝执行[：理由]」交给模型；`reply' ⇒ 答复文本即工具结果（ask-user）。
%%% - 确认（`phase = confirmation'，整批停下）：每个待确认调用取 `decisions' 里自己的
%%%   那条，没有的用整体决定，再走 `beamai_agent:confirm/2'。
%%% - 环境（`phase = env_retry'）：批准 ⇒ 重跑失败的调用；其余 ⇒ 原错误交给模型。
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_pause).

-behaviour(beamai_pause_store).

-export([key/1, task_handle/2, default_store/0, default_store_name/0]).
-export([decision/1, pending/1, pause_text/1, pause_content/2]).
-export([pause_save/3, pause_load/2, pause_clear/2, pause_take/2, pause_exists/2]).

-export_type([decision/0, pending/0]).

-define(DEFAULT_STORE, beamai_a2a_pause_store).

%% 任务句柄的 Ref：内层句柄 + 任务 key
-type ref() :: {beamai_pause_store:handle(), binary()}.
-type snapshot() :: beamai_pause_store:snapshot().

%% 续跑决定（{@link decision/1} 的结果，也是自定义 `decision' 回调要返回的形状）
-type decision() :: #{action := approve | reject | reply,
                      reason => binary(),
                      args => map(),
                      text => binary(),
                      calls => #{binary() => decision()}}.

%% 暂停的对外描述：类型 + 待处理的调用（`#{<<"id">>, <<"name">>, <<"arguments">>}'）
-type pending() :: #{interrupt_type := atom(),
                     phase := approval | confirmation | env_retry,
                     calls := [map()]}.

-define(APPROVE_WORDS, [<<"approve">>, <<"approved">>, <<"yes">>, <<"y">>, <<"ok">>,
                        <<"同意"/utf8>>, <<"批准"/utf8>>, <<"可以"/utf8>>]).
-define(REJECT_WORDS, [<<"reject">>, <<"rejected">>, <<"no">>, <<"n">>, <<"deny">>,
                       <<"denied">>, <<"拒绝"/utf8>>, <<"不同意"/utf8>>,
                       <<"不行"/utf8>>, <<"不可以"/utf8>>]).

%%====================================================================
%% 句柄
%%====================================================================

%% @doc pause_store 里这个 A2A 任务的 key（与按 conversation_id 存的快照不撞）
-spec key(binary()) -> binary().
key(TaskId) when is_binary(TaskId) ->
    <<"a2a-task:", TaskId/binary>>.

%% @doc 把 pause_store 句柄包成「只认这个任务」的句柄，交给 agent 的 `pause_store'
%%
%% agent 存 / 取 / 认领快照时传进来的 conversation_id 一律换成 {@link key/1}。
-spec task_handle(beamai_pause_store:handle(), binary()) -> beamai_pause_store:handle().
task_handle({Module, _} = Inner, TaskId) when is_atom(Module), is_binary(TaskId) ->
    {?MODULE, {Inner, key(TaskId)}}.

%% @doc 缺省 pause_store：`beamai_a2a' 应用起的进程内 ETS 存储（应用没起返回 `none'）
%%
%% 进程内意味着节点重启后暂停就没了；要跨重启请给执行器配持久后端。
-spec default_store() -> {ok, beamai_pause_store:handle()} | none.
default_store() ->
    case whereis(?DEFAULT_STORE) of
        undefined -> none;
        _ -> {ok, beamai_pause_store_ets:handle(?DEFAULT_STORE)}
    end.

%% @doc 缺省 pause_store 的注册名（监督树用）
-spec default_store_name() -> atom().
default_store_name() ->
    ?DEFAULT_STORE.

%%====================================================================
%% beamai_pause_store 回调（Ref = {内层句柄, 任务 key}）
%%====================================================================

%% @doc 存快照：忽略 conversation_id，存到任务 key 下
-spec pause_save(ref(), binary(), snapshot()) -> ok.
pause_save({Inner, Key}, _ConvId, Snapshot) ->
    beamai_pause_store:pause_save(Inner, Key, Snapshot).

%% @doc 读任务 key 下的快照
-spec pause_load(ref(), binary()) -> {ok, snapshot()} | none.
pause_load({Inner, Key}, _ConvId) ->
    beamai_pause_store:pause_load(Inner, Key).

%% @doc 清任务 key 下的快照
-spec pause_clear(ref(), binary()) -> ok.
pause_clear({Inner, Key}, _ConvId) ->
    beamai_pause_store:pause_clear(Inner, Key).

%% @doc 认领任务 key 下的快照（内层实现了原子 take 就是原子的）
-spec pause_take(ref(), binary()) -> {ok, snapshot()} | none.
pause_take({Inner, Key}, _ConvId) ->
    beamai_pause_store:pause_take(Inner, Key).

%% @doc 任务 key 下有没有快照
-spec pause_exists(ref(), binary()) -> boolean().
pause_exists({Inner, Key}, _ConvId) ->
    beamai_pause_store:pause_exists(Inner, Key).

%%====================================================================
%% 决策
%%====================================================================

%% @doc 从 A2A 回话（Message）里读续跑决定，口径见模块头
-spec decision(map() | undefined) -> decision().
decision(Message) ->
    Data = data_of(Message),
    Text = beamai_a2a_convert:message_text(Message),
    Top = top_decision(Data, Text),
    case maps:get(<<"decisions">>, Data, undefined) of
        Calls when is_map(Calls), map_size(Calls) > 0 ->
            Top#{calls => maps:map(fun(_Id, V) -> call_decision(V, Top) end, Calls)};
        _ ->
            Top
    end.

%% @private 整体决定：data Part 优先，其次文本
top_decision(Data, Text) ->
    Base = case Data of
        #{<<"approve">> := true} -> #{action => approve};
        #{<<"approve">> := false} -> #{action => reject};
        #{<<"decision">> := Word} when is_binary(Word) -> #{action => word_action(Word)};
        #{<<"reply">> := Reply} when is_binary(Reply) -> #{action => reply};
        _ -> text_decision(Text)
    end,
    with_details(Data, Base).

%% @private 文本：批准关键词 ⇒ 批准；其余 ⇒ 拒绝，非关键词的整段文本当理由
text_decision(Text) ->
    Trimmed = string:trim(Text),
    Word = string:lowercase(Trimmed),
    case {lists:member(Word, ?APPROVE_WORDS), lists:member(Word, ?REJECT_WORDS)} of
        {true, _} -> #{action => approve};
        {false, true} -> #{action => reject};
        {false, false} when Trimmed =:= <<>> -> #{action => reject};
        {false, false} -> #{action => reject, reason => Trimmed}
    end.

%% @private 确认暂停逐个调用的决定：布尔 / 关键词 / 带细节的对象
call_decision(true, _Top) -> #{action => approve};
call_decision(false, _Top) -> #{action => reject};
call_decision(Word, _Top) when is_binary(Word) -> #{action => word_action(Word)};
call_decision(#{} = Obj, Top) ->
    Base = case Obj of
        #{<<"approve">> := true} -> #{action => approve};
        #{<<"approve">> := false} -> #{action => reject};
        #{<<"decision">> := Word} when is_binary(Word) -> #{action => word_action(Word)};
        _ -> maps:with([action], Top)
    end,
    with_details(Obj, Base);
call_decision(_Other, Top) ->
    maps:with([action], Top).

word_action(Word) ->
    W = string:lowercase(string:trim(Word)),
    case lists:member(W, ?APPROVE_WORDS) of
        true -> approve;
        false when W =:= <<"reply">> -> reply;
        false -> reject
    end.

with_details(Data, Decision) ->
    D1 = case maps:get(<<"reason">>, Data, undefined) of
        R when is_binary(R), R =/= <<>> -> Decision#{reason => R};
        _ -> Decision
    end,
    D2 = case maps:get(<<"args">>, Data, undefined) of
        A when is_map(A) -> D1#{args => A};
        _ -> D1
    end,
    case maps:get(<<"reply">>, Data, undefined) of
        T when is_binary(T) -> D2#{text => T};
        _ -> D2
    end.

%% @private 第一个 data Part 的对象（没有就是空 map）
data_of(#{<<"parts">> := Parts}) when is_list(Parts) ->
    case [D || #{<<"data">> := D} <- Parts, is_map(D)] of
        [D | _] -> D;
        [] -> #{}
    end;
data_of(_) ->
    #{}.

%%====================================================================
%% 对外描述
%%====================================================================

%% @doc agent 的中断态 ⇒ 对外描述（类型 + 待处理的调用）
-spec pending(map()) -> pending().
pending(IntState) ->
    Phase = maps:get(phase, IntState, approval),
    Calls = case Phase of
        confirmation -> maps:get(pending_tool_calls, IntState, []);
        env_retry -> maps:get(failed_calls, IntState, []);
        _ ->
            case maps:get(interrupted_tool_call, IntState, undefined) of
                TC when is_map(TC) -> [TC];
                _ -> []
            end
    end,
    #{interrupt_type => maps:get(interrupt_type, IntState, Phase),
      phase => Phase,
      calls => [neutral_call(TC) || TC <- Calls]}.

%% @doc 缺省的暂停说明（英文，交给客户端；列出待处理的调用与怎么回）
-spec pause_text(pending()) -> binary().
pause_text(#{phase := env_retry, calls := Calls}) ->
    iolist_to_binary(
      ["Tool call(s) failed with an environment error: ", describe(Calls),
       ". Reply \"approve\" to retry, or \"reject\" to hand the error to the model."]);
pause_text(#{phase := confirmation, calls := Calls}) ->
    iolist_to_binary(
      ["Approval required for ", integer_to_binary(length(Calls)), " tool call(s): ",
       describe(Calls), ". Reply \"approve\" or \"reject\" for all of them, or send a data part "
       "{\"decisions\": {\"<toolCallId>\": true | false}}."]);
pause_text(#{calls := []}) ->
    <<"The agent is waiting for input. Reply \"approve\" or \"reject\".">>;
pause_text(#{calls := Calls}) ->
    iolist_to_binary(
      ["Approval required to run tool ", describe(Calls),
       ". Reply \"approve\" or \"reject\"."]).

%% @doc INPUT_REQUIRED 状态消息的 Part：说明文本 + 结构化的待处理调用
%%
%% data Part 形如 `{"interruptType": ..., "pendingToolCalls": [{id, name, arguments}]}'，
%% 客户端据此逐个回 `decisions'。`Text' 已经是 Part 列表 / 单个 Part 时原样用。
-spec pause_content(pending(), binary() | map() | [map()]) -> [map()].
pause_content(#{interrupt_type := Type, calls := Calls}, Text) when is_binary(Text) ->
    [beamai_a2a_convert:text_part(Text),
     beamai_a2a_convert:data_part(#{<<"interruptType">> => atom_to_binary(Type, utf8),
                                    <<"pendingToolCalls">> => Calls})];
pause_content(_Pending, Content) ->
    beamai_a2a_convert:to_parts(Content).

describe(Calls) ->
    lists:join(<<"; ">>,
               [[$", Name, "\" (id ", Id, ") with arguments ", beamai_utils:encode_json(Args)]
                || #{<<"id">> := Id, <<"name">> := Name, <<"arguments">> := Args} <- Calls]).

neutral_call(TC) ->
    {Id, Name, Args} = beamai_tool:parse_tool_call(TC),
    #{<<"id">> => Id, <<"name">> => Name, <<"arguments">> => Args}.
