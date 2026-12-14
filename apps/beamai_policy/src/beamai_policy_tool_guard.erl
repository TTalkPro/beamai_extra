%%%-------------------------------------------------------------------
%%% @doc 工具失败保护：同参失败保护 + 失败摘除 + 业务失败扎堆提醒
%%% （对照 clj-agent `filter.tool-guard`，designs/runtime-borrow.md §3；借 Keelson
%%% `ToolCallingAdvisor.RepeatLimit` / `FailureDisableAdvisor` 的 Gate 模式与两本账）。
%%%
%%% 三种病：
%%% 1. **原样重试**：模型拿同一组错参数反复调用，每次同样失败，烧光迭代预算。
%%%    同指纹（工具名 + 规范化参数）第 `repeat_limit' 次失败 → 结果换成「别再原样
%%%    重试」+ 原报错；第 `repeat_stop_limit' 次 → 「到此为止」并**停回合**。
%%%    同指纹成功一次清零。
%%% 2. **后端挂了**（`raised' 账，系统错误）：某工具连续失败 `disable_threshold' 次 →
%%%    本回合**门禁拒绝**：工具仍在工具列表里（请求前缀不变，提示缓存照中），调用
%%%    直接回「已拒绝执行」而不执行。成功一次清零。
%%% 3. **业务失败扎堆**（`reported' 账）：classify 回 `reported'（工具正常返回、内容
%%%    表示失败 / 被拒）⇒ 只记「任意失败」，不进门禁；某工具连续任意失败
%%%    `report_threshold'（缺省 5）次 ⇒ 结果换成「别原样重试」提醒，然后这本账清零
%%%    （每 n 次提醒一次）。`raised' 两本账都记；缺省 classify 只回 `failure' /
%%%    `success'（`failure' = 只记门禁账与同参账），不写 classify 的宿主不会碰到第 3 条。
%%%
%%% ```
%%% Guard = beamai_policy_tool_guard:filter(#{repeat_limit => 3, disable_threshold => 3}),
%%% Guard2 = beamai_policy_tool_guard:filter(#{
%%%     classify => fun(#{error := _}) -> raised;
%%%                    (#{result := R}) -> case binary:match(R, <<"\"ok\":false">>) of
%%%                                            nomatch -> success;
%%%                                            _ -> reported
%%%                                        end
%%%                 end}),
%%% CC = beamai_chat_client:new(#{}, [Guard]),
%%% failure = beamai_policy_tool_guard:default_classify(#{error => #{class => semantic}}),
%%% #{fails := _} = beamai_policy_tool_guard:state(Ctx).
%%% '''
%%%
%%% ═══ 实现（beamai 没有 clj 的 `:loop/stop' 与框架槽）═══ 见 beamai_policy_loop：
%%% 记账在 around_step（一轮结束后看本轮新增的调用记录，记进本 filter 的私有状态，
%%% 一个 turn 内逐轮穿线、随暂停快照走），提醒文案改写在该轮的工具结果消息上
%%% （⚠ 只改发给模型的消息序列；记忆里存的仍是原始报错——提醒本就是「本回合」的），
%%% 门禁在 around_tool（读上一轮结束时的账）。停回合 = 该轮 step 改判 final，最终
%%% 响应 `metadata.stopped_by => tool_guard'。同一批里同指纹的多次失败逐个计数
%%% （比 clj 的「快照 +1」更准）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_policy_tool_guard).

-export([filter/0, filter/1, default_classify/1, state/1]).

-define(NAME, <<"tool_guard">>).

%% @doc 失败保护 filter（缺省选项）。
-spec filter() -> beamai_filter:filter().
filter() -> filter(#{}).

%% @doc 失败保护 filter（around_step 记账 + around_tool 门禁）。
%%
%% Opts：
%% - `repeat_limit' —— 同指纹第几次失败时提醒（缺省 3；≤0 关闭同参保护）
%% - `repeat_stop_limit' —— 同指纹第几次失败时停回合（缺省 repeat_limit+1；小于 limit 按 limit）
%% - `disable_threshold' —— 同工具连续（系统）失败几次后门禁拒绝（缺省 3；undefined / ≤0 关闭）
%% - `report_threshold' —— 同工具连续任意失败几次、碰上业务失败时提醒（缺省 5；≤0 关闭）
%% - `classify' —— `fun(CallRecord) -> success | failure | raised | reported | ignore'；
%%   CallRecord = `#{name, args, result, tool_call_id, error => #{class, message}}'
%% - `repeat_note' / `stop_note' / `report_note' —— `fun(Tool, N, 原报错) -> binary()' 覆盖文案
%% - `gated_note' —— `fun(Tool, N) -> binary()'
%% - `on_stop' —— `fun(#{by := tool_guard, reason, conversation_id}) -> any()'：停回合时
%%   调用（agent 的 run 结果不带响应 metadata，宿主要区分「正常答完」与「被停下」就靠它）
-spec filter(map()) -> beamai_filter:filter().
filter(Opts) when is_map(Opts) ->
    Cfg = config(Opts),
    beamai_filter:new(?NAME, #{
        around_tool => fun(Req, FCtx, Next) -> gate(Req, FCtx, Next, Cfg) end,
        around_step => fun(Req, FCtx, Next) -> account(Req, FCtx, Next, Cfg) end
    }, empty()).

%% @doc 缺省分类：调用记录带 `error' → `failure'，否则 `success'。
-spec default_classify(map()) -> failure | success.
default_classify(#{error := _}) -> failure;
default_classify(_) -> success.

%% @doc 读 context 里的失败保护账（测试 / 观察用）：`#{repeats, fails, any}'。
-spec state(beamai_context:t()) -> map().
state(Ctx) -> beamai_context:filter_state(Ctx, ?NAME, empty()).

%%====================================================================
%% 内部
%%====================================================================

empty() -> #{repeats => #{}, fails => #{}, any => #{}}.

config(Opts) ->
    Limit = maps:get(repeat_limit, Opts, 3),
    RepeatOn = is_integer(Limit) andalso Limit > 0,
    StopAt = case RepeatOn of
                 true -> max(Limit, maps:get(repeat_stop_limit, Opts, Limit + 1));
                 false -> undefined
             end,
    Disable = maps:get(disable_threshold, Opts, 3),
    Report = maps:get(report_threshold, Opts, 5),
    #{repeat_on => RepeatOn, limit => Limit, stop_at => StopAt,
      disable_on => is_integer(Disable) andalso Disable > 0, disable => Disable,
      report_on => is_integer(Report) andalso Report > 0, report => Report,
      classify => maps:get(classify, Opts, fun default_classify/1),
      repeat_note => maps:get(repeat_note, Opts, fun repeat_note/3),
      stop_note => maps:get(stop_note, Opts, fun stop_note/3),
      report_note => maps:get(report_note, Opts, fun report_note/3),
      gated_note => maps:get(gated_note, Opts, fun gated_note/2),
      on_stop => maps:get(on_stop, Opts, undefined)}.

%% around_tool：门禁（读上一轮结束时的账，不执行工具）
gate(#{tool := Spec, context := Ctx} = Req, FCtx, Next, Cfg) ->
    Name = beamai_tool:get_name(Spec),
    Fails = get_in(FCtx, fails, Name),
    case gated(Cfg, Fails) of
        true ->
            GatedNote = maps:get(gated_note, Cfg),
            #{result => GatedNote(Name, Fails), writes => #{}, context => Ctx};
        false ->
            Next(Req)
    end.

gated(#{disable_on := true, disable := D}, Fails) -> Fails >= D;
gated(_, _) -> false.

%% around_step：一轮结束后逐个记账、改写提醒、必要时停回合
account(Req, FCtx, Next, Cfg) ->
    case Next(Req) of
        #{status := continue} = Resp ->
            Calls = beamai_policy_loop:new_calls(Req, Resp),
            St0 = beamai_policy_loop:latest_fctx(Resp, ?NAME, FCtx),
            {St, Notes, Stop} = lists:foldl(fun(C, Acc) -> account_one(C, Acc, FCtx, Cfg) end,
                                            {St0, [], undefined}, Calls),
            Msgs = lists:foldl(fun({Id, Note}, Ms) ->
                                   beamai_policy_loop:rewrite_tool_result(Ms, Id, Note)
                               end, maps:get(messages, Resp, []), lists:reverse(Notes)),
            Resp1 = Resp#{messages => Msgs},
            case Stop of
                undefined -> {Resp1, St};
                Note ->
                    notify_stop(maps:get(on_stop, Cfg), Req, Note),
                    {beamai_policy_loop:stop_step(Resp1, Note, tool_guard), St}
            end;
        Other ->
            Other
    end.

account_one(#{name := Name} = Call, {St, Notes, Stop}, StepStart, Cfg) ->
    %% 本轮被门禁拒掉的调用（按轮初的账判，与 around_tool 同一份快照）不记账
    case gated(Cfg, get_in(StepStart, fails, Name)) of
        true -> {St, Notes, Stop};
        false -> classify_one(Call, {St, Notes, Stop}, Cfg)
    end.

classify_one(#{name := Name} = Call, {St, Notes, Stop}, Cfg) ->
    Classify = maps:get(classify, Cfg),
    Cls = try Classify(Call) catch _:_ -> default_classify(Call) end,
    FP = beamai_policy_loop:fingerprint(Name, maps:get(args, Call, #{})),
    Id = maps:get(tool_call_id, Call, undefined),
    case Cls of
        success ->
            St1 = put_in(put_in(put_in(St, repeats, FP, 0), fails, Name, 0), any, Name, 0),
            {St1, Notes, Stop};
        F when F =:= failure; F =:= raised ->
            N = get_in(St, repeats, FP) + 1,
            St1 = put_in(put_in(St, repeats, FP, N), fails, Name, get_in(St, fails, Name) + 1),
            St2 = case F of
                      raised -> put_in(St1, any, Name, get_in(St, any, Name) + 1);
                      failure -> St1
                  end,
            repeat_hit(Call, Id, N, {St2, Notes, Stop}, Cfg);
        reported ->
            N = get_in(St, repeats, FP) + 1,
            A = get_in(St, any, Name) + 1,
            St1 = put_in(put_in(St, repeats, FP, N), any, Name, A),
            case repeat_hit(Call, Id, N, {St1, Notes, Stop}, Cfg) of
                {_, Notes, Stop} = Unchanged ->
                    case maps:get(report_on, Cfg) andalso A >= maps:get(report, Cfg) of
                        true ->
                            ReportNote = maps:get(report_note, Cfg),
                            Note = ReportNote(Name, A, orig(Call)),
                            {put_in(St1, any, Name, 0), add_note(Id, Note, Notes), Stop};
                        false ->
                            Unchanged
                    end;
                Hit ->
                    Hit
            end;
        _ ->
            {St, Notes, Stop}
    end.

%% 同参保护：停回合 > 提醒；没触发原样返回
repeat_hit(_Call, _Id, _N, Acc, #{repeat_on := false}) ->
    Acc;
repeat_hit(#{name := Name} = Call, Id, N, {St, Notes, Stop}, Cfg) ->
    #{limit := Limit, stop_at := StopAt} = Cfg,
    if
        N >= StopAt ->
            StopNote = maps:get(stop_note, Cfg),
            Note = StopNote(Name, N, orig(Call)),
            {St, add_note(Id, Note, Notes), first_defined(Stop, Note)};
        N >= Limit ->
            RepeatNote = maps:get(repeat_note, Cfg),
            {St, add_note(Id, RepeatNote(Name, N, orig(Call)), Notes), Stop};
        true ->
            {St, Notes, Stop}
    end.

notify_stop(Fun, Req, Note) when is_function(Fun, 1) ->
    Conv = beamai_policy_loop:scope(maps:get(context, Req, undefined)),
    try Fun(#{by => tool_guard, reason => Note, conversation_id => Conv}), ok
    catch _:_ -> ok
    end;
notify_stop(_, _, _) ->
    ok.

add_note(undefined, _Note, Notes) -> Notes;
add_note(Id, Note, Notes) -> [{Id, Note} | Notes].

first_defined(undefined, B) -> B;
first_defined(A, _B) -> A.

orig(#{error := #{message := M}}) when is_binary(M) -> M;
orig(#{result := R}) when is_binary(R) -> R;
orig(#{result := R}) -> beamai_tool:result_text(R);
orig(_) -> <<>>.

get_in(St, Book, Key) -> maps:get(Key, maps:get(Book, St, #{}), 0).

put_in(St, Book, Key, V) -> St#{Book => (maps:get(Book, St, #{}))#{Key => V}}.

i2b(N) -> integer_to_binary(N).

repeat_note(Tool, N, Orig) ->
    <<"这是第 "/utf8, (i2b(N))/binary, " 次以完全相同的参数调用 "/utf8, Tool/binary,
      " 并失败。不要再原样重试：请修改参数或换一种办法。原报错："/utf8, Orig/binary>>.

stop_note(Tool, N, Orig) ->
    <<"工具 "/utf8, Tool/binary, " 以相同参数已连续失败 "/utf8, (i2b(N))/binary,
      " 次，本回合到此为止。原报错："/utf8, Orig/binary>>.

report_note(Tool, N, Orig) ->
    <<"工具 "/utf8, Tool/binary, " 已连续失败 "/utf8, (i2b(N))/binary,
      " 次。不要原样重试：请检查参数、换一种办法，或向用户说明情况。原报错："/utf8,
      Orig/binary>>.

gated_note(Tool, N) ->
    <<"已拒绝执行：工具 "/utf8, Tool/binary, " 本回合已停用（连续失败 "/utf8, (i2b(N))/binary,
      " 次）。它仍在工具列表里，但本回合调用会被直接拒绝；请换别的办法完成任务。"/utf8>>.
