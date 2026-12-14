%%%-------------------------------------------------------------------
%%% @doc 死循环提醒（对照 clj-agent `filter.dead-loop`，designs/runtime-borrow.md §4；
%%% 借 Keelson `DeadLoopAdvisor`，它又借 keel `dead-loop-filter`）。
%%%
%%% 模型在两三个调用之间打转（读同一个文件、查同一个状态），每轮都**成功**，所以
%%% 失败保护（beamai_policy_tool_guard）管不到。本 filter 记最近 `window' 轮的调用
%%% 指纹，最近 `recent' 轮里不超过 `distinct' 种、且这几轮没有真进展 → 给**下一次**
%%% 模型调用挂一条临时提醒（只附在那一次请求末尾，不进记忆）。
%%%
%%% ⛔ **只提醒、不阻断**：误阻断会把正在做的事拦腰截断，漏检只是多烧几轮 token
%%% （上面还有 max_iterations 与 tool_guard）。提醒过就清空窗口。
%%%
%%% ```
%%% DL = beamai_policy_dead_loop:filter(#{window => 6, recent => 4, distinct => 2,
%%%                                       writes => [<<"write_file">>]}),
%%% CC = beamai_chat_client:new(#{}, [DL]),
%%% Print = beamai_policy_dead_loop:round_print([#{name => <<"ls">>, args => #{}}]),
%%% Text = beamai_policy_dead_loop:default_reminder().
%%% '''
%%%
%%% 挂法：around_step（一轮结束后算本轮指纹）+ around_chat（有待发提醒就追加一条
%%% `<system-reminder>' user 消息）。状态在本 filter 的私有上下文里，一个 turn 内逐轮
%%% 穿线，新 turn 自动清零（beamai step / chat 的 FCtx 每 turn 从 init 起算）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_policy_dead_loop).

-export([filter/0, filter/1, round_print/1, default_reminder/0]).

-define(NAME, <<"dead_loop">>).

%% @doc 缺省提醒文案。
-spec default_reminder() -> binary().
default_reminder() ->
    <<"你最近几轮一直在用相同的工具和参数打转，没有新的进展。"
      "停下来想一想：换一种办法、换参数，或者基于已有信息直接给出结论。"/utf8>>.

%% @doc 死循环提醒 filter（缺省选项）。
-spec filter() -> beamai_filter:filter().
filter() -> filter(#{}).

%% @doc 死循环提醒 filter。
%%
%% Opts：
%% - `window' —— 记几轮（缺省 6）
%% - `recent' —— 看最近几轮（缺省 4）
%% - `distinct' —— 最多几种算打转（缺省 2）
%% - `reminder' —— 提醒文案（缺省 default_reminder/0）
%% - `writes' —— 写工具名列表：其中任一成功 = 有进展，清空窗口（缺省空 ⇒ 纯按指纹判）
%% - `progress' —— `fun(Calls) -> boolean()' 完全自定义进展判据（优先于 writes）；
%%   Calls 为本轮调用记录 `#{name, args, result, error => _}'
%% - `on_reminder' —— `fun(#{conversation_id, rounds}) -> any()' 观察（判定打转时调用）
-spec filter(map()) -> beamai_filter:filter().
filter(Opts) when is_map(Opts) ->
    Window = maps:get(window, Opts, 6),
    Recent = maps:get(recent, Opts, 4),
    Distinct = maps:get(distinct, Opts, 2),
    Reminder = maps:get(reminder, Opts, default_reminder()),
    Writes = [to_bin(W) || W <- maps:get(writes, Opts, [])],
    Progress = case maps:get(progress, Opts, undefined) of
                   F when is_function(F, 1) -> F;
                   _ -> fun(Calls) -> default_progress(Writes, Calls) end
               end,
    OnReminder = maps:get(on_reminder, Opts, undefined),
    beamai_filter:new(?NAME, #{
        around_chat => fun(#{messages := Msgs} = Req, FCtx, Next) ->
            case maps:get(pending, FCtx, false) of
                true ->
                    Resp = Next(Req#{messages => Msgs ++
                                         [beamai_policy_loop:reminder_message(Reminder)]}),
                    {Resp, FCtx#{pending => false}};
                false ->
                    Next(Req)
            end
        end,
        around_step => fun(Req, FCtx, Next) ->
            case Next(Req) of
                #{status := continue} = Resp ->
                    case beamai_policy_loop:new_calls(Req, Resp) of
                        [] ->
                            Resp;
                        Calls ->
                            St = beamai_policy_loop:latest_fctx(Resp, ?NAME, FCtx),
                            St1 = observe(St, Calls, Progress, Window, Recent, Distinct),
                            case maps:get(pending, St1, false) of
                                true -> notify(OnReminder, Req, Recent);
                                false -> ok
                            end,
                            {Resp, St1}
                    end;
                Other ->
                    Other
            end
        end
    }, #{seen => [], pending => false}).

%% @doc 一轮调用的指纹：每个调用「名字:规范化参数」截前 100 字符，排序后用 `|' 拼接。
-spec round_print([map()]) -> binary().
round_print(Calls) ->
    Prints = lists:sort([clip(<<(to_bin(maps:get(name, C, <<>>)))/binary, ":",
                               (beamai_policy_loop:canonical(maps:get(args, C, #{})))/binary>>)
                         || C <- Calls]),
    iolist_to_binary(lists:join(<<"|">>, Prints)).

%%====================================================================
%% 内部
%%====================================================================

observe(St, Calls, Progress, Window, Recent, Distinct) ->
    case safe_progress(Progress, Calls) of
        true ->
            St#{seen => [], pending => false};
        false ->
            Seen = lists:sublist([round_print(Calls) | maps:get(seen, St, [])], Window),
            Stuck = length(Seen) >= Recent
                andalso length(lists:usort(lists:sublist(Seen, Recent))) =< Distinct,
            case Stuck of
                true -> St#{seen => [], pending => true};
                false -> St#{seen => Seen, pending => false}
            end
    end.

safe_progress(Fun, Calls) ->
    try Fun(Calls) =:= true catch _:_ -> false end.

%% 缺省进展判据：本轮有写工具成功（状态真的变了）
default_progress([], _Calls) -> false;
default_progress(Writes, Calls) ->
    lists:any(fun(C) ->
                  lists:member(to_bin(maps:get(name, C, <<>>)), Writes)
                      andalso not maps:is_key(error, C)
              end, Calls).

notify(undefined, _Req, _Rounds) -> ok;
notify(Fun, #{context := Ctx}, Rounds) when is_function(Fun, 1) ->
    try Fun(#{conversation_id => beamai_context:conversation_id(Ctx), rounds => Rounds}), ok
    catch _:_ -> ok
    end;
notify(_, _, _) -> ok.

%% 按码点截前 100（⛔ 按字节切会劈开中文）
clip(B) ->
    case unicode:characters_to_list(B) of
        L when is_list(L), length(L) > 100 -> unicode:characters_to_binary(lists:sublist(L, 100));
        _ -> B
    end.

to_bin(B) when is_binary(B) -> B;
to_bin(A) when is_atom(A) -> atom_to_binary(A, utf8);
to_bin(L) when is_list(L) -> unicode:characters_to_binary(L);
to_bin(_) -> <<>>.
