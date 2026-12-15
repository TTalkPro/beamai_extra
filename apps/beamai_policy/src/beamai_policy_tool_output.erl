%%%-------------------------------------------------------------------
%%% @doc 工具结果截断 + 全文另存（对照 clj-agent `filter.tool-output`，
%%% designs/runtime-borrow.md §2；借 Keelson `ToolOutputTruncation` / `ToolOutputSpill`，
%%% 二者又借 Codex）。
%%%
%%% 一次 `cat' 大文件、一次大 JSON 查询，几十 KB 进历史，之后**每一轮**都要为它付费，
%%% 而且很快撞窗。这里做两件事：
%%%
%%% - 纯函数 `truncate_middle/2' / `truncate_middle_tokens/2' / `truncate_middle_bytes/2'：
%%%   **头尾保留、中段截断**（报错信息常在尾部，只留头会把它截掉），中间放
%%%   「…N chars truncated…」标记，**结果连同标记不超预算**，所以再截一次不变（幂等）。
%%%   按 Unicode 码点计数，不劈多字节字符。
%%% - `filter/1'：around_tool filter，超预算的结果截断并加警告头；给了 `store'
%%%   就先把全文存进去（id 写进结果末尾），模型要细节时用 `read_tool/1' 给出的
%%%   `read_tool_output' 工具按 id 分段读回。
%%%
%%% ```
%%% Store = beamai_policy_kv_ets:new(#{max => 200}),
%%% Filter = beamai_policy_tool_output:filter(#{max_tokens => 10000, store => Store}),
%%% ReadTool = beamai_policy_tool_output:read_tool(Store),
%%% CC0 = beamai_chat_client:new(#{}, [Filter]),
%%% CC = beamai_chat_client:add_tool(CC0, ReadTool),
%%% Short = beamai_policy_tool_output:truncate_middle(Long, 2000),
%%% Short2 = beamai_policy_tool_output:truncate_middle_tokens(Long, 500),
%%% Short3 = beamai_policy_tool_output:truncate_middle_bytes(Long, 4096),
%%% Text = beamai_policy_tool_output:format_truncated(Long, #{max_chars => 2000}),
%%% Read = beamai_policy_tool_output:read_tool(Store, #{name => <<"read_output">>}).
%%% '''
%%%
%%% ═══ 与 beamai 自带 `max_result_bytes' 的关系 ═══ beamai 的工具声明可带
%%% `max_result_bytes'：超了在工具链最内层直接**报错**（`tool_result_too_large'，
%%% semantic 类），模型只知道「太大了」，一个字也看不到。本 filter 缺省**接管**
%%% 这个上限（`take_over_max_result_bytes => true'）：调用内层前把它从工具声明里摘掉
%%% （redaction 照做），拿到结果后截到「filter 预算」与「工具字节上限」两者更紧的那个
%%% ——超限从失败变成「看得到头尾 + 能读回全文」。设 false 则保持 beamai 原语义
%%% （超限报错、本 filter 只管没声明上限的工具）。
%%%
%%% ═══ 只截文本 ═══ 多模态结果（`{parts, _}'）原样放行（工具声明了字节上限时照
%%% beamai 原规则校验）；以 binary 抛出的错误超预算时同样截断（不另存）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_policy_tool_output).

-export([truncate_middle/2, truncate_middle_tokens/2, truncate_middle_bytes/2,
         format_truncated/2]).
-export([filter/1, read_tool/1, read_tool/2]).

-define(DEFAULT_MAX_TOKENS, 10000).
-define(READ_TOOL, <<"read_tool_output">>).
-define(READ_DEFAULT_LIMIT, 8000).
-define(READ_MAX_LIMIT, 50000).

-type budget() :: #{max_chars => non_neg_integer(),
                    max_tokens => non_neg_integer(),
                    max_bytes => non_neg_integer()}.
-export_type([budget/0]).

%%====================================================================
%% 纯函数：截断
%%====================================================================

%% @doc 截到至多 MaxChars 个码点（**含**中段标记），头尾各留约一半。
%%
%% 没超 → 原样；预算连标记都放不下 → 只留前缀。结果已在预算内，故幂等。
-spec truncate_middle(binary(), non_neg_integer()) -> binary().
truncate_middle(S, MaxChars0) when is_binary(S) ->
    MaxChars = max(0, MaxChars0),
    N = cp_count(S),
    case N =< MaxChars of
        true -> S;
        false ->
            Keep = keep_fix(N, MaxChars, MaxChars - marker_len(N - MaxChars)),
            case Keep =< 0 of
                true ->
                    binary:part(S, 0, cp_offset(S, MaxChars));
                false ->
                    HeadN = (Keep + 1) div 2,
                    TailN = Keep div 2,
                    HeadEnd = cp_offset(S, HeadN),
                    TailStart = cp_offset(S, N - TailN),
                    Tail = binary:part(S, TailStart, byte_size(S) - TailStart),
                    <<(binary:part(S, 0, HeadEnd))/binary,
                      (marker(N - HeadN - TailN))/binary, Tail/binary>>
            end
    end.

%% @doc 按近似 token 预算（beamai_policy_tokens:estimate_text/1）截断：二分出最大的
%% 码点预算使结果 ≤ MaxTokens。没超 → 原样。
-spec truncate_middle_tokens(binary(), non_neg_integer()) -> binary().
truncate_middle_tokens(S, MaxTokens) when is_binary(S) ->
    case beamai_policy_tokens:estimate_text(S) =< MaxTokens of
        true -> S;
        false -> fit(S, fun(Out) -> beamai_policy_tokens:estimate_text(Out) =< MaxTokens end)
    end.

%% @doc 按字节预算截断（工具的 `max_result_bytes' 是字节数）。没超 → 原样。
-spec truncate_middle_bytes(binary(), non_neg_integer()) -> binary().
truncate_middle_bytes(S, MaxBytes) when is_binary(S) ->
    case byte_size(S) =< MaxBytes of
        true -> S;
        false -> fit(S, fun(Out) -> byte_size(Out) =< MaxBytes end)
    end.

%% @doc 超预算才截，并在前面加警告头（原 token 数 / 总行数）；没超 → 原样。
%%
%% Budget：`#{max_chars => N}' / `#{max_tokens => N}' / `#{max_bytes => N}'
%% （同时给按 chars > tokens > bytes 取第一个）。
-spec format_truncated(binary(), budget()) -> binary().
format_truncated(S, Budget) when is_binary(S) ->
    case over_budget(S, Budget) of
        false -> S;
        true -> <<(warning_header(S))/binary, (truncate_by(S, Budget))/binary>>
    end.

%%====================================================================
%% filter
%%====================================================================

%% @doc 工具结果截断 filter（around_tool）。
%%
%% Opts：
%% - `max_tokens' —— 近似 token 预算（缺省 10000，Codex / Keelson 同款）
%% - `max_chars' —— 码点预算（给了就按它，优先于 max_tokens）
%% - `per_tool' —— `#{工具名 => #{max_chars => N} | #{max_tokens => N}}' 单工具覆盖
%% - `exclude' —— 不截的工具名列表（缺省 `[<<"read_tool_output">>]'：读回工具自己的
%%   结果不再截，否则读一段又被另存一遍）
%% - `store' —— beamai_policy_kv 句柄：截断时先存全文（键 = 生成的 id），结果末尾
%%   告诉模型 id 与读回工具名
%% - `spill' —— `fun(#{tool, content, conversation_id}) -> Location | undefined'：
%%   自定义另存（优先于 store）；回了位置就附在结果末尾。抛异常 / 回 undefined → 不提位置
%% - `read_tool_name' —— 结果末尾提示里写的读回工具名（缺省 `read_tool_output'）
%% - `take_over_max_result_bytes' —— 接管工具声明的 `max_result_bytes'（缺省 true，见模块头）
%% - `on_truncate' —— `fun(#{tool, before_tokens, after_tokens, id}) -> any()' 观察
-spec filter(map()) -> beamai_filter:filter().
filter(Opts) when is_map(Opts) ->
    Default = case maps:find(max_chars, Opts) of
                  {ok, C} -> #{max_chars => C};
                  error -> #{max_tokens => maps:get(max_tokens, Opts, ?DEFAULT_MAX_TOKENS)}
              end,
    PerTool = maps:get(per_tool, Opts, #{}),
    Exclude = [to_bin(E) || E <- maps:get(exclude, Opts, [?READ_TOOL])],
    TakeOver = maps:get(take_over_max_result_bytes, Opts, true),
    beamai_filter:new(<<"tool_output">>, #{
        around_tool => fun(#{tool := Spec, context := Ctx} = Req, _FCtx, Next) ->
            Name = beamai_tool:get_name(Spec),
            case lists:member(Name, Exclude) of
                true ->
                    Next(Req);
                false ->
                    Budget = maps:get(Name, PerTool, Default),
                    Cap = case TakeOver of
                              true -> maps:get(max_result_bytes, Spec, undefined);
                              false -> undefined
                          end,
                    Req1 = case Cap of
                               undefined -> Req;
                               _ -> Req#{tool => maps:remove(max_result_bytes, Spec)}
                           end,
                    Resp = call_inner(Next, Req1, Budget),
                    handle_result(Resp, Name, Budget, Cap, Ctx, Opts)
            end
        end
    }).

%% @doc 读回被截断全文的工具（`read_tool_output'，缺省选项）。
-spec read_tool(beamai_policy_kv:kv()) -> beamai_tool:tool_spec().
read_tool(Store) -> read_tool(Store, #{}).

%% @doc 读回被截断全文的工具。Opts：`name'（工具名，缺省 `read_tool_output'）、
%% `default_limit'（每次读多少码点，缺省 8000）。
%%
%% 参数：`id'（截断提示里给的 id，必填）、`offset'（从第几个字符起，0 起，缺省 0）、
%% `limit'（读多少字符，缺省 8000，上限 50000）。
-spec read_tool(beamai_policy_kv:kv(), map()) -> beamai_tool:tool_spec().
read_tool(Store, Opts) ->
    DefLimit = maps:get(default_limit, Opts, ?READ_DEFAULT_LIMIT),
    #{name => maps:get(name, Opts, ?READ_TOOL),
      description => <<"读取此前因过长被截断的工具输出全文中的一段。截断提示里会给出 id；"
                       "按 offset / limit 分段读，读完一段若还有剩余，提示会给出下一段的 offset。"/utf8>>,
      parameters => #{
          <<"id">> => #{type => string, required => true,
                        description => <<"截断提示里给出的输出 id"/utf8>>},
          <<"offset">> => #{type => integer,
                            description => <<"从第几个字符开始读（0 起，缺省 0）"/utf8>>},
          <<"limit">> => #{type => integer,
                           description => <<"本次读多少个字符（缺省 8000）"/utf8>>}
      },
      handler => fun(Args, _Ctx) -> read_output(Store, Args, DefLimit) end}.

%%====================================================================
%% 内部：filter
%%====================================================================

%% 内层抛出的 binary 错误超预算时同样截断（错误也可能巨长）
call_inner(Next, Req, Budget) ->
    try Next(Req)
    catch
        throw:Reason when is_binary(Reason) ->
            throw(format_truncated(Reason, Budget))
    end.

handle_result(#{result := Value} = Resp, Name, Budget, Cap, Ctx, Opts) ->
    case beamai_tool:result_content(Value) of
        Text when is_binary(Text) ->
            case over_budget(Text, Budget) orelse over_cap(Text, Cap) of
                false -> Resp;
                true -> Resp#{result => truncate_result(Text, Name, Budget, Cap, Ctx, Opts)}
            end;
        _Parts ->
            %% 多模态：不截；接管了字节上限就按 beamai 原规则把关
            enforce_cap(Value, Cap),
            Resp
    end;
handle_result(Resp, _Name, _Budget, _Cap, _Ctx, _Opts) ->
    Resp.

over_cap(_Text, undefined) -> false;
over_cap(Text, Cap) -> byte_size(Text) > Cap.

enforce_cap(_Value, undefined) -> ok;
enforce_cap(Value, Cap) ->
    case beamai_tool:result_size(Value, Cap) of
        ok -> ok;
        {error, tool_result_too_large, Size, Max} ->
            throw(#{error_class => semantic, reason => tool_result_too_large,
                    actual_bytes => Size, max_bytes => Max, stacktrace => []})
    end.

truncate_result(Text, Name, Budget, Cap, Ctx, Opts) ->
    {Id, Loc} = spill(Text, Name, Ctx, Opts),
    Header = warning_header(Text),
    Body0 = case over_budget(Text, Budget) of
                true -> truncate_by(Text, Budget);
                false -> Text
            end,
    Out0 = <<Header/binary, Body0/binary, Loc/binary>>,
    Out = case Cap =/= undefined andalso byte_size(Out0) > Cap of
              false ->
                  Out0;
              true ->
                  Room = Cap - byte_size(Header) - byte_size(Loc),
                  case Room > 0 of
                      true -> <<Header/binary, (truncate_middle_bytes(Text, Room))/binary,
                                Loc/binary>>;
                      false -> truncate_middle_bytes(Text, Cap)
                  end
          end,
    notify(maps:get(on_truncate, Opts, undefined),
           #{tool => Name, id => Id,
             before_tokens => beamai_policy_tokens:estimate_text(Text),
             after_tokens => beamai_policy_tokens:estimate_text(Out)}),
    Out.

%% → {Id | undefined, 结果末尾的位置提示}
spill(Text, Name, Ctx, Opts) ->
    Conv = beamai_context:conversation_id(Ctx),
    case {maps:get(spill, Opts, undefined), maps:get(store, Opts, undefined)} of
        {Fun, _} when is_function(Fun, 1) ->
            try Fun(#{tool => Name, content => Text, conversation_id => Conv}) of
                Loc when is_binary(Loc), Loc =/= <<>> ->
                    {Loc, <<"\n[完整输出已保存到："/utf8, Loc/binary, "]"/utf8>>};
                _ ->
                    {undefined, <<>>}
            catch
                _:_ -> {undefined, <<>>}
            end;
        {_, undefined} ->
            {undefined, <<>>};
        {_, Store} ->
            Id = beamai_id:gen_id(<<"toolout">>),
            try beamai_policy_kv:put(Store, Id, #{tool => Name, content => Text,
                                                  conversation_id => Conv}) of
                ok ->
                    ReadName = to_bin(maps:get(read_tool_name, Opts, ?READ_TOOL)),
                    {Id, <<"\n[完整输出已另存，id="/utf8, Id/binary, "；需要细节时调用 "/utf8,
                           ReadName/binary, " 工具（参数 id、offset、limit）分段读取]"/utf8>>}
            catch
                C:R ->
                    logger:warning("beamai_policy_tool_output: 另存全文失败（只截断）：~p:~p",
                                   [C, R]),
                    {undefined, <<>>}
            end
    end.

over_budget(S, #{max_chars := C}) -> cp_count(S) > C;
over_budget(S, #{max_tokens := T}) -> beamai_policy_tokens:estimate_text(S) > T;
over_budget(S, #{max_bytes := B}) -> byte_size(S) > B;
over_budget(_S, _) -> false.

truncate_by(S, #{max_chars := C}) -> truncate_middle(S, C);
truncate_by(S, #{max_tokens := T}) -> truncate_middle_tokens(S, T);
truncate_by(S, #{max_bytes := B}) -> truncate_middle_bytes(S, B);
truncate_by(S, _) -> S.

warning_header(S) ->
    Tok = integer_to_binary(beamai_policy_tokens:estimate_text(S)),
    Lines = integer_to_binary(line_count(S)),
    <<"[警告：输出过长已截断（原约 "/utf8, Tok/binary, " token，共 "/utf8, Lines/binary,
      " 行）]\n"/utf8>>.

line_count(<<>>) -> 0;
line_count(S) ->
    N = length(binary:matches(S, <<"\n">>)),
    case binary:last(S) of
        $\n -> N;
        _ -> N + 1
    end.

notify(undefined, _Info) -> ok;
notify(Fun, Info) when is_function(Fun, 1) ->
    try Fun(Info), ok catch _:_ -> ok end.

%%====================================================================
%% 内部：读回工具
%%====================================================================

read_output(Store, Args, DefLimit) ->
    Id = to_bin(arg(Args, <<"id">>, <<>>)),
    Offset = max(0, to_int(arg(Args, <<"offset">>, 0), 0)),
    Limit = min(?READ_MAX_LIMIT, max(1, to_int(arg(Args, <<"limit">>, DefLimit), DefLimit))),
    case lookup(Store, Id) of
        {ok, Text} ->
            N = cp_count(Text),
            From = min(Offset, N),
            To = min(N, From + Limit),
            Start = cp_offset(Text, From),
            End = cp_offset(Text, To),
            Chunk = binary:part(Text, Start, End - Start),
            Rest = N - To,
            More = case Rest > 0 of
                       true -> <<"；之后还有 "/utf8, (integer_to_binary(Rest))/binary,
                                 " 字符，继续读请把 offset 设为 "/utf8,
                                 (integer_to_binary(To))/binary>>;
                       false -> <<"；已读到结尾"/utf8>>
                   end,
            {ok, <<"[输出 "/utf8, Id/binary, "：第 "/utf8, (integer_to_binary(From))/binary,
                   "–"/utf8, (integer_to_binary(To))/binary, " 字符，共 "/utf8,
                   (integer_to_binary(N))/binary, " 字符"/utf8, More/binary, "]\n"/utf8,
                   Chunk/binary>>};
        not_found ->
            {error, #{type => <<"not_found">>,
                      message => <<"找不到该 id 的输出（可能已过期被淘汰）："/utf8, Id/binary>>}}
    end.

lookup(Store, Id) ->
    try beamai_policy_kv:get(Store, Id) of
        {ok, #{content := Text}} when is_binary(Text) -> {ok, Text};
        {ok, Text} when is_binary(Text) -> {ok, Text};
        _ -> not_found
    catch
        _:_ -> not_found
    end.

arg(Args, Key, Default) ->
    case maps:find(Key, Args) of
        {ok, V} -> V;
        %% 不用 binary_to_atom/2：atom 不回收，不从任何输入新建 atom
        error ->
            try maps:get(binary_to_existing_atom(Key, utf8), Args, Default)
            catch error:badarg -> Default
            end
    end.

to_int(I, _D) when is_integer(I) -> I;
to_int(F, _D) when is_float(F) -> trunc(F);
to_int(B, D) when is_binary(B) ->
    case string:to_integer(string:trim(B)) of
        {I, _} when is_integer(I) -> I;
        _ -> D
    end;
to_int(_, D) -> D.

to_bin(B) when is_binary(B) -> B;
to_bin(A) when is_atom(A) -> atom_to_binary(A, utf8);
to_bin(L) when is_list(L) -> unicode:characters_to_binary(L);
to_bin(I) when is_integer(I) -> integer_to_binary(I);
to_bin(_) -> <<>>.

%%====================================================================
%% 内部：码点
%%====================================================================

marker(Removed) ->
    <<"…"/utf8, (integer_to_binary(Removed))/binary, " chars truncated…"/utf8>>.

%% 标记的码点数：「…」+ 数字 + 「 chars truncated」(16) +「…」
marker_len(Removed) -> 18 + byte_size(integer_to_binary(Removed)).

%% 标记长度随「去掉几个字符」变：去掉越多标记越长 → keep 单调减，必收敛
keep_fix(N, Max, Keep) ->
    K2 = Max - marker_len(N - Keep),
    case K2 >= Keep of
        true -> Keep;
        false -> keep_fix(N, Max, K2)
    end.

%% 二分出最大的码点预算 C 使 Pred(truncate_middle(S, C))
fit(S, Pred) ->
    fit(S, Pred, 0, cp_count(S)).

fit(S, _Pred, Lo, Hi) when Lo >= Hi ->
    truncate_middle(S, Lo);
fit(S, Pred, Lo, Hi) ->
    Mid = (Lo + Hi + 1) div 2,
    case Pred(truncate_middle(S, Mid)) of
        true -> fit(S, Pred, Mid, Hi);
        false -> fit(S, Pred, Lo, Mid - 1)
    end.

%% 码点数（UTF-8 续字节 10xxxxxx 不计）
cp_count(B) -> cp_count(B, 0).
cp_count(<<C, Rest/binary>>, N) when C band 16#C0 =:= 16#80 -> cp_count(Rest, N);
cp_count(<<_, Rest/binary>>, N) -> cp_count(Rest, N + 1);
cp_count(<<>>, N) -> N.

%% 第 K 个码点（0 起）开始的字节偏移；K ≥ 码点数 → byte_size
cp_offset(B, K) -> cp_offset(B, K, 0).
cp_offset(B, _K, Pos) when Pos >= byte_size(B) -> byte_size(B);
cp_offset(B, K, Pos) ->
    C = binary:at(B, Pos),
    case C band 16#C0 =:= 16#80 of
        true -> cp_offset(B, K, Pos + 1);
        false when K =:= 0 -> Pos;
        false -> cp_offset(B, K - 1, Pos + 1)
    end.
