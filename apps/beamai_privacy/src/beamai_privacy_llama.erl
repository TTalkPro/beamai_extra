%%%-------------------------------------------------------------------
%%% @doc 用 llama.cpp 服务（llama-server）做脱敏的模型识别器。
%%%
%%% 提示词 / 分块 / 误报过滤与队列 / 缓存 / 时限都按既有实验结论定，区别只在模型
%%% 怎么调：这里不内嵌模型，经 HTTP 调宿主自己起的 llama-server（OpenAI 兼容的
%%% `/v1/chat/completions'，`response_format' 带 JSON Schema ⇒ 服务端编成语法约束）。
%%%
%%% ```
%%% %% llama-server -m Qwen3-0.6B-Q8_0.gguf --port 8090 --jinja -c 4096
%%% {ok, L} = beamai_privacy_llama:start_link(#{url => <<"http://127.0.0.1:8090">>}),
%%% {ok, M} = beamai_privacy:new(#{key => Key, detectors => [beamai_privacy_llama:detector(L)]}),
%%% '''
%%%
%%% ═══ 做法（2026-11-30 实验：Qwen3-0.6B + 两个示例 + JSON 约束，10 段样本
%%% 查准 0.88 / 查全 0.93 / 误遮 0.9%）═══
%%% - 模型只**摘录**原文片段（`{"entities":[{"text","type"}]}'），⛔ 让它报偏移；
%%% - 片段回原文找**全部**出现位置；原文里找不到的丢掉（小模型偶尔抄示例里的名字）；
%%% - 误报过滤：时间词、代词 / 泛称、整块都被当成一个实体的。
%%%
%%% ═══ 契约 ═══ `detect(Server, Texts)' ⇒ `{ok, [[span]]}'（与 Texts 同序，字节偏移）
%%% | `{error, Reason}'。`detector/1' 包成 beamai_privacy_mask 要的函数。
%%% ═══ 排队 ═══ 同一时刻至多跑 `concurrency' 件（缺省 1；与 llama-server 的 `-np'
%%% 槽数对齐）；同一段文字在队里只排一次。
%%% ═══ 缓存 ═══ 按**正文 SHA-256** 存片段（偏移 / 类型），⛔ 存正文；缺省 2 万段，
%%% 先进先出。历史消息每轮都会再来 ⇒ 每段只读一次。
%%% ═══ 时限 ═══ 一批等 `deadline_ms'（缺省 2000；`detect/3' 可按次指定）；
%%% `detect/3' 的选项 `on_timeout => error' 时到点有没读完的段 ⇒ `{error, {timeout, 段数}}'
%%% （宿主自己决定按规则放行还是拦下；后台照样续读进缓存）；缺省 `empty' 即下面的行为：到点还没读完的段这一次回 []
%%% （只靠规则），它们在后台接着读、进缓存，下一轮就有。⚠ 慢 ≠ 坏。
%%% ═══ 坏了即拦 ═══ 模型调用出错（连不上、HTTP 错误）⇒ 这一批回 `{error, _}'
%%% ⇒ beamai_privacy_mask 回 detector_failed ⇒ beamai_privacy_filter 拦下请求。
%%%
%%% Opts：`url'（必填，除非给 chat_fun）· `model' · `api_key'（llama-server
%%% `--api-key'；宿主从环境变量读了再传，⛔ 写进配置文件）· `deadline_ms' 2000 ·
%%% `cache_size' 20000 · `max_tokens' 256 · `chunk_chars' 800 · `http_timeout' 60000 ·
%%% `concurrency' 1 ·
%%% `chat_fun'（`fun(Messages, Opts) -> {ok, Content} | {error, R}'，判据注入假模型）。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_privacy_llama).

-behaviour(gen_server).

-export([start_link/1, start/1, stop/1, detect/2, detect/3, detector/1]).
%% 纯函数部分（判据直接测）
-export([kinds/0, schema/0, messages/1, parse_entities/1, spans_of/2, chunks/2, cache_key/1,
         http_chat/2, chat_body/2, chat_content/1]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).

-define(DEFAULTS, #{deadline_ms => 2000, cache_size => 20000, max_tokens => 256,
                    chunk_chars => 800, http_timeout => 60000, concurrency => 1}).
-define(CHUNK_OVERLAP, 80).

-record(st, {opts :: map(),
             chat_fun :: fun((list(), map()) -> {ok, binary()} | {error, term()}),
             cache = #{} :: #{binary() => list()},
             cache_order = queue:new() :: queue:queue(binary()),
             pending = #{} :: #{binary() => [reference()]},
             todo = queue:new() :: queue:queue({binary(), binary()}),
             workers = #{} :: #{reference() => {pid(), binary()}}}).

%%====================================================================
%% API
%%====================================================================

-spec start_link(map()) -> {ok, pid()} | {error, term()}.
start_link(Opts) -> gen_server:start_link(?MODULE, Opts, []).

-spec start(map()) -> {ok, pid()} | {error, term()}.
start(Opts) -> gen_server:start(?MODULE, Opts, []).

-spec stop(pid()) -> ok.
stop(Server) -> gen_server:stop(Server).

%% @doc 一批正文 ⇒ 每段的片段表（见模块头的契约）
-spec detect(pid(), [binary()]) -> {ok, [[beamai_privacy_mask:span()]]} | {error, term()}.
detect(Server, Texts) ->
    detect(Server, Texts, default).

%% @doc 同 detect/2，按次指定时限与超时行为。第三个参数：
%% - 毫秒数 / `default'（= 启动时的 deadline_ms）：只改时限，超时行为同 detect/2；
%% - `#{deadline_ms => 毫秒 | default, on_timeout => empty | error}'：`error' 时到点还有没读完的段 ⇒
%%   `{error, {timeout, 没读完的段数}}'，调用方据此区分「超时」与「确实没有」。
%% 宿主的时限是运行参数、可以热改时用它；无论哪种，没读完的段都在后台接着读、进缓存
-spec detect(pid(), [binary()], non_neg_integer() | default | map()) ->
    {ok, [[beamai_privacy_mask:span()]]} | {error, {timeout, pos_integer()}} | {error, term()}.
detect(Server, Texts, Opts) when is_map(Opts) ->
    detect_(Server, Texts, maps:get(deadline_ms, Opts, default), maps:get(on_timeout, Opts, empty));
detect(Server, Texts, Deadline) ->
    detect_(Server, Texts, Deadline, empty).

detect_(_Server, [], _Deadline, _OnTimeout) ->
    {ok, []};
detect_(Server, Texts, Deadline0, OnTimeout) ->
    Alias = alias([explicit_unalias]),
    try
        {Default, States} = gen_server:call(Server, {submit, Texts, Alias}, infinity),
        Deadline = case Deadline0 of default -> Default; D -> D end,
        Until = erlang:monotonic_time(millisecond) + Deadline,
        case collect(States, Alias, Until, #{}) of
            {timeout, Missing, _Got} when OnTimeout =:= error -> {error, {timeout, length(Missing)}};
            {timeout, _Missing, Got} -> assemble(States, Got);
            Done -> Done
        end
    after
        unalias(Alias),
        flush_alias(Alias)
    end.

%% @doc 包成 beamai_privacy_mask 的识别器函数
-spec detector(pid()) -> fun(([binary()]) -> [[beamai_privacy_mask:span()]] | {error, term()}).
detector(Server) ->
    fun(Texts) ->
        case detect(Server, Texts) of
            {ok, R} -> R;
            {error, _} = E -> E
        end
    end.

%%====================================================================
%% gen_server
%%====================================================================

init(Opts0) ->
    Opts = maps:merge(?DEFAULTS, Opts0),
    case maps:find(chat_fun, Opts) of
        {ok, F} when is_function(F, 2) ->
            {ok, #st{opts = Opts, chat_fun = F}};
        _ ->
            case maps:find(url, Opts) of
                {ok, Url} when is_binary(Url); is_list(Url) ->
                    {ok, #st{opts = Opts, chat_fun = fun ?MODULE:http_chat/2}};
                _ ->
                    {stop, {missing_option, url}}
            end
    end.

handle_call({submit, Texts, Alias}, _From, St0) ->
    {States, St1} = lists:mapfoldl(fun(T, S) -> submit(T, Alias, S) end, St0, Texts),
    {reply, {maps:get(deadline_ms, St1#st.opts), States}, maybe_start(St1)};
handle_call(_Req, _From, St) ->
    {reply, {error, unknown_call}, St}.

handle_cast(_Msg, St) -> {noreply, St}.

handle_info({?MODULE, done, MRef, Result}, #st{workers = Ws} = St) ->
    case maps:take(MRef, Ws) of
        {{_Pid, Key}, Ws1} ->
            demonitor(MRef, [flush]),
            {noreply, maybe_start(finish(Key, Result, St#st{workers = Ws1}))};
        error ->
            {noreply, St}
    end;
handle_info({'DOWN', MRef, process, _Pid, Reason}, #st{workers = Ws} = St) ->
    case maps:take(MRef, Ws) of
        {{_, Key}, Ws1} ->
            {noreply, maybe_start(finish(Key, {error, {worker_down, Reason}}, St#st{workers = Ws1}))};
        error ->
            {noreply, St}
    end;
handle_info(_Msg, St) ->
    {noreply, St}.

terminate(_Reason, #st{workers = Ws}) ->
    [exit(Pid, kill) || {Pid, _} <- maps:values(Ws)],
    ok.

%%====================================================================
%% 内部 - 排队与等待
%%====================================================================

submit(Text, Alias, #st{cache = Cache, pending = Pending, todo = Todo} = St) ->
    Key = cache_key(Text),
    case maps:find(Key, Cache) of
        {ok, Spans} -> {{done, Spans}, St};
        error ->
            case maps:find(Key, Pending) of
                {ok, Waiters} ->
                    {{pending, Key}, St#st{pending = Pending#{Key => [Alias | Waiters]}}};
                error ->
                    {{pending, Key}, St#st{pending = Pending#{Key => [Alias]},
                                           todo = queue:in({Key, Text}, Todo)}}
            end
    end.

%% 有空位（运行中的少于 concurrency）就从队头起新的读取进程
maybe_start(#st{workers = Ws, todo = Todo, opts = Opts} = St) ->
    case map_size(Ws) < max(1, maps:get(concurrency, Opts)) andalso queue:out(Todo) of
        {{value, {Key, Text}}, Rest} ->
            Server = self(),
            #st{chat_fun = Chat} = St,
            Ref = make_ref(),
            {Pid, MRef} = spawn_monitor(fun() ->
                MR = receive {Ref, M} -> M end,
                Result = try read_text(Chat, Opts, Text)
                         catch C:R -> {error, {C, R}}
                         end,
                Server ! {?MODULE, done, MR, Result}
            end),
            Pid ! {Ref, MRef},
            maybe_start(St#st{workers = Ws#{MRef => {Pid, Key}}, todo = Rest});
        _ ->
            St
    end.

finish(Key, Result, #st{pending = Pending} = St) ->
    Waiters = maps:get(Key, Pending, []),
    [W ! {W, Key, Result} || W <- Waiters],
    St1 = St#st{pending = maps:remove(Key, Pending)},
    case Result of
        {ok, Spans} -> cache_put(Key, Spans, St1);
        {error, _} -> St1
    end.

cache_put(Key, Spans, #st{cache = Cache, cache_order = Order, opts = Opts} = St) ->
    Max = maps:get(cache_size, Opts),
    {Cache1, Order1} = evict(Cache#{Key => Spans}, queue:in(Key, Order), Max),
    St#st{cache = Cache1, cache_order = Order1}.

evict(Cache, Order, Max) when map_size(Cache) =< Max -> {Cache, Order};
evict(Cache, Order, Max) ->
    {{value, Old}, Rest} = queue:out(Order),
    evict(maps:remove(Old, Cache), Rest, Max).

collect(States, Alias, Until, Got) ->
    Missing = [K || {pending, K} <- States, not maps:is_key(K, Got)],
    case Missing of
        [] -> assemble(States, Got);
        _ ->
            Left = max(0, Until - erlang:monotonic_time(millisecond)),
            receive
                {Alias, Key, {error, _} = E} ->
                    case lists:member(Key, Missing) of
                        true -> E;
                        false -> collect(States, Alias, Until, Got)
                    end;
                {Alias, Key, {ok, Spans}} ->
                    collect(States, Alias, Until, Got#{Key => Spans})
            after Left ->
                %% 慢：没读完的交给调用方按 on_timeout 处理（empty = 这一次只靠规则），后台接着读
                {timeout, Missing, Got}
            end
    end.

assemble(States, Got) ->
    {ok, [case S of
              {done, Spans} -> Spans;
              {pending, K} -> maps:get(K, Got, [])
          end || S <- States]}.

flush_alias(Alias) ->
    receive {Alias, _, _} -> flush_alias(Alias)
    after 0 -> ok
    end.

%%====================================================================
%% 内部 - 读一段文字
%%====================================================================

%% 一段文字 ⇒ 片段表（分块逐块问模型；出错原样回错）
read_text(Chat, Opts, Text) ->
    read_chunks(chunks(Text, maps:get(chunk_chars, Opts)), Chat, Opts, Text, []).

read_chunks([], _Chat, _Opts, Text, Acc) ->
    {ok, spans_of(Text, lists:reverse(Acc))};
read_chunks([C | Rest], Chat, Opts, Text, Acc) ->
    case Chat(messages(C), Opts) of
        {ok, Content} -> read_chunks(Rest, Chat, Opts, Text, [{C, parse_entities(Content)} | Acc]);
        {error, _} = E -> E
    end.

%% @doc 缺省的模型调用：llama-server 的 OpenAI 兼容端点
-spec http_chat(list(), map()) -> {ok, binary()} | {error, term()}.
http_chat(Messages, Opts) ->
    Url = iolist_to_binary([string:trim(maps:get(url, Opts), trailing, "/"), <<"/v1/chat/completions">>]),
    Headers = case maps:find(api_key, Opts) of
                  {ok, K} when is_binary(K), K =/= <<>> -> [{<<"authorization">>, <<"Bearer ", K/binary>>}];
                  _ -> []
              end,
    case beamai_http:post_json(Url, chat_body(Messages, Opts),
                               #{timeout => maps:get(http_timeout, Opts), headers => Headers}) of
        {ok, Resp} -> chat_content(Resp);
        {error, _} = E -> E
    end.

%% @doc 识别请求的 `/v1/chat/completions' 请求体（宿主用自己的 HTTP 客户端时拿它，
%% 再把回复交给 chat_content/1）。Opts 认 `max_tokens'（缺省 256）与 `model'
-spec chat_body([map()], map()) -> map().
chat_body(Messages, Opts) ->
    Body = #{<<"messages">> => [#{<<"role">> => atom_to_binary(R), <<"content">> => C}
                                || #{role := R, content := C} <- Messages],
             <<"temperature">> => 0,
             <<"top_k">> => 1,
             <<"max_tokens">> => maps:get(max_tokens, Opts, 256),
             <<"stream">> => false,
             <<"response_format">> => #{<<"type">> => <<"json_schema">>,
                                        <<"json_schema">> => #{<<"name">> => <<"entities">>,
                                                               <<"strict">> => true,
                                                               <<"schema">> => schema()}},
             %% Qwen3 等混合推理模型：识别不需要想，关掉思考（--jinja 模板认这个）
             <<"chat_template_kwargs">> => #{<<"enable_thinking">> => false}},
    case maps:find(model, Opts) of
        {ok, Model} when is_binary(Model), Model =/= <<>> -> Body#{<<"model">> => Model};
        _ -> Body
    end.

%% @doc 解码后的回复 ⇒ {ok, 正文} | {error, {bad_response, _}}
-spec chat_content(term()) -> {ok, binary()} | {error, term()}.
chat_content(#{<<"choices">> := [#{<<"message">> := #{<<"content">> := Content}} | _]}) when is_binary(Content) ->
    {ok, strip_think(Content)};
chat_content(Other) ->
    {error, {bad_response, Other}}.

%% 有的模板 / 服务版本会把空的思考块留在正文里
strip_think(Content) ->
    case re:run(Content, <<"^\\s*<think>.*?</think>\\s*">>, [dotall, {capture, first, index}]) of
        {match, [{0, L}]} -> binary:part(Content, L, byte_size(Content) - L);
        _ -> Content
    end.

%%====================================================================
%% 纯函数部分
%%====================================================================

%% @doc 模型找的两类（规则管不到的）
-spec kinds() -> [binary()].
kinds() -> [<<"PERSON">>, <<"ADDRESS">>].

%% @doc 输出的 JSON Schema（llama-server 编成语法约束）
-spec schema() -> map().
schema() ->
    #{<<"type">> => <<"object">>,
      <<"properties">> =>
          #{<<"entities">> =>
                #{<<"type">> => <<"array">>,
                  <<"items">> => #{<<"type">> => <<"object">>,
                                   <<"properties">> => #{<<"text">> => #{<<"type">> => <<"string">>},
                                                         <<"type">> => #{<<"type">> => <<"string">>,
                                                                         <<"enum">> => kinds()}},
                                   <<"required">> => [<<"text">>, <<"type">>]}}},
      <<"required">> => [<<"entities">>]}.

system_prompt() ->
    unicode:characters_to_binary(
      ["你是隐私信息识别器。找出用户文本里出现的所有真实人名(PERSON)和具体地址(ADDRESS)。",
       "text 必须是原文里一字不差的片段;不要改写、不要补全;没有就返回空数组。只输出 JSON。\n",
       "PERSON 只算具体某个人的姓名或称呼(如「王建国」「小王」「John Smith」);城市、国家、公司、产品、软件、日期都不算。\n",
       "ADDRESS 只算能找到具体位置的地址,整段摘出(如「北京市朝阳区建国路88号」);只有城市或区名(「成都」「杭州」)不算。"]).

%% 两个示例（实验里决定性的一条：没有示例时 0.6B 把城市 / 软件 / 整句都当成实体）。
%% ⚠ 试过加第三组，52 段题库上查准 0.889 ⇒ 0.788，退回两组。
shots() ->
    U = fun unicode:characters_to_binary/1,
    [#{role => user, content => U("请联系上海市徐汇区漕溪北路28号的赵敏,她周一在。")},
     #{role => assistant,
       content => U("{\"entities\":[{\"text\":\"上海市徐汇区漕溪北路28号\",\"type\":\"ADDRESS\"},"
                    "{\"text\":\"赵敏\",\"type\":\"PERSON\"}]}")},
     #{role => user, content => U("我们下个月去成都,用 Redis 做缓存。")},
     #{role => assistant, content => <<"{\"entities\":[]}">>}].

%% @doc 一段文字 ⇒ 对话消息
-spec messages(binary()) -> [map()].
messages(Text) ->
    [#{role => system, content => system_prompt()} | shots()] ++ [#{role => user, content => Text}].

%% @doc 模型输出 ⇒ [#{text, kind}]；解不出 / 形状不对 ⇒ []（截断的 JSON 等，当这一块没找到）
-spec parse_entities(binary()) -> [#{text := binary(), kind := binary()}].
parse_entities(Content) ->
    try json:decode(Content) of
        #{<<"entities">> := Es} when is_list(Es) ->
            [#{text => string:trim(T), kind => K}
             || #{<<"text">> := T, <<"type">> := K} <- Es, is_binary(T), lists:member(K, kinds())];
        _ -> []
    catch _:_ -> []
    end.

stop_words() ->
    [unicode:characters_to_binary(W) || W <-
        ["我", "你", "他", "她", "它", "我们", "你们", "他们", "她们", "用户", "客户", "对方", "大家",
         "本人", "某人", "有人", "今天", "明天", "昨天", "前天", "后天", "上午", "下午", "晚上", "中午",
         "早上", "今年", "明年", "去年", "周一", "周二", "周三", "周四", "周五", "周六", "周日", "周末",
         "星期一", "星期二", "星期三", "星期四", "星期五", "星期六", "星期日", "星期天",
         "monday", "tuesday", "wednesday", "thursday", "friday", "saturday", "sunday", "today",
         "tomorrow", "yesterday", "i", "you", "he", "she", "we", "they", "user", "customer"]].

%% 片段 Frag 能当实体吗（Chunk = 它所在的那一块原文）
keep_entity(Frag, Chunk) ->
    FL = beamai_privacy_text:char_count(Frag),
    CL = beamai_privacy_text:char_count(Chunk),
    FL >= 2
        andalso not lists:member(string:lowercase(Frag), stop_words())
        andalso re:run(Frag, <<"^[\\d\\s[:punct:]]+$">>) =:= nomatch
        %% 整块（或几乎整块）都被当成一个实体：那是模型没读懂，⛔ 遮整块
        andalso not (CL > 12 andalso FL >= 0.8 * CL).

%% @doc 原文 + [{块, 实体表}] ⇒ 片段（误报的丢掉；片段回**整段原文**找全部出现）
-spec spans_of(binary(), [{binary(), [map()]}]) -> [beamai_privacy_mask:span()].
spans_of(Whole, ChunkEntities) ->
    lists:usort([#{start => S, 'end' => S + L, kind => K, score => 1.0}
                 || {Chunk, Ents} <- ChunkEntities,
                    #{text := Frag, kind := K} <- Ents,
                    Frag =/= <<>>,
                    keep_entity(Frag, Chunk),
                    {S, L} <- binary:matches(Whole, Frag)]).

%% @doc 长文切块：尽量在段落 / 句子边界切，每块 ≤ Size 字符；块之间重叠 80 字符
%% （切在名字中间时另一块还看得到）
-spec chunks(binary(), pos_integer()) -> [binary()].
chunks(Text, Size) ->
    Chars = unicode:characters_to_list(Text),
    N = length(Chars),
    case N =< Size of
        true -> [Text];
        false -> chunk_loop(list_to_tuple(Chars), N, Size, 0, [])
    end.

chunk_loop(_T, N, _Size, Start, Acc) when Start >= N -> lists:reverse(Acc);
chunk_loop(T, N, Size, Start, Acc) ->
    Hard = min(N, Start + Size),
    Cut = case Hard =:= N of
              true -> Hard;
              false ->
                  case last_boundary(T, Start, Hard) of
                      B when B - Start > Size div 2 -> B + 1;
                      _ -> Hard
                  end
          end,
    Piece = unicode:characters_to_binary([element(I + 1, T) || I <- lists:seq(Start, Cut - 1)]),
    Next = case Cut =:= N of
               true -> Cut;
               false -> max(Start + 1, Cut - ?CHUNK_OVERLAP)
           end,
    chunk_loop(T, N, Size, Next, [Piece | Acc]).

%% [Start, Hard) 里最后一个句子 / 段落边界的下标（没有 ⇒ -1）
last_boundary(T, Start, Hard) ->
    last_boundary(T, Start, Hard - 1, Hard).

last_boundary(_T, Start, I, _Hard) when I < Start -> -1;
last_boundary(T, Start, I, Hard) ->
    C = element(I + 1, T),
    Boundary = lists:member(C, [$\n, 16#3002, $!, $?, 16#FF1B])
        orelse (C =:= $. andalso I + 1 < Hard andalso element(I + 2, T) =:= $\s),
    case Boundary of
        true -> I;
        false -> last_boundary(T, Start, I - 1, Hard)
    end.

%% @doc 正文 ⇒ SHA-256 十六进制（缓存只认它，⛔ 存正文）
-spec cache_key(binary()) -> binary().
cache_key(Text) -> binary:encode_hex(crypto:hash(sha256, Text), lowercase).
