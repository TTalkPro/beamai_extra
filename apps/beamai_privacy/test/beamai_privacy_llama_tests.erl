-module(beamai_privacy_llama_tests).

-include_lib("eunit/include/eunit.hrl").

-define(U(S), unicode:characters_to_binary(S)).

%% 假模型：回答里摘出「赵敏」，并数一共被调了几次
fake_chat(Counter) ->
    fun(Messages, _Opts) ->
        counters:add(Counter, 1, 1),
        #{content := Text} = lists:last(Messages),
        case binary:match(Text, ?U("赵敏")) of
            nomatch -> {ok, <<"{\"entities\":[]}">>};
            _ -> {ok, ?U("{\"entities\":[{\"text\":\"赵敏\",\"type\":\"PERSON\"},{\"text\":\"周一\",\"type\":\"PERSON\"}]}")}
        end
    end.

detect_and_cache_test() ->
    C = counters:new(1, []),
    {ok, L} = beamai_privacy_llama:start(#{chat_fun => fake_chat(C)}),
    try
        Text = ?U("请把包裹交给赵敏，她周一在。赵敏的电话稍后给。"),
        {ok, [Spans, []]} = beamai_privacy_llama:detect(L, [Text, <<"nothing here">>]),
        %% 「周一」是时间词，被过滤；「赵敏」出现两次都找到
        ?assertEqual(2, length(Spans)),
        [?assertEqual(?U("赵敏"), binary:part(Text, S, E - S)) || #{start := S, 'end' := E} <- Spans],
        {ok, [Spans, []]} = beamai_privacy_llama:detect(L, [Text, <<"nothing here">>]),
        ?assertEqual(2, counters:get(C, 1))
    after
        beamai_privacy_llama:stop(L)
    end.

deadline_then_background_test() ->
    Slow = fun(_Msgs, _Opts) -> timer:sleep(300), {ok, ?U("{\"entities\":[{\"text\":\"赵敏\",\"type\":\"PERSON\"}]}")} end,
    {ok, L} = beamai_privacy_llama:start(#{chat_fun => Slow, deadline_ms => 50}),
    try
        Text = ?U("交给赵敏"),
        ?assertEqual({ok, [[]]}, beamai_privacy_llama:detect(L, [Text])),
        timer:sleep(400),
        ?assertMatch({ok, [[#{kind := <<"PERSON">>}]]}, beamai_privacy_llama:detect(L, [Text]))
    after
        beamai_privacy_llama:stop(L)
    end.

concurrency_test() ->
    Slow = fun(_Msgs, _Opts) -> timer:sleep(300), {ok, <<"{\"entities\":[]}">>} end,
    {ok, L} = beamai_privacy_llama:start(#{chat_fun => Slow, concurrency => 2, deadline_ms => 2000}),
    try
        T0 = erlang:monotonic_time(millisecond),
        ?assertEqual({ok, [[], []]}, beamai_privacy_llama:detect(L, [<<"text one">>, <<"text two">>])),
        %% 两段并行读：约 300 ms，而不是串行的 600 ms
        ?assert(erlang:monotonic_time(millisecond) - T0 < 550)
    after
        beamai_privacy_llama:stop(L)
    end.

per_call_deadline_test() ->
    Slow = fun(_Msgs, _Opts) -> timer:sleep(300), {ok, ?U("{\"entities\":[{\"text\":\"赵敏\",\"type\":\"PERSON\"}]}")} end,
    {ok, L} = beamai_privacy_llama:start(#{chat_fun => Slow, deadline_ms => 5000}),
    try
        T0 = erlang:monotonic_time(millisecond),
        ?assertEqual({ok, [[]]}, beamai_privacy_llama:detect(L, [?U("交给赵敏")], 50)),
        ?assert(erlang:monotonic_time(millisecond) - T0 < 250),
        ?assertMatch({ok, [[#{kind := <<"PERSON">>}]]}, beamai_privacy_llama:detect(L, [?U("交给赵敏")], 2000))
    after
        beamai_privacy_llama:stop(L)
    end.

on_timeout_error_test() ->
    Slow = fun(_Msgs, _Opts) -> timer:sleep(300), {ok, ?U("{\"entities\":[{\"text\":\"赵敏\",\"type\":\"PERSON\"}]}")} end,
    {ok, L} = beamai_privacy_llama:start(#{chat_fun => Slow, concurrency => 2}),
    try
        Texts = [?U("交给赵敏"), ?U("另一段")],
        ?assertEqual({error, {timeout, 2}},
                     beamai_privacy_llama:detect(L, Texts, #{deadline_ms => 50, on_timeout => error})),
        %% 缺省 empty：同旧行为
        ?assertEqual({ok, [[]]}, beamai_privacy_llama:detect(L, [?U("第三段文字")], #{deadline_ms => 20})),
        %% 后台续读进缓存 ⇒ 稍后重试直接放行
        timer:sleep(400),
        ?assertMatch({ok, [[#{kind := <<"PERSON">>}], []]},
                     beamai_privacy_llama:detect(L, Texts, #{deadline_ms => 50, on_timeout => error}))
    after
        beamai_privacy_llama:stop(L)
    end.

error_blocks_test() ->
    {ok, L} = beamai_privacy_llama:start(#{chat_fun => fun(_, _) -> {error, econnrefused} end}),
    try
        ?assertEqual({error, econnrefused}, beamai_privacy_llama:detect(L, [<<"some text">>])),
        {ok, M} = beamai_privacy:new(#{key => <<0:256>>, detectors => [beamai_privacy_llama:detector(L)]}),
        ?assertMatch({error, {detector_failed, econnrefused}}, beamai_privacy:mask_text(M, <<"some text">>))
    after
        beamai_privacy_llama:stop(L)
    end.

missing_url_test() ->
    process_flag(trap_exit, true),
    ?assertEqual({error, {missing_option, url}}, beamai_privacy_llama:start(#{})).

masker_integration_test() ->
    C = counters:new(1, []),
    {ok, L} = beamai_privacy_llama:start(#{chat_fun => fake_chat(C)}),
    try
        {ok, M} = beamai_privacy:new(#{key => <<0:256>>, zhname => false,
                                       detectors => [beamai_privacy_llama:detector(L)]}),
        {ok, #{text := T}} = beamai_privacy:mask_text(M, ?U("交给赵敏")),
        ?assertEqual(nomatch, binary:match(T, ?U("赵敏"))),
        ?assertEqual(?U("交给赵敏"), beamai_privacy:restore(M, T))
    after
        beamai_privacy_llama:stop(L)
    end.

parse_entities_test_() ->
    P = fun beamai_privacy_llama:parse_entities/1,
    [?_assertEqual([#{text => <<"Bob">>, kind => <<"PERSON">>}],
                   P(<<"{\"entities\":[{\"text\":\" Bob \",\"type\":\"PERSON\"},{\"text\":\"x\",\"type\":\"ORG\"}]}">>)),
     ?_assertEqual([], P(<<"{\"entities\":[{\"text\":\"Bo">>)),
     ?_assertEqual([], P(<<"[]">>))].

spans_of_filters_test() ->
    Whole = ?U("我们下个月去成都开会，顺便用 Redis 做缓存"),
    %% 整块都被当成实体 ⇒ 丢
    Ents = [#{text => Whole, kind => <<"ADDRESS">>}, #{text => ?U("我们"), kind => <<"PERSON">>},
            #{text => <<"12">>, kind => <<"PERSON">>}, #{text => ?U("不存在"), kind => <<"PERSON">>}],
    ?assertEqual([], beamai_privacy_llama:spans_of(Whole, [{Whole, Ents}])).

chunks_test() ->
    Sentence = ?U("这是一句话。"),
    Text = iolist_to_binary(lists:duplicate(300, Sentence)),
    Chunks = beamai_privacy_llama:chunks(Text, 800),
    ?assert(length(Chunks) > 1),
    [?assert(string:length(Ch) =< 800) || Ch <- Chunks],
    %% 切在句末
    [?assert(binary:longest_common_suffix([Ch, ?U("。")]) > 0) || Ch <- lists:droplast(Chunks)],
    ?assertEqual([<<"short">>], beamai_privacy_llama:chunks(<<"short">>, 800)).

chat_body_test() ->
    B = beamai_privacy_llama:chat_body(beamai_privacy_llama:messages(<<"x">>), #{model => <<"m">>}),
    ?assertMatch(#{<<"model">> := <<"m">>, <<"max_tokens">> := 256, <<"temperature">> := 0,
                   <<"response_format">> := #{<<"type">> := <<"json_schema">>},
                   <<"chat_template_kwargs">> := #{<<"enable_thinking">> := false}}, B),
    ?assertEqual(6, length(maps:get(<<"messages">>, B))),
    ?assertEqual({ok, <<"{}">>}, beamai_privacy_llama:chat_content(
        #{<<"choices">> => [#{<<"message">> => #{<<"content">> => <<"<think>\n\n</think>\n{}">>}}]})),
    ?assertMatch({error, {bad_response, _}}, beamai_privacy_llama:chat_content(#{})).

messages_shape_test() ->
    Ms = beamai_privacy_llama:messages(<<"x">>),
    ?assertEqual(6, length(Ms)),
    ?assertMatch(#{role := system}, hd(Ms)),
    ?assertEqual(#{role => user, content => <<"x">>}, lists:last(Ms)).

%% 真机：设了 BEAMAI_LLAMA_URL（如 http://127.0.0.1:8090）才跑
live_llama_test_() ->
    case os:getenv("BEAMAI_LLAMA_URL") of
        false -> [];
        Url ->
            {timeout, 120, fun() ->
                {ok, _} = application:ensure_all_started(beamai_core),
                {ok, L} = beamai_privacy_llama:start(#{url => list_to_binary(Url), deadline_ms => 60000}),
                try
                    Text = ?U("请联系北京市朝阳区建国路88号的王建国,他明天在。"),
                    {ok, [Spans]} = beamai_privacy_llama:detect(L, [Text]),
                    Found = [binary:part(Text, S, E - S) || #{start := S, 'end' := E} <- Spans],
                    io:format(user, "~nllama spans: ~ts~n", [lists:join(<<" | ">>, Found)]),
                    ?assert(lists:member(?U("王建国"), Found))
                after
                    beamai_privacy_llama:stop(L)
                end
            end}
    end.
