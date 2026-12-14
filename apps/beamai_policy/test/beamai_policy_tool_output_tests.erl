-module(beamai_policy_tool_output_tests).

-include_lib("eunit/include/eunit.hrl").

-define(M, beamai_policy_tool_output).

cps(B) -> length(unicode:characters_to_list(B)).

%%====================================================================
%% 纯函数
%%====================================================================

truncate_noop_test() ->
    ?assertEqual(<<"abc">>, ?M:truncate_middle(<<"abc">>, 3)),
    ?assertEqual(<<"abc">>, ?M:truncate_middle(<<"abc">>, 10)).

truncate_within_budget_and_idempotent_test() ->
    S = iolist_to_binary([integer_to_binary(I rem 10) || I <- lists:seq(1, 1000)]),
    T = ?M:truncate_middle(S, 100),
    ?assert(cps(T) =< 100),
    ?assertNotEqual(nomatch, binary:match(T, <<"chars truncated">>)),
    %% 头尾都在
    ?assertEqual(binary:part(S, 0, 10), binary:part(T, 0, 10)),
    ?assertEqual(binary:part(S, 990, 10), binary:part(T, byte_size(T) - 10, 10)),
    ?assertEqual(T, ?M:truncate_middle(T, 100)).

truncate_tiny_budget_prefix_test() ->
    S = binary:copy(<<"x">>, 100),
    ?assertEqual(<<"xxxxx">>, ?M:truncate_middle(S, 5)),
    ?assertEqual(<<>>, ?M:truncate_middle(S, 0)).

truncate_cjk_does_not_split_test() ->
    S = binary:copy(<<"中文字符"/utf8>>, 500),
    T = ?M:truncate_middle(S, 50),
    ?assert(cps(T) =< 50),
    %% 合法 UTF-8（没劈开多字节字符）
    ?assert(is_list(unicode:characters_to_list(T))).

truncate_tokens_and_bytes_test() ->
    S = binary:copy(<<"中"/utf8>>, 2000),
    T = ?M:truncate_middle_tokens(S, 100),
    ?assert(beamai_policy_tokens:estimate_text(T) =< 100),
    ?assert(beamai_policy_tokens:estimate_text(T) > 50),
    B = ?M:truncate_middle_bytes(S, 300),
    ?assert(byte_size(B) =< 300),
    ?assertEqual(S, ?M:truncate_middle_tokens(S, 5000)).

format_truncated_test() ->
    S = iolist_to_binary(lists:join(<<"\n">>, lists:duplicate(100, <<"line of text">>))),
    F = ?M:format_truncated(S, #{max_chars => 200}),
    ?assertMatch(<<"[警告：输出过长已截断"/utf8, _/binary>>, F),
    ?assertNotEqual(nomatch, binary:match(F, <<"共 100 行"/utf8>>)),
    ?assertEqual(<<"short">>, ?M:format_truncated(<<"short">>, #{max_tokens => 100})).

%%====================================================================
%% filter
%%====================================================================

big() -> iolist_to_binary([<<"HEAD">>, binary:copy(<<"m">>, 20000), <<"TAIL-ERROR">>]).

cc(Filters, Tools) ->
    lists:foldl(fun(T, C) -> beamai_chat_client:add_tool(C, T) end,
                beamai_chat_client:new(#{}, Filters), Tools).

tool(Name, Value) ->
    #{name => Name, description => <<"t">>, parameters => #{},
      handler => fun(_A, _C) -> Value end}.

invoke(CC, Name) -> invoke(CC, Name, #{}).
invoke(CC, Name, Args) ->
    beamai_tool_executor:invoke(CC, Name, Args, beamai_context:new()).

filter_truncates_and_spills_test() ->
    Store = beamai_policy_kv_ets:new(),
    Self = self(),
    F = ?M:filter(#{max_chars => 500, store => Store,
                    on_truncate => fun(I) -> Self ! {truncated, I} end}),
    CC = cc([F], [tool(<<"cat">>, {ok, big()}), ?M:read_tool(Store)]),
    {ok, Out, _} = invoke(CC, <<"cat">>),
    ?assert(byte_size(Out) < 1000),
    ?assertNotEqual(nomatch, binary:match(Out, <<"HEAD">>)),
    ?assertNotEqual(nomatch, binary:match(Out, <<"TAIL-ERROR">>)),
    {match, [Id]} = re:run(Out, <<"id=(toolout_[^；]+)"/utf8>>, [unicode, {capture, [1], binary}]),
    receive {truncated, #{id := Id, tool := <<"cat">>}} -> ok after 1000 -> ?assert(false) end,
    %% 读回：第一段 + 下一段的 offset 提示
    {ok, Part, _} = invoke(CC, <<"read_tool_output">>, #{<<"id">> => Id, <<"limit">> => 10}),
    ?assertNotEqual(nomatch, binary:match(Part, <<"HEADmmmmmm">>)),
    ?assertNotEqual(nomatch, binary:match(Part, <<"offset 设为 10"/utf8>>)),
    %% 读回工具的结果本身不再被截（缺省 exclude）
    {ok, Whole, _} = invoke(CC, <<"read_tool_output">>,
                            #{<<"id">> => Id, <<"offset">> => <<"20000">>, <<"limit">> => 50000}),
    ?assertNotEqual(nomatch, binary:match(Whole, <<"已读到结尾"/utf8>>)),
    ?assertNotEqual(nomatch, binary:match(Whole, <<"TAIL-ERROR">>)),
    ok = beamai_policy_kv_ets:close(Store).

read_tool_not_found_test() ->
    Store = beamai_policy_kv_ets:new(),
    CC = cc([], [?M:read_tool(Store, #{name => <<"read_output">>})]),
    ?assertMatch({error, _}, invoke(CC, <<"read_output">>, #{<<"id">> => <<"nope">>})),
    ok = beamai_policy_kv_ets:close(Store).

small_result_untouched_test() ->
    F = ?M:filter(#{}),
    CC = cc([F], [tool(<<"t">>, {ok, #{a => 1}})]),
    ?assertMatch({ok, #{a := 1}, _}, invoke(CC, <<"t">>)).

spill_fun_and_crash_test() ->
    F1 = ?M:filter(#{max_chars => 100, spill => fun(#{tool := T}) -> <<"/tmp/", T/binary>> end}),
    {ok, O1, _} = invoke(cc([F1], [tool(<<"cat">>, {ok, big()})]), <<"cat">>),
    ?assertNotEqual(nomatch, binary:match(O1, <<"完整输出已保存到：/tmp/cat"/utf8>>)),
    F2 = ?M:filter(#{max_chars => 100, spill => fun(_) -> error(disk_full) end}),
    {ok, O2, _} = invoke(cc([F2], [tool(<<"cat">>, {ok, big()})]), <<"cat">>),
    ?assertEqual(nomatch, binary:match(O2, <<"完整输出"/utf8>>)),
    ?assert(byte_size(O2) < 400).

per_tool_and_exclude_test() ->
    F = ?M:filter(#{max_chars => 100, per_tool => #{<<"wide">> => #{max_chars => 5000}},
                    exclude => [<<"raw">>]}),
    CC = cc([F], [tool(<<"wide">>, {ok, big()}), tool(<<"raw">>, {ok, big()})]),
    {ok, W, _} = invoke(CC, <<"wide">>),
    ?assert(byte_size(W) > 4000 andalso byte_size(W) < 6000),
    {ok, R, _} = invoke(CC, <<"raw">>),
    ?assertEqual(big(), R).

takes_over_max_result_bytes_test() ->
    Capped = (tool(<<"capped">>, {ok, big()}))#{max_result_bytes => 1000},
    %% 不挂 filter：beamai 原语义，超限报错
    ?assertMatch({error, _}, invoke(cc([], [Capped]), <<"capped">>)),
    %% 挂了：截到字节上限以内，看得到头尾
    {ok, Out, _} = invoke(cc([?M:filter(#{})], [Capped]), <<"capped">>),
    ?assert(byte_size(Out) =< 1000),
    ?assertNotEqual(nomatch, binary:match(Out, <<"TAIL-ERROR">>)),
    %% 关掉接管：仍报错
    ?assertMatch({error, _},
                 invoke(cc([?M:filter(#{take_over_max_result_bytes => false})], [Capped]),
                        <<"capped">>)).

binary_error_truncated_test() ->
    Bad = tool(<<"bad">>, {error, big()}),
    {error, Reason} = invoke(cc([?M:filter(#{max_chars => 300})], [Bad]), <<"bad">>),
    Text = iolist_to_binary(io_lib:format("~p", [Reason])),
    ?assert(byte_size(Text) < 2000).

parts_pass_through_test() ->
    Parts = {parts, [#{type => text, text => big()}]},
    {ok, Out, _} = invoke(cc([?M:filter(#{max_chars => 100})], [tool(<<"p">>, {ok, Parts})]),
                          <<"p">>),
    ?assertEqual(Parts, Out).
