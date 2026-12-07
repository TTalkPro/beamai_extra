-module(beamai_privacy_filter_tests).

-include_lib("eunit/include/eunit.hrl").

-define(KEY, <<7:256>>).
-define(EMAIL, <<"zhang.san@corp.cn">>).

masker() ->
    {ok, M} = beamai_privacy:new(#{key => ?KEY}),
    M.

around(F) -> beamai_filter:hook(F, around_chat).

ph(Kind, V) -> beamai_privacy_placeholder:placeholder(?KEY, Kind, V).

request_masked_and_response_restored_test() ->
    M = masker(),
    F = beamai_privacy_filter:new(M),
    Ph = ph(<<"EMAIL">>, ?EMAIL),
    Msgs = [#{role => system, content => <<"owner ", ?EMAIL/binary>>},
            #{role => user, content => [#{type => text, text => <<"mail ", ?EMAIL/binary>>},
                                        #{type => image, source => #{url => <<"x@corp.cn.png">>}}]},
            #{role => assistant, content => null,
              tool_calls => [#{id => <<"call_1">>, type => function,
                               function => #{name => <<"send">>,
                                             arguments => <<"{\"to\":\"", ?EMAIL/binary, "\"}">>}}]},
            #{role => tool, tool_call_id => <<"call_1">>, name => <<"send">>,
              content => <<"sent to ", ?EMAIL/binary>>}],
    Self = self(),
    Next = fun(#{messages := Sent} = Req) ->
               Self ! {sent, Sent},
               #{response => beamai_chat_response:new(
                                #{content => <<"done: ", Ph/binary>>,
                                  tool_calls => [#{id => <<"c2">>, name => <<"send">>,
                                                   arguments => #{<<"to">> => Ph},
                                                   raw_arguments => <<"{\"to\":\"", Ph/binary, "\"}">>}],
                                  content_blocks => [#{type => thinking, thinking => <<"use ", Ph/binary>>,
                                                       signature => <<"sig">>},
                                                     #{type => text, text => Ph}],
                                  metadata => #{reasoning_content => <<"r ", Ph/binary>>}}),
                 context => maps:get(context, Req)}
           end,
    Resp = (around(F))(#{messages => Msgs, context => #{}, opts => #{}}, #{}, Next),
    Sent = receive {sent, S} -> S after 0 -> error(not_sent) end,
    Blob = term_to_binary(Sent),
    ?assertEqual(nomatch, binary:match(Blob, ?EMAIL)),
    %% 位置豁免：id / 工具名 / 图片部件不动
    [_, #{content := [_, Img]}, #{tool_calls := [TC]}, ToolMsg] = Sent,
    ?assertEqual(#{type => image, source => #{url => <<"x@corp.cn.png">>}}, Img),
    ?assertMatch(#{id := <<"call_1">>, function := #{name := <<"send">>}}, TC),
    ?assertEqual(<<"call_1">>, maps:get(tool_call_id, ToolMsg)),
    #{response := R} = Resp,
    ?assertEqual(<<"done: ", ?EMAIL/binary>>, maps:get(content, R)),
    [RTC] = maps:get(tool_calls, R),
    ?assertEqual(#{<<"to">> => ?EMAIL}, maps:get(arguments, RTC)),
    ?assertEqual(<<"{\"to\":\"", ?EMAIL/binary, "\"}">>, maps:get(raw_arguments, RTC)),
    %% 签名的思考块原样
    [Thinking, Text] = maps:get(content_blocks, R),
    ?assertEqual(<<"use ", Ph/binary>>, maps:get(thinking, Thinking)),
    ?assertEqual(?EMAIL, maps:get(text, Text)),
    ?assertEqual(<<"r ", ?EMAIL/binary>>, maps:get(reasoning_content, maps:get(metadata, R))).

unchanged_arguments_keep_bytes_test() ->
    M = masker(),
    Raw = <<"{ \"q\" : \"weather\" }">>,
    Msgs = [#{role => assistant, content => null,
              tool_calls => [#{id => <<"1">>, type => function,
                               function => #{name => <<"s">>, arguments => Raw}}]}],
    {ok, [#{tool_calls := [#{function := #{arguments := Out}}]}], []} =
        beamai_privacy_filter:mask_messages(M, Msgs),
    ?assertEqual(Raw, Out).

masking_is_stable_across_turns_test() ->
    M = masker(),
    Msgs = [#{role => user, content => <<"mail ", ?EMAIL/binary>>}],
    {ok, A, _} = beamai_privacy_filter:mask_messages(M, Msgs),
    {ok, B, _} = beamai_privacy_filter:mask_messages(M, Msgs),
    ?assertEqual(A, B).

blocked_throws_test() ->
    {ok, M} = beamai_privacy:new(#{key => ?KEY, actions => #{<<"API_KEY">> => block, default => mask}}),
    F = beamai_privacy_filter:new(M),
    Next = fun(_) -> error(must_not_call_model) end,
    Req = #{messages => [#{role => user, content => <<"sk-ant-abcdefghijklmnopqrstuvwx">>}], context => #{}, opts => #{}},
    ?assertThrow({privacy_blocked, [<<"API_KEY">>]}, (around(F))(Req, #{}, Next)).

detector_failure_throws_test() ->
    {ok, M} = beamai_privacy:new(#{key => ?KEY, detectors => [fun(_) -> {error, down} end]}),
    F = beamai_privacy_filter:new(M),
    Req = #{messages => [#{role => user, content => <<"hello there">>}], context => #{}, opts => #{}},
    ?assertThrow({privacy_failed, {detector_failed, down}},
                 (around(F))(Req, #{}, fun(_) -> error(must_not_call_model) end)).

chain_returns_error_test() ->
    {ok, M} = beamai_privacy:new(#{key => ?KEY, detectors => [fun(_) -> {error, down} end]}),
    F = beamai_privacy_filter:new(M),
    Terminal = fun(_) -> error(must_not_call_model) end,
    Req = #{messages => [#{role => user, content => <<"hello there">>}], context => beamai_context:new(), opts => #{}},
    ?assertMatch({error, {privacy_failed, _}}, beamai_filter_chain:run([F], around_chat, Terminal, Req)).

disabled_passes_through_but_restores_test() ->
    M = masker(),
    Ph = ph(<<"EMAIL">>, ?EMAIL),
    beamai_privacy_store:remember(maps:get(store, M), Ph, <<"EMAIL">>, ?EMAIL),
    F = beamai_privacy_filter:new(M, #{enabled => fun() -> false end}),
    Msgs = [#{role => user, content => ?EMAIL}],
    Next = fun(#{messages := Sent}) ->
               ?assertEqual(Msgs, Sent),
               #{response => #{content => Ph}, context => #{}}
           end,
    #{response := #{content := C}} = (around(F))(#{messages => Msgs, context => #{}, opts => #{}}, #{}, Next),
    ?assertEqual(?EMAIL, C).

on_masked_summary_test() ->
    M = masker(),
    Self = self(),
    F = beamai_privacy_filter:new(M, #{on_masked => fun(S) -> Self ! {summary, S} end}),
    Next = fun(_) -> #{response => #{content => <<"ok">>}, context => #{}} end,
    _ = (around(F))(#{messages => [#{role => user, content => ?EMAIL}], context => #{}, opts => #{}}, #{}, Next),
    receive {summary, [#{kind := <<"EMAIL">>, count := 1} = S]} ->
        ?assertNot(maps:is_key(value, S))
    after 0 -> error(no_summary)
    end.

token_transform_test() ->
    M = masker(),
    Ph = ph(<<"EMAIL">>, ?EMAIL),
    beamai_privacy_store:remember(maps:get(store, M), Ph, <<"EMAIL">>, ?EMAIL),
    Xf = beamai_filter:hook(beamai_privacy_filter:new(M), token_transform),
    Self = self(),
    Sink = fun(T, _Meta) -> Self ! {tok, T}, ok end,
    {Cb, Flush} = beamai_token_stream:wrap([Xf], Sink),
    Text = <<"mail ", Ph/binary, " now">>,
    [Cb(<<C>>, #{}) || <<C>> <= Text],
    ok = Flush(),
    ?assertEqual(<<"mail ", ?EMAIL/binary, " now">>, iolist_to_binary(drain())).

drain() ->
    receive {tok, T} -> [T | drain()]
    after 0 -> []
    end.

%% beamai 2.2.0：Anthropic 不认识的内容块以 `#{type := unknown, raw := map()}` 留在
%% content_blocks 里并原样回放。它是 provider 自己的字节（可能带签名），两侧都
%% **一个字节都不动**：请求侧不遮、响应侧不还原 —— 回放时 provider 拿回的就是它发出的。
unknown_content_blocks_pass_through_test() ->
    M = masker(),
    F = beamai_privacy_filter:new(M),
    Ph = ph(<<"EMAIL">>, ?EMAIL),
    ReqUnknown = #{type => unknown,
                   raw => #{<<"type">> => <<"server_tool_use">>,
                            <<"input">> => #{<<"q">> => Ph}}},
    Msgs = [#{role => user, content => <<"mail ", ?EMAIL/binary>>},
            #{role => assistant, content => <<"ok">>,
              content_blocks => [ReqUnknown, #{type => text, text => <<"ok">>}]}],
    {ok, Masked, _} = beamai_privacy_filter:mask_messages(M, Msgs),
    [#{content := UserOut}, #{content_blocks := [ReqOut, _]}] = Masked,
    ?assertEqual(nomatch, binary:match(UserOut, ?EMAIL)),
    ?assertEqual(ReqUnknown, ReqOut),
    RespUnknown = #{type => unknown,
                    raw => #{<<"type">> => <<"web_search_tool_result">>,
                             <<"content">> => [#{<<"text">> => Ph}]}},
    Next = fun(Req) ->
               #{response => beamai_chat_response:new(
                                #{content => Ph,
                                  content_blocks => [RespUnknown, #{type => text, text => Ph}]}),
                 context => maps:get(context, Req)}
           end,
    #{response := R} = (around(F))(#{messages => Msgs, context => #{}, opts => #{}}, #{}, Next),
    [RespOut, Text] = maps:get(content_blocks, R),
    ?assertEqual(RespUnknown, RespOut),
    %% 旁边的 text 块照常还原
    ?assertEqual(?EMAIL, maps:get(text, Text)).
