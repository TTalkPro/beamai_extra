-module(beamai_policy_tokens_tests).

-include_lib("eunit/include/eunit.hrl").

text_test() ->
    ?assertEqual(0, beamai_policy_tokens:estimate_text(<<>>)),
    ?assertEqual(0, beamai_policy_tokens:estimate_text(undefined)),
    ?assertEqual(1, beamai_policy_tokens:estimate_text(<<"abcd">>)),
    ?assertEqual(2, beamai_policy_tokens:estimate_text(<<"abcde">>)),
    %% 非 ASCII 每码点 1 个
    ?assertEqual(2, beamai_policy_tokens:estimate_text(<<"你好"/utf8>>)),
    ?assertEqual(3, beamai_policy_tokens:estimate_text(<<"你好ab"/utf8>>)),
    ?assertEqual(2, beamai_policy_tokens:estimate_text("你好")),
    ?assert(beamai_policy_tokens:estimate_text(#{a => 1}) > 0).

monotonic_test() ->
    A = beamai_policy_tokens:estimate_text(<<"hello">>),
    B = beamai_policy_tokens:estimate_text(<<"hello world, more text">>),
    ?assert(B >= A).

message_test() ->
    ?assertEqual(4 + 2, beamai_policy_tokens:estimate_message(
                          #{role => user, content => <<"你好"/utf8>>})),
    Img = beamai_policy_tokens:estimate_message(
            #{role => user, content => [#{type => image, data => binary:copy(<<"A">>, 100000)}]}),
    ?assertEqual(4 + 1844, Img),
    WithCall = beamai_policy_tokens:estimate_message(
                 #{role => assistant, content => null,
                   tool_calls => [#{id => <<"1">>, type => function,
                                    function => #{name => <<"read_file">>,
                                                  arguments => #{<<"path">> => <<"/tmp/x">>}}}]}),
    ?assert(WithCall > 4),
    ?assertEqual(4, beamai_policy_tokens:estimate_message(#{role => assistant, content => null})).

request_test() ->
    Msgs = [#{role => user, content => <<"abcd">>}],
    Base = beamai_policy_tokens:estimate_messages(Msgs),
    ?assertEqual(Base, beamai_policy_tokens:estimate_request(Msgs, #{})),
    More = beamai_policy_tokens:estimate_request(
             Msgs, #{system_prompts => [#{role => system, content => <<"abcdefgh">>}],
                     tools => [#{name => <<"t">>, description => <<"d">>}]}),
    ?assert(More > Base + 4).
