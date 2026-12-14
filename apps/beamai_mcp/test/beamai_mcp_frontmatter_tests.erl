%%%-------------------------------------------------------------------
%%% @doc SKILL.md frontmatter：写读往返、YAML 子集的边界（子集之外报错而不是猜）。
%%%-------------------------------------------------------------------
-module(beamai_mcp_frontmatter_tests).

-include_lib("eunit/include/eunit.hrl").

emit_and_parse_round_trip_test() ->
    Fm = #{<<"name">> => <<"git-workflow">>,
           <<"description">> => <<"提交前的检查: 带冒号、\"引号\"、# 井号\n和换行"/utf8>>,
           <<"license">> => <<"MIT">>,
           <<"metadata">> => #{<<"author">> => <<"acme">>, <<"version">> => <<"1.0">>,
                               <<"tags">> => [<<"a">>, <<"b">>]},
           <<"n">> => 3, <<"ratio">> => 0.5, <<"flag">> => true, <<"nothing">> => null,
           <<"odd key">> => 1},
    Text = <<(beamai_mcp_frontmatter:emit(Fm))/binary, "\n# 正文\n"/utf8>>,
    ?assertMatch(<<"---\nname: \"git-workflow\"\ndescription: ", _/binary>>, Text),
    ?assertEqual({ok, Fm}, beamai_mcp_frontmatter:parse(Text)),
    %% atom 键也写得出去，读回来是 binary 键
    ?assertEqual({ok, #{<<"name">> => <<"x">>, <<"description">> => <<"d">>}},
                 beamai_mcp_frontmatter:parse(
                   beamai_mcp_frontmatter:emit(#{name => <<"x">>, description => <<"d">>}))).

hand_written_subset_test() ->
    Yaml = <<"# 注释\n"
             "name: pdf-processing\n"
             "description: >-\n  Extract text\n  and tables.\n\n  Use when needed.\n"
             "license: Apache-2.0 # 行尾注释\n"
             "metadata:\n  author: example-org\n  version: \"1.0\"\n"
             "allowed-tools:\n  - Read\n  - Bash(git:*)\n"
             "flag: true\nn: 3\nratio: 0.5\nhalf: .5\nempty:\n"
             "single: 'it''s'\nlit: |\n  a\n  b\nkept: |-\n  x\n"
             "quoted: \"q\"  # 引号后的注释\n"/utf8>>,
    ?assertEqual({ok, #{<<"name">> => <<"pdf-processing">>,
                        <<"description">> => <<"Extract text and tables.\nUse when needed.">>,
                        <<"license">> => <<"Apache-2.0">>,
                        <<"metadata">> => #{<<"author">> => <<"example-org">>,
                                            <<"version">> => <<"1.0">>},
                        <<"allowed-tools">> => [<<"Read">>, <<"Bash(git:*)">>],
                        <<"flag">> => true, <<"n">> => 3, <<"ratio">> => 0.5,
                        <<"half">> => 0.5, <<"empty">> => null,
                        <<"single">> => <<"it's">>, <<"lit">> => <<"a\nb\n">>,
                        <<"kept">> => <<"x">>, <<"quoted">> => <<"q">>}},
                 beamai_mcp_frontmatter:parse_yaml(Yaml)),
    %% 值里的冒号不切开；list 可以与键同缩进；+ chomp 保留末尾换行
    ?assertEqual({ok, #{<<"description">> => <<"Use when: the user asks">>,
                        <<"tools">> => [<<"a">>, <<"b">>],
                        <<"keep">> => <<"x\n\n">>}},
                 beamai_mcp_frontmatter:parse_yaml(
                   <<"description: Use when: the user asks\ntools:\n- a\n- b\n"
                     "keep: |+\n  x\n\n">>)).

outside_subset_is_an_error_test_() ->
    [?_assertMatch({error, {frontmatter_unparsed, _, _}},
                   beamai_mcp_frontmatter:parse_yaml(Bad))
     || Bad <- [<<"a: &anchor x\n">>, <<"a: *alias\n">>, <<"a: !tag x\n">>,
                <<"a:\n  - k: v\n">>, <<"a: [x, y\n">>, <<"a: 1\na: 2\n">>,
                <<"just a line\n">>, <<"a: \"x\\q\"\n">>, <<"a: 'open\n">>,
                <<"a: x\n  continued\n">>, <<"a: \"x\" tail\n">>,
                <<"a: |9\n  x\n">>, <<16#ff, ": x\n">>]].

split_and_parse_edges_test() ->
    ?assertEqual(none, beamai_mcp_frontmatter:parse(<<"# 没有 frontmatter\n"/utf8>>)),
    ?assertEqual(none, beamai_mcp_frontmatter:parse(<<"---\nname: x\n">>)),
    ?assertEqual({ok, #{<<"name">> => <<"x">>, <<"description">> => <<"d">>}},
                 beamai_mcp_frontmatter:parse(
                   <<16#EF, 16#BB, 16#BF, "---\r\nname: x\r\ndescription: d\r\n---\r\n正文"/utf8>>)),
    ?assertEqual({ok, <<"name: x">>, <<"body">>},
                 beamai_mcp_frontmatter:split(<<"---\nname: x\n...\nbody">>)),
    %% 可以换成完整的解析器；结果的键统一成 binary
    ?assertEqual({ok, #{<<"name">> => <<"x">>}},
                 beamai_mcp_frontmatter:parse(<<"---\nname: x\n---\n">>,
                                              #{parse_yaml => fun(_) -> #{name => <<"x">>} end})),
    ?assertMatch({error, {frontmatter_unparsed, _, _}},
                 beamai_mcp_frontmatter:parse(<<"---\nname: x\n---\n">>,
                                              #{parse_yaml => fun(_) -> error(boom) end})).
