%%%-------------------------------------------------------------------
%%% @doc beamai_mcp_adapter 单元测试
%%%
%%% 测试 MCP 工具到 beamai_agent 工具的转换功能。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_mcp_adapter_test).

-include_lib("eunit/include/eunit.hrl").
-include("beamai_mcp.hrl").

%%====================================================================
%% 测试 Fixtures
%%====================================================================

setup() ->
    ok.

cleanup(_) ->
    ok.

%%====================================================================
%% 测试：基础转换
%%====================================================================

basic_conversion_test_() ->
    {setup,
     fun setup/0,
     fun cleanup/1,
     [
      {"convert MCP tool to agent tool", fun test_basic_conversion/0},
      {"convert batch MCP tools", fun test_batch_conversion/0}
     ]}.

test_basic_conversion() ->
    %% 创建测试 MCP 工具
    McpTool = #mcp_tool{
        name = <<"test_tool">>,
        description = <<"A test tool">>,
        input_schema = #{
            <<"type">> => <<"object">>,
            <<"properties">> => #{
                <<"arg1">> => #{<<"type">> => <<"string">>}
            }
        },
        handler = fun(#{<<"arg1">> := Val}) ->
            {ok, [#{<<"type">> => <<"text">>, <<"text">> => <<"Result: ", Val/binary>>}]}
        end
    },

    %% 转换
    AgentTool = beamai_mcp_adapter:mcp_tool_to_beamai_tool(McpTool),

    %% 验证字段
    ?assertEqual(<<"test_tool">>, maps:get(name, AgentTool)),
    ?assertEqual(<<"A test tool">>, maps:get(description, AgentTool)),
    Parameters = maps:get(parameters, AgentTool),
    ?assertEqual(#{type => string, required => false},
                 maps:get(<<"arg1">>, Parameters)),
    %% MCP 的 inputSchema 原样作为 input_schema，beamai 原样发给模型
    ?assertEqual(McpTool#mcp_tool.input_schema, maps:get(input_schema, AgentTool)),
    ?assertMatch(#{parameters := #{<<"type">> := <<"object">>,
                                   <<"properties">> := #{<<"arg1">> := #{<<"type">> := <<"string">>}}}},
                 beamai_tool:to_tool_spec(AgentTool)),
    ?assert(is_function(maps:get(handler, AgentTool))),

    %% 测试 handler
    Handler = maps:get(handler, AgentTool),
    ?assertEqual({ok, <<"Result: value">>},
                 Handler(#{<<"arg1">> => <<"value">>})),

    ok.

test_batch_conversion() ->
    %% 创建多个 MCP 工具
    McpTools = [
        #mcp_tool{
            name = <<"tool1">>,
            description = <<"Tool 1">>,
            input_schema = #{},
            handler = fun(_) -> {ok, [beamai_mcp_types:text_content(<<"OK1">>)]} end
        },
        #mcp_tool{
            name = <<"tool2">>,
            description = <<"Tool 2">>,
            input_schema = #{},
            handler = fun(_) -> {ok, [beamai_mcp_types:text_content(<<"OK2">>)]} end
        }
    ],

    %% 批量转换
    AgentTools = beamai_mcp_adapter:mcp_tools_to_beamai_tools(McpTools),

    %% 验证
    ?assertEqual(2, length(AgentTools)),
    [Tool1, Tool2] = AgentTools,
    ?assertEqual(<<"tool1">>, maps:get(name, Tool1)),
    ?assertEqual(<<"tool2">>, maps:get(name, Tool2)),

    ok.

%%====================================================================
%% 测试：Handler 适配
%%====================================================================

handler_adaptation_test_() ->
    {setup,
     fun setup/0,
     fun cleanup/1,
     [
      {"adapt successful handler", fun test_successful_handler/0},
      {"adapt error handler", fun test_error_handler/0},
      {"adapt handler with multiple contents", fun test_multiple_contents/0}
     ]}.

test_successful_handler() ->
    %% MCP handler 返回成功
    McpHandler = fun(_) ->
        {ok, [#{<<"type">> => <<"text">>, <<"text">> => <<"Success">>}]}
    end,

    %% 适配
    AgentHandler = beamai_mcp_adapter:adapt_handler(McpHandler),

    %% 调用
    ?assertEqual({ok, <<"Success">>}, AgentHandler(#{})),

    ok.

test_error_handler() ->
    %% MCP handler 返回错误
    McpHandler = fun(_) ->
        {error, #{<<"message">> => <<"Something went wrong">>}}
    end,

    %% 适配
    AgentHandler = beamai_mcp_adapter:adapt_handler(McpHandler),

    %% 调用
    ?assertEqual({error, <<"Error: Something went wrong">>},
                 AgentHandler(#{})),

    ok.

test_multiple_contents() ->
    %% MCP handler 返回多个内容
    McpHandler = fun(_) ->
        {ok, [
            #{<<"type">> => <<"text">>, <<"text">> => <<"First">>},
            #{<<"type">> => <<"text">>, <<"text">> => <<"Second">>},
            #{<<"type">> => <<"image">>, <<"data">> => <<"base64...">>}  %% 应该被忽略
        ]}
    end,

    %% 适配
    AgentHandler = beamai_mcp_adapter:adapt_handler(McpHandler),

    %% 调用
    ?assertEqual({ok, <<"First\nSecond">>}, AgentHandler(#{})),

    ok.

%%====================================================================
%% 测试：内容提取
%%====================================================================

content_extraction_test_() ->
    {setup,
     fun setup/0,
     fun cleanup/1,
     [
      {"extract text from contents", fun test_extract_text/0},
      {"extract from empty contents", fun test_empty_contents/0},
      {"extract from mixed contents", fun test_mixed_contents/0},
      {"extract successful tool result", fun test_successful_tool_result/0},
      {"extract failed tool result", fun test_failed_tool_result/0},
      {"extract non-content tool result", fun test_non_content_tool_result/0}
     ]}.

test_extract_text() ->
    Contents = [
        #{<<"type">> => <<"text">>, <<"text">> => <<"Hello">>},
        #{<<"type">> => <<"text">>, <<"text">> => <<"World">>}
    ],

    Result = beamai_mcp_adapter:extract_text_from_contents(Contents),
    ?assertEqual(<<"Hello\nWorld">>, Result),

    ok.

test_empty_contents() ->
    Result = beamai_mcp_adapter:extract_text_from_contents([]),
    ?assertEqual(<<"No content returned">>, Result),

    ok.

test_mixed_contents() ->
    Contents = [
        #{<<"type">> => <<"text">>, <<"text">> => <<"Text content">>},
        #{<<"type">> => <<"image">>, <<"data">> => <<"...">>},
        #{<<"type">> => <<"resource">>, <<"uri">> => <<"file://...">>}
    ],

    Result = beamai_mcp_adapter:extract_text_from_contents(Contents),
    ?assertEqual(<<"Text content">>, Result),

    ok.

test_successful_tool_result() ->
    Result = beamai_mcp_adapter:extract_content(#{
        <<"isError">> => false,
        <<"content">> => [#{<<"type">> => <<"text">>, <<"text">> => <<"Done">>}]
    }),
    ?assertEqual(<<"Done">>, Result).

%% isError 在 MCP 结果里必须优先于 content 判断，否则工具失败会被模型
%% 当成正常输出。
test_failed_tool_result() ->
    Result = beamai_mcp_adapter:extract_content(#{
        <<"isError">> => true,
        <<"content">> => [#{<<"type">> => <<"text">>, <<"text">> => <<"file not found">>}]
    }),
    ?assertEqual(<<"Error: file not found">>, Result).

test_non_content_tool_result() ->
    %% 没有 content 的 map 保留其 JSON 形状，调用方还能看到服务端额外字段。
    ?assertEqual(<<"{}">>, beamai_mcp_adapter:extract_content(#{})).

%%====================================================================
%% 测试：错误格式化
%%====================================================================

error_formatting_test_() ->
    {setup,
     fun setup/0,
     fun cleanup/1,
     [
      {"format MCP error", fun test_format_mcp_error/0},
      {"format binary error", fun test_format_binary_error/0},
      {"format atom error", fun test_format_atom_error/0},
      {"format term error", fun test_format_term_error/0}
     ]}.

test_format_mcp_error() ->
    Error = #{
        <<"code">> => -32002,
        <<"message">> => <<"Resource not found">>
    },

    Result = beamai_mcp_adapter:format_error(Error),
    ?assertEqual(<<"Error [-32002]: Resource not found">>, Result),

    ok.

test_format_binary_error() ->
    Error = <<"Something failed">>,
    Result = beamai_mcp_adapter:format_error(Error),
    ?assertEqual(<<"Error: Something failed">>, Result),

    ok.

test_format_atom_error() ->
    Error = timeout,
    Result = beamai_mcp_adapter:format_error(Error),
    ?assertEqual(<<"Error: timeout">>, Result),

    ok.

test_format_term_error() ->
    Error = {error, some_reason},
    Result = beamai_mcp_adapter:format_error(Error),
    ?assert(is_binary(Result)),
    ?assert(binary:match(Result, <<"Error:">>) =/= nomatch),

    ok.

%%====================================================================
%% 测试：input_schema 透传与放行优先校验（beamai designs/tool_schema_unify.md）
%%====================================================================

input_schema_test_() ->
    Schema = #{<<"type">> => <<"object">>,
               <<"properties">> => #{
                   <<"loc">> => #{<<"type">> => <<"object">>,
                                  <<"properties">> => #{<<"city">> => #{<<"type">> => <<"string">>}},
                                  <<"required">> => [<<"city">>]},
                   <<"days">> => #{<<"type">> => <<"integer">>, <<"minimum">> => 1},
                   <<"alt">> => #{<<"anyOf">> => [#{<<"type">> => <<"string">>}]}},
               <<"required">> => [<<"loc">>]},
    McpTool = #mcp_tool{name = <<"weather">>, description = <<"w">>, input_schema = Schema,
                        handler = fun(Args) ->
                                      {ok, [#{<<"type">> => <<"text">>,
                                              <<"text">> => iolist_to_binary(json:encode(Args))}]}
                                  end},
    Tool = beamai_mcp_adapter:mcp_tool_to_beamai_tool(McpTool),
    [
     {"有损 parameters 也保留嵌套属性（原来读错 map 全丢）",
      ?_assertMatch(#{<<"loc">> := #{properties := #{<<"city">> := #{type := string}}}},
                    maps:get(parameters, Tool))},
     {"带必需参数的 MCP 工具：合法调用执行 handler（参数原样）",
      ?_assertMatch({ok, _},
                    beamai_tool:invoke(Tool, #{<<"loc">> => #{<<"city">> => <<"bj">>},
                                               <<"days">> => 2, <<"alt">> => 5}))},
     {"缺嵌套必需参数：执行前拦下，报点路径",
      fun() ->
          {error, Reason} = beamai_tool:invoke(Tool, #{<<"loc">> => #{}}),
          ?assertMatch(#{errors := [<<"缺少必需参数: loc.city"/utf8>>]}, Reason)
      end},
     {"MCP 参数不强转：\"2\" 对 integer 报错而不是悄悄改",
      fun() ->
          {error, Reason} = beamai_tool:invoke(Tool, #{<<"loc">> => #{<<"city">> => <<"x">>},
                                                       <<"days">> => <<"2">>}),
          ?assertMatch(#{reason := invalid_tool_args}, Reason)
      end}
    ].

%%====================================================================
%% 测试：工具名清洗（provider 规则 ^[a-zA-Z0-9_-]{1,64}$）
%%====================================================================

%% 模拟 MCP client 侧的工具：handler 闭包按**原名**调 server，这里把收到的名字回显
remote_tool(Name) ->
    #mcp_tool{name = Name, description = <<"d">>,
              input_schema = #{<<"type">> => <<"object">>},
              handler = fun(_Args) ->
                                {ok, [#{<<"type">> => <<"text">>, <<"text">> => Name}]}
                        end}.

name_sanitize_test_() ->
    [{"a.b/c → a_b_c，metadata 留原名，server 收到原名",
      fun() ->
          T = beamai_mcp_adapter:mcp_tool_to_beamai_tool(remote_tool(<<"a.b/c">>)),
          ?assertEqual(<<"a_b_c">>, maps:get(name, T)),
          ?assertEqual(#{mcp_name => <<"a.b/c">>}, maps:get(metadata, T)),
          Handler = maps:get(handler, T),
          ?assertEqual({ok, <<"a.b/c">>}, Handler(#{}))
      end},
     {"合法名字不动",
      ?_assertEqual(<<"ok-name_1">>,
                    maps:get(name, beamai_mcp_adapter:mcp_tool_to_beamai_tool(remote_tool(<<"ok-name_1">>))))},
     {"超 64 截断 + 6 位哈希",
      fun() ->
          Long = binary:copy(<<"x.">>, 50),
          N = maps:get(name, beamai_mcp_adapter:mcp_tool_to_beamai_tool(remote_tool(Long))),
          ?assertEqual(64, byte_size(N)),
          ?assert(beamai_tool:valid_name(N))
      end},
     {"全是非法字符 ⇒ tool_ + 哈希",
      ?_assertMatch(<<"tool_", _:6/binary>>, beamai_tool:sanitize_name(<<"查询"/utf8>>))},
     {"同一批撞名：改过名的加哈希，本来合法的不动",
      fun() ->
          Tools = beamai_mcp_adapter:mcp_tools_to_beamai_tools(
                    [remote_tool(<<"a_b">>), remote_tool(<<"a.b">>), remote_tool(<<"a/b">>)]),
          [N1, N2, N3] = [maps:get(name, T) || T <- Tools],
          ?assertEqual(<<"a_b">>, N1),
          ?assertMatch(<<"a_b_", _:6/binary>>, N2),
          ?assertMatch(<<"a_b_", _:6/binary>>, N3),
          ?assertNotEqual(N2, N3),
          ?assert(lists:all(fun beamai_tool:valid_name/1, [N1, N2, N3])),
          [_, T2, _] = Tools,
          ?assertEqual({ok, <<"a.b">>}, (maps:get(handler, T2))(#{}))
      end}].
