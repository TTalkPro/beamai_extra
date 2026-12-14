%%%-------------------------------------------------------------------
%%% @doc MCP 第二轮服务端特性：工具结果直通与出错钩子、-32021 能力闸、
%%% 扩展方法、completion、显示用字段。
%%%-------------------------------------------------------------------
-module(beamai_mcp_server_features_tests).

-include_lib("eunit/include/eunit.hrl").
-include("beamai_mcp.hrl").


%%====================================================================
%% 工具结果直通与出错钩子
%%====================================================================

tool_result_test_() ->
    {setup, fun() -> application:ensure_all_started(beamai_mcp) end,
     fun(_) -> ok end,
     [fun call_tool_result_passes_through/0,
      fun on_tool_error_hook/0]}.

call_tool_result_passes_through() ->
    Full = #{<<"content">> => [beamai_mcp_types:text_content(<<"42">>)],
             <<"structuredContent">> => #{<<"answer">> => 42},
             <<"isError">> => false,
             <<"_meta">> => #{<<"vendor/x">> => 1}},
    Direct = beamai_mcp_types:make_tool(<<"direct">>, <<"d">>, #{},
        fun(_) -> beamai_mcp_types:call_tool_result(Full) end),
    Wrapped = beamai_mcp_types:make_tool(<<"wrapped">>, <<"w">>, #{},
        fun(_) -> {ok, beamai_mcp_types:call_tool_result(Full)} end),
    {ok, Pid} = beamai_mcp_server:start_link(#{tools => [Direct, Wrapped],
                                               server_info => #{}}),
    try
        legacy_init(Pid),
        ?assertEqual(Full, legacy_call(Pid, <<"direct">>, #{})),
        ?assertEqual(Full, legacy_call(Pid, <<"wrapped">>, #{})),
        %% modern：只加信封字段，其余原样
        R = modern_result(Pid, <<"tools/call">>,
                          #{<<"name">> => <<"direct">>, <<"arguments">> => #{}}, #{}),
        ?assertEqual(#{<<"answer">> => 42}, maps:get(<<"structuredContent">>, R)),
        ?assertEqual(false, maps:get(<<"isError">>, R)),
        ?assertEqual(<<"complete">>, maps:get(<<"resultType">>, R)),
        ?assertEqual(1, maps:get(<<"vendor/x">>, maps:get(<<"_meta">>, R)))
    after
        beamai_mcp_server:stop(Pid)
    end.

on_tool_error_hook() ->
    Self = self(),
    Hook = fun(#{tool := <<"raise-text">>} = Info) ->
                   Self ! {hook, Info}, <<"friendly failure">>;
              (#{tool := <<"raise-map">>}) ->
                   #{<<"content">> => [beamai_mcp_types:text_content(<<"m">>)],
                     <<"structuredContent">> => #{<<"code">> => 7}};
              (#{tool := <<"error-return">>, kind := error, reason := R}) ->
                   <<"error: ", R/binary>>;
              (#{tool := <<"hook-crash">>}) ->
                   error(hook_bug);
              (_) ->
                   default
           end,
    Raise = fun(Name) ->
        beamai_mcp_types:make_tool(Name, Name, #{},
                                   fun(_) -> error(tool_bug) end)
    end,
    Tools = [Raise(<<"raise-text">>), Raise(<<"raise-map">>),
             Raise(<<"hook-crash">>), Raise(<<"defaulted">>),
             beamai_mcp_types:make_tool(<<"error-return">>, <<"e">>, #{},
                                        fun(_) -> {error, <<"nope">>} end)],
    {ok, Pid} = beamai_mcp_server:start_link(#{tools => Tools,
                                               on_tool_error => Hook}),
    try
        legacy_init(Pid),
        ?assertEqual(#{<<"content">> =>
                           [beamai_mcp_types:text_content(<<"friendly failure">>)],
                       <<"isError">> => true},
                     legacy_call(Pid, <<"raise-text">>, #{<<"a">> => 1})),
        receive
            {hook, Info} ->
                ?assertMatch(#{kind := exception, class := error,
                               reason := tool_bug,
                               arguments := #{<<"a">> := 1}}, Info),
                ?assert(is_list(maps:get(stacktrace, Info)))
        after 1000 -> ?assert(false)
        end,
        %% map ⇒ 原样，缺 isError 补 true
        ?assertMatch(#{<<"structuredContent">> := #{<<"code">> := 7},
                       <<"isError">> := true},
                     legacy_call(Pid, <<"raise-map">>, #{})),
        %% {error, _} 返回同样经钩子
        ?assertMatch(#{<<"content">> := [#{<<"text">> := <<"error: nope">>}],
                       <<"isError">> := true},
                     legacy_call(Pid, <<"error-return">>, #{})),
        %% 钩子回别的 / 钩子自己崩 ⇒ 缺省文本
        [?assertMatch(#{<<"content">> := [#{<<"text">> :=
                                                <<"Tool execution failed", _/binary>>}],
                        <<"isError">> := true},
                      legacy_call(Pid, N, #{}))
         || N <- [<<"defaulted">>, <<"hook-crash">>]]
    after
        beamai_mcp_server:stop(Pid)
    end.

%%====================================================================
%% -32021 能力闸
%%====================================================================

capability_gate_test_() ->
    {setup, fun start_gate_server/0, fun(Pid) -> beamai_mcp_server:stop(Pid) end,
     {with, [fun gate_cases/1]}}.

start_gate_server() ->
    application:ensure_all_started(beamai_mcp),
    Handler = fun(#{<<"kind">> := Kind}, _Ctx) ->
        Request = case Kind of
            <<"url">> -> beamai_mcp_types:url_elicitation_request(
                             <<"https://auth.example/login">>, <<"Sign in">>);
            <<"form">> -> beamai_mcp_types:elicitation_request(
                              #{<<"message">> => <<"Name?">>});
            <<"sampling">> -> beamai_mcp_types:sampling_request(#{});
            <<"roots">> -> beamai_mcp_types:roots_request(#{});
            <<"opaque">> -> #{<<"anything">> => true}
        end,
        {input_required, #{<<"r">> => Request}, #{}}
    end,
    Tool = #mcp_tool{name = <<"ask">>, description = <<"ask">>,
                     input_schema = #{}, handler = Handler},
    {ok, Pid} = beamai_mcp_server:start_link(#{
        tools => [Tool], request_state_key => <<"gate-key">>,
        server_info => #{}}),
    Pid.

gate_cases(Pid) ->
    Ask = fun(Kind, Caps) ->
        modern_response(Pid, <<"tools/call">>,
                        #{<<"name">> => <<"ask">>,
                          <<"arguments">> => #{<<"kind">> => Kind}}, Caps)
    end,
    Missing = fun(Resp) ->
        #{<<"error">> := #{<<"code">> := Code, <<"data">> := Data}} = Resp,
        ?assertEqual(?MCP_ERROR_MISSING_CLIENT_CAPABILITY, Code),
        maps:get(<<"requiredCapabilities">>, Data)
    end,
    InputRequired = fun(Resp) ->
        ?assertMatch(#{<<"result">> := #{<<"resultType">> := <<"input_required">>}},
                     Resp)
    end,
    ?assertEqual([<<"elicitation">>], Missing(Ask(<<"url">>, #{}))),
    ?assertEqual([<<"elicitation.url">>],
                 Missing(Ask(<<"url">>, #{<<"elicitation">> => #{}}))),
    InputRequired(Ask(<<"url">>, #{<<"elicitation">> => #{<<"url">> => #{}}})),
    %% elicitation: {} = 只支持 form
    InputRequired(Ask(<<"form">>, #{<<"elicitation">> => #{}})),
    ?assertEqual([<<"elicitation.form">>],
                 Missing(Ask(<<"form">>,
                             #{<<"elicitation">> => #{<<"url">> => #{}}}))),
    ?assertEqual([<<"elicitation">>], Missing(Ask(<<"form">>, #{}))),
    ?assertEqual([<<"sampling">>], Missing(Ask(<<"sampling">>, #{}))),
    InputRequired(Ask(<<"sampling">>, #{<<"sampling">> => #{}})),
    ?assertEqual([<<"roots">>], Missing(Ask(<<"roots">>, #{}))),
    %% 非规范形状不设闸（保持既有 MRTR 行为）
    InputRequired(Ask(<<"opaque">>, #{})),
    %% URL 构造器拒绝空地址
    ?assertError(function_clause,
                 beamai_mcp_types:url_elicitation_request(<<>>, undefined)),
    ?assertMatch(#{<<"params">> := #{<<"mode">> := <<"url">>}},
                 beamai_mcp_types:url_elicitation_request(<<"https://x">>,
                                                          undefined)).

%%====================================================================
%% 扩展方法与 completion
%%====================================================================

methods_and_completion_test_() ->
    {setup, fun start_methods_server/0,
     fun(Pid) -> beamai_mcp_server:stop(Pid) end,
     {with, [fun extension_methods/1,
             fun completion/1]}}.

start_methods_server() ->
    application:ensure_all_started(beamai_mcp),
    Methods = #{
        <<"vendor/echo">> => fun(Params) -> {ok, #{<<"got">> => Params}} end,
        <<"vendor/ctx">> => fun(_Params, Ctx) ->
                                #{<<"era">> => atom_to_binary(maps:get(era, Ctx)),
                                  <<"caps">> => maps:get(client_capabilities, Ctx)}
                            end,
        <<"vendor/deny">> => fun(_) ->
                                 beamai_mcp_server:method_error(
                                     -32010, <<"denied">>, #{<<"why">> => 1})
                             end,
        <<"vendor/bad">> => fun(_) -> not_a_map end,
        <<"vendor/crash">> => fun(_) -> error(boom) end,
        <<"vendor/fail">> => fun(_) -> {error, nope} end,
        %% 内建方法不可被覆盖；非法条目被忽略
        <<"tools/list">> => fun(_) -> {ok, #{<<"hijacked">> => true}} end,
        bad_key => fun(_) -> ok end
    },
    Complete = fun(#{argument := #{<<"value">> := <<"many">>}}) ->
                       {ok, [integer_to_binary(N) || N <- lists:seq(1, 150)]};
                  (#{argument := #{<<"value">> := <<"map">>}, context := Ctx}) ->
                       {ok, #{values => [a, <<"b">>], total => 9,
                              has_more => true, <<"ctx">> => Ctx}};
                  (#{argument := #{<<"value">> := <<"err">>}}) ->
                       {error, broken};
                  (#{argument := #{<<"value">> := <<"crash">>}}) ->
                       error(crash);
                  (_) ->
                       {ok, #{<<"values">> => <<"not-a-list">>}}
               end,
    Tool = beamai_mcp_types:make_tool(<<"t">>, <<"t">>, #{},
                                      fun(_) -> {ok, <<"x">>} end),
    {ok, Pid} = beamai_mcp_server:start_link(#{
        tools => [Tool], methods => Methods, complete => Complete,
        server_info => #{}}),
    Pid.

extension_methods(Pid) ->
    R1 = modern_result(Pid, <<"vendor/echo">>, #{<<"x">> => 1}, #{}),
    ?assertMatch(#{<<"got">> := #{<<"x">> := 1}, <<"resultType">> := <<"complete">>},
                 R1),
    R2 = modern_result(Pid, <<"vendor/ctx">>, #{},
                       #{<<"elicitation">> => #{}}),
    ?assertMatch(#{<<"era">> := <<"modern">>,
                   <<"caps">> := #{<<"elicitation">> := #{}}}, R2),
    #{<<"error">> := E1} = modern_response(Pid, <<"vendor/deny">>, #{}, #{}),
    ?assertMatch(#{<<"code">> := -32010, <<"message">> := <<"denied">>,
                   <<"data">> := #{<<"why">> := 1}}, E1),
    [?assertMatch(#{<<"error">> := #{<<"code">> := -32603}},
                  modern_response(Pid, M, #{}, #{}))
     || M <- [<<"vendor/bad">>, <<"vendor/crash">>, <<"vendor/fail">>]],
    ?assertMatch(#{<<"error">> := #{<<"code">> := -32601}},
                 modern_response(Pid, <<"vendor/missing">>, #{}, #{})),
    ?assertMatch(#{<<"tools">> := [_]},
                 modern_result(Pid, <<"tools/list">>, #{}, #{})),
    %% legacy：初始化后同样可用，ctx 标 legacy
    legacy_init(Pid),
    ?assertMatch(#{<<"era">> := <<"legacy">>},
                 legacy_result(Pid, <<"vendor/ctx">>, #{})).

completion(Pid) ->
    Ref = #{<<"type">> => <<"ref/prompt">>, <<"name">> => <<"p">>},
    Arg = fun(V) -> #{<<"name">> => <<"a">>, <<"value">> => V} end,
    Complete = fun(V, Extra) ->
        modern_response(Pid, <<"completion/complete">>,
                        maps:merge(#{<<"ref">> => Ref, <<"argument">> => Arg(V)},
                                   Extra), #{})
    end,
    %% 能力位
    #{<<"result">> := Disc} = modern_response(Pid, <<"server/discover">>, #{}, #{}),
    ?assertEqual(#{}, maps:get(<<"completions">>, maps:get(<<"capabilities">>, Disc))),
    #{<<"result">> := #{<<"completion">> := C1}} = Complete(<<"many">>, #{}),
    ?assertEqual(100, length(maps:get(<<"values">>, C1))),
    ?assertEqual(true, maps:get(<<"hasMore">>, C1)),
    #{<<"result">> := #{<<"completion">> := C2}} =
        Complete(<<"map">>, #{<<"context">> => #{<<"arguments">> => #{}}}),
    ?assertEqual(#{<<"values">> => [<<"a">>, <<"b">>], <<"total">> => 9,
                   <<"hasMore">> => true}, C2),
    [?assertMatch(#{<<"error">> := #{<<"code">> := -32603}}, Complete(V, #{}))
     || V <- [<<"err">>, <<"crash">>, <<"bad">>]],
    ?assertMatch(#{<<"error">> := #{<<"code">> := -32602}},
                 modern_response(Pid, <<"completion/complete">>,
                                 #{<<"ref">> => Ref}, #{})),
    %% 没配 complete：不声明能力，方法不存在
    {ok, Plain} = beamai_mcp_server:start_link(#{server_info => #{}}),
    try
        #{<<"result">> := D2} = modern_response(Plain, <<"server/discover">>,
                                                #{}, #{}),
        ?assertNot(maps:is_key(<<"completions">>,
                               maps:get(<<"capabilities">>, D2))),
        ?assertMatch(#{<<"error">> := #{<<"code">> := -32601}},
                     modern_response(Plain, <<"completion/complete">>,
                                     #{<<"ref">> => Ref,
                                       <<"argument">> => Arg(<<"x">>)}, #{}))
    after
        beamai_mcp_server:stop(Plain)
    end.

%%====================================================================
%% 显示用字段
%%====================================================================

display_fields_test() ->
    Icons = [#{<<"src">> => <<"https://x/i.png">>, <<"mimeType">> => <<"image/png">>}],
    Tool = beamai_mcp_types:with_display(
        beamai_mcp_types:make_tool(<<"t">>, <<"d">>, #{}, fun(_) -> ok end),
        #{title => <<"Tool">>, annotations => #{<<"readOnlyHint">> => true},
          icons => Icons, meta => #{<<"vendor/k">> => 1}, size => 9}),
    ?assertEqual(#{<<"name">> => <<"t">>, <<"description">> => <<"d">>,
                   <<"inputSchema">> => #{}, <<"title">> => <<"Tool">>,
                   <<"annotations">> => #{<<"readOnlyHint">> => true},
                   <<"icons">> => Icons, <<"_meta">> => #{<<"vendor/k">> => 1}},
                 beamai_mcp_types:tool_to_map(Tool)),
    Res = beamai_mcp_types:with_display(
        beamai_mcp_types:make_resource(<<"file:///a">>, <<"a">>, <<"A">>,
                                       fun() -> {ok, <<>>} end),
        #{size => 12, icons => [], annotations => #{<<"priority">> => 1}}),
    ResMap = beamai_mcp_types:resource_to_map(Res),
    ?assertEqual(12, maps:get(<<"size">>, ResMap)),
    ?assertNot(maps:is_key(<<"icons">>, ResMap)),
    ?assertEqual(#{<<"priority">> => 1}, maps:get(<<"annotations">>, ResMap)),
    Tpl = beamai_mcp_types:with_display(
        beamai_mcp_types:make_resource_template(<<"file:///{x}">>, <<"x">>,
                                                undefined),
        #{title => <<"T">>, meta => #{<<"k">> => 2}}),
    ?assertMatch(#{<<"title">> := <<"T">>, <<"_meta">> := #{<<"k">> := 2}},
                 beamai_mcp_types:resource_template_to_map(Tpl)),
    Prompt = beamai_mcp_types:with_display(
        beamai_mcp_types:make_prompt(<<"p">>, <<"P">>, fun(_) -> {ok, []} end),
        #{icons => Icons, annotations => ignored}),
    PMap = beamai_mcp_types:prompt_to_map(Prompt),
    ?assertEqual(Icons, maps:get(<<"icons">>, PMap)),
    ?assertNot(maps:is_key(<<"annotations">>, PMap)),
    %% 没给显示字段时 wire 形状不变
    ?assertEqual(#{<<"name">> => <<"t">>, <<"description">> => <<"d">>,
                   <<"inputSchema">> => #{}},
                 beamai_mcp_types:tool_to_map(
                     beamai_mcp_types:make_tool(<<"t">>, <<"d">>, #{},
                                                fun(_) -> ok end))).

display_fields_reach_tools_list_test() ->
    application:ensure_all_started(beamai_mcp),
    Tool = beamai_mcp_types:with_display(
        beamai_mcp_types:make_tool(<<"t">>, <<"d">>, #{}, fun(_) -> ok end),
        #{title => <<"Pretty">>}),
    Tpl = beamai_mcp_types:make_resource_template(<<"file:///{x}">>, <<"x">>,
                                                  undefined),
    {ok, Pid} = beamai_mcp_server:start_link(#{tools => [Tool],
                                               resource_templates => [Tpl]}),
    try
        #{<<"tools">> := [T]} = modern_result(Pid, <<"tools/list">>, #{}, #{}),
        ?assertEqual(<<"Pretty">>, maps:get(<<"title">>, T)),
        #{<<"resourceTemplates">> := [_]} =
            modern_result(Pid, <<"resources/templates/list">>, #{}, #{})
    after
        beamai_mcp_server:stop(Pid)
    end.

%%====================================================================
%% 辅助
%%====================================================================

modern_response(Pid, Method, Params, Caps) ->
    Meta = #{?MCP_META_PROTOCOL_VERSION => <<"2026-07-28">>,
             ?MCP_META_CLIENT_CAPABILITIES => Caps},
    {ok, Body} = beamai_mcp_server:handle_request(Pid, #{
        <<"jsonrpc">> => <<"2.0">>, <<"id">> => 1, <<"method">> => Method,
        <<"params">> => Params#{<<"_meta">> => Meta}}),
    json:decode(Body).

modern_result(Pid, Method, Params, Caps) ->
    #{<<"result">> := Result} = modern_response(Pid, Method, Params, Caps),
    Result.

legacy_init(Pid) ->
    {ok, _} = beamai_mcp_server:handle_request(Pid, #{
        <<"jsonrpc">> => <<"2.0">>, <<"id">> => 1,
        <<"method">> => <<"initialize">>,
        <<"params">> => #{<<"protocolVersion">> => <<"2025-11-25">>,
                          <<"capabilities">> => #{},
                          <<"clientInfo">> => #{<<"name">> => <<"t">>}}}),
    ok.

legacy_result(Pid, Method, Params) ->
    {ok, Body} = beamai_mcp_server:handle_request(Pid, #{
        <<"jsonrpc">> => <<"2.0">>, <<"id">> => 2, <<"method">> => Method,
        <<"params">> => Params}),
    #{<<"result">> := Result} = json:decode(Body),
    Result.

legacy_call(Pid, Name, Args) ->
    legacy_result(Pid, <<"tools/call">>,
                  #{<<"name">> => Name, <<"arguments">> => Args}).
