%%%-------------------------------------------------------------------
%%% @doc 数据模型、错误、路由、名片的单元测试
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_protocol_tests).

-include_lib("eunit/include/eunit.hrl").

%%====================================================================
%% types
%%====================================================================

task_state_roundtrip_test() ->
    [?assertEqual(S, beamai_a2a_types:binary_to_task_state(beamai_a2a_types:task_state_to_binary(S)))
     || S <- beamai_a2a_types:task_states()],
    ?assertEqual(<<"TASK_STATE_INPUT_REQUIRED">>, beamai_a2a_types:task_state_to_binary(input_required)),
    ?assertEqual(undefined, beamai_a2a_types:binary_to_task_state(<<"completed">>)),
    ?assertEqual(undefined, beamai_a2a_types:binary_to_task_state(<<"TASK_STATE_UNSPECIFIED">>)).

role_test() ->
    ?assertEqual(<<"ROLE_AGENT">>, beamai_a2a_types:role_to_binary(agent)),
    ?assertEqual(user, beamai_a2a_types:binary_to_role(<<"ROLE_USER">>)),
    ?assertEqual(undefined, beamai_a2a_types:binary_to_role(<<"user">>)).

timestamp_test() ->
    Ms = 1764671400123,
    Iso = beamai_a2a_types:timestamp_to_iso8601(Ms),
    ?assertEqual(<<"2025-12-02T10:30:00.123Z">>, Iso),
    ?assertEqual({ok, Ms}, beamai_a2a_types:iso8601_to_timestamp(Iso)),
    ?assertEqual({error, invalid_timestamp}, beamai_a2a_types:iso8601_to_timestamp(<<"nope">>)).

state_classes_test() ->
    ?assert(beamai_a2a_types:is_terminal_state(rejected)),
    ?assertNot(beamai_a2a_types:is_terminal_state(input_required)),
    ?assert(beamai_a2a_types:is_interrupted_state(auth_required)),
    ?assertNot(beamai_a2a_types:is_interrupted_state(working)).

%%====================================================================
%% convert
%%====================================================================

decode_message_strips_unknown_fields_test() ->
    In = #{<<"messageId">> => <<"m1">>, <<"role">> => <<"ROLE_USER">>,
           <<"parts">> => [#{<<"text">> => <<"hi">>, <<"kind">> => <<"text">>}],
           <<"extensions">> => [<<"urn:x">>], <<"bogus">> => 1},
    {ok, M} = beamai_a2a_convert:decode_message(In),
    ?assertEqual(#{<<"messageId">> => <<"m1">>, <<"role">> => <<"ROLE_USER">>,
                   <<"parts">> => [#{<<"text">> => <<"hi">>}],
                   <<"extensions">> => [<<"urn:x">>]}, M).

decode_part_test() ->
    ?assertMatch({ok, #{<<"raw">> := _, <<"mediaType">> := <<"image/png">>}},
                 beamai_a2a_convert:decode_part(#{<<"raw">> => base64:encode(<<1, 2, 3>>),
                                                  <<"mediaType">> => <<"image/png">>,
                                                  <<"filename">> => <<"a.png">>})),
    ?assertMatch({ok, #{<<"data">> := #{<<"k">> := 1}}},
                 beamai_a2a_convert:decode_part(#{<<"data">> => #{<<"k">> => 1}})),
    ?assertMatch({error, {invalid_params, _}}, beamai_a2a_convert:decode_part(#{<<"raw">> => <<"%%%">>})),
    ?assertMatch({error, {invalid_params, _}}, beamai_a2a_convert:decode_part(#{})),
    ?assertMatch({error, {invalid_params, _}},
                 beamai_a2a_convert:decode_part(#{<<"text">> => <<"a">>, <<"data">> => 1})).

decode_send_request_test() ->
    P = #{<<"message">> => beamai_a2a_convert:text_message(user, <<"x">>),
          <<"configuration">> => #{<<"historyLength">> => 3, <<"returnImmediately">> => true,
                                   <<"acceptedOutputModes">> => [<<"text/plain">>]},
          <<"tenant">> => <<"acme">>},
    {ok, R} = beamai_a2a_convert:decode_send_request(P),
    ?assertEqual(3, maps:get(history_length, R)),
    ?assertEqual(true, maps:get(return_immediately, R)),
    ?assertEqual(<<"acme">>, maps:get(tenant, R)),
    ?assertMatch({error, _}, beamai_a2a_convert:decode_send_request(
        P#{<<"configuration">> => #{<<"historyLength">> => -1}})).

encode_task_test() ->
    Snap = #{id => <<"t1">>, context_id => <<"c1">>, state => completed,
             status_message => undefined, status_timestamp => 0,
             history => [#{<<"n">> => I} || I <- [1, 2, 3]],
             artifacts => [#{<<"artifactId">> => <<"a">>, <<"parts">> => []}], metadata => #{}},
    Full = beamai_a2a_convert:encode_task(Snap),
    ?assertEqual(<<"TASK_STATE_COMPLETED">>, maps:get(<<"state">>, maps:get(<<"status">>, Full))),
    ?assertEqual(<<"1970-01-01T00:00:00.000Z">>, maps:get(<<"timestamp">>, maps:get(<<"status">>, Full))),
    ?assertEqual(3, length(maps:get(<<"history">>, Full))),
    ?assertNot(maps:is_key(<<"metadata">>, Full)),
    Trim = beamai_a2a_convert:encode_task(Snap, #{history_length => 2, include_artifacts => false}),
    ?assertEqual([#{<<"n">> => 2}, #{<<"n">> => 3}], maps:get(<<"history">>, Trim)),
    ?assertNot(maps:is_key(<<"artifacts">>, Trim)).

stream_response_test() ->
    Ev = beamai_a2a_convert:artifact_update(#{task_id => <<"t">>, context_id => <<"c">>,
                                              artifact => #{}, append => true, last_chunk => false}),
    ?assertEqual(#{<<"taskId">> => <<"t">>, <<"contextId">> => <<"c">>, <<"artifact">> => #{},
                   <<"append">> => true}, Ev),
    ?assertMatch(#{<<"artifactUpdate">> := _}, beamai_a2a_convert:stream_response(artifact_update, Ev)).

%%====================================================================
%% errors
%%====================================================================

jsonrpc_error_shape_test() ->
    E = beamai_a2a_errors:new(task_not_found, <<"Task not found">>, #{taskId => <<"t1">>}),
    Obj = beamai_a2a_errors:jsonrpc_error_object(E),
    ?assertEqual(-32001, maps:get(<<"code">>, Obj)),
    [Info] = maps:get(<<"data">>, Obj),
    ?assertEqual(<<"type.googleapis.com/google.rpc.ErrorInfo">>, maps:get(<<"@type">>, Info)),
    ?assertEqual(<<"TASK_NOT_FOUND">>, maps:get(<<"reason">>, Info)),
    ?assertEqual(<<"a2a-protocol.org">>, maps:get(<<"domain">>, Info)),
    ?assertEqual(#{<<"taskId">> => <<"t1">>}, maps:get(<<"metadata">>, Info)),
    Wire = json:decode(beamai_utils:encode_json(Obj)),
    ?assertEqual({a2a_error, task_not_found, <<"Task not found">>, #{<<"taskId">> => <<"t1">>}},
                 beamai_a2a_errors:from_jsonrpc(Wire)).

http_error_shape_test() ->
    E = beamai_a2a_errors:new(task_not_cancelable, <<"no">>),
    ?assertEqual(400, beamai_a2a_errors:http_status(E)),
    #{<<"error">> := B} = Body = beamai_a2a_errors:http_body(E),
    ?assertEqual(<<"FAILED_PRECONDITION">>, maps:get(<<"status">>, B)),
    ?assertEqual(400, maps:get(<<"code">>, B)),
    %% 同是 400，靠 ErrorInfo.reason 区分
    ?assertMatch({a2a_error, task_not_cancelable, <<"no">>, _}, beamai_a2a_errors:from_http(400, Body)),
    ?assertMatch({a2a_error, task_not_found, _, _}, beamai_a2a_errors:from_http(404, <<"x">>)).

error_table_test() ->
    Codes = [{task_not_found, -32001}, {task_not_cancelable, -32002},
             {push_notification_not_supported, -32003}, {unsupported_operation, -32004},
             {content_type_not_supported, -32005}, {invalid_agent_response, -32006},
             {extended_agent_card_not_configured, -32007}, {extension_support_required, -32008},
             {version_not_supported, -32009}],
    [begin
         ?assertEqual(C, beamai_a2a_errors:jsonrpc_code(T)),
         ?assertEqual(T, beamai_a2a_errors:type(
             beamai_a2a_errors:from_jsonrpc(#{<<"code">> => C, <<"message">> => <<>>})))
     end || {T, C} <- Codes].

%%====================================================================
%% REST 路由
%%====================================================================

rest_route_test() ->
    R = fun(M, P) -> beamai_a2a_rest:route(M, beamai_a2a_rest:split_path(P)) end,
    ?assertEqual({ok, send_message, #{}}, R(<<"POST">>, <<"/message:send">>)),
    ?assertEqual({ok, send_streaming_message, #{}}, R(<<"POST">>, <<"/message:stream">>)),
    ?assertEqual({ok, get_task, #{<<"id">> => <<"t1">>}}, R(<<"GET">>, <<"/tasks/t1">>)),
    ?assertEqual({ok, list_tasks, #{}}, R(<<"GET">>, <<"/tasks">>)),
    ?assertEqual({ok, cancel_task, #{<<"id">> => <<"t1">>}}, R(<<"POST">>, <<"/tasks/t1:cancel">>)),
    ?assertEqual({ok, subscribe_to_task, #{<<"id">> => <<"t1">>}}, R(<<"POST">>, <<"/tasks/t1:subscribe">>)),
    ?assertEqual({ok, subscribe_to_task, #{<<"id">> => <<"t1">>}}, R(<<"GET">>, <<"/tasks/t1:subscribe">>)),
    ?assertEqual({ok, create_push_config, #{<<"taskId">> => <<"t1">>}},
                 R(<<"POST">>, <<"/tasks/t1/pushNotificationConfigs">>)),
    ?assertEqual({ok, delete_push_config, #{<<"taskId">> => <<"t1">>, <<"id">> => <<"c">>}},
                 R(<<"DELETE">>, <<"/tasks/t1/pushNotificationConfigs/c">>)),
    ?assertEqual({ok, get_extended_agent_card, #{}}, R(<<"GET">>, <<"/extendedAgentCard">>)),
    ?assertEqual({ok, get_task, #{<<"id">> => <<"t1">>, <<"tenant">> => <<"acme">>}},
                 R(<<"GET">>, <<"/acme/tasks/t1">>)),
    ?assertEqual({ok, list_tasks, #{<<"tenant">> => <<"acme">>}}, R(<<"GET">>, <<"/acme/tasks">>)),
    ?assertEqual({error, method_not_allowed}, R(<<"GET">>, <<"/message:send">>)),
    ?assertEqual({error, method_not_allowed}, R(<<"DELETE">>, <<"/tasks/t1">>)),
    ?assertEqual({error, not_found}, R(<<"GET">>, <<"/nothing">>)).

rest_path_for_roundtrip_test() ->
    Cases = [{get_task, #{<<"id">> => <<"t1">>}},
             {cancel_task, #{<<"id">> => <<"t1">>, <<"tenant">> => <<"acme">>}},
             {get_push_config, #{<<"taskId">> => <<"t1">>, <<"id">> => <<"c1">>}},
             {list_tasks, #{}}],
    [begin
         {M, P} = beamai_a2a_rest:path_for(Op, Params),
         {ok, Op, Got} = beamai_a2a_rest:route(M, beamai_a2a_rest:split_path(P)),
         ?assertEqual(Params, Got)
     end || {Op, Params} <- Cases].

%%====================================================================
%% 名片
%%====================================================================

card_generate_test() ->
    {ok, C} = beamai_a2a_card:generate(#{
        name => <<"A">>, description => <<"d">>,
        interfaces => [#{url => <<"https://h/a2a">>, binding => jsonrpc},
                       #{url => <<"https://h/rest">>, binding => http_json, tenant => <<"t">>}],
        extensions => [#{uri => <<"urn:ext:a">>, required => true}, #{uri => <<"urn:ext:b">>}],
        provider => #{organization => <<"Org">>, url => <<"https://org">>},
        tools => [#{name => <<"check_stock">>, description => <<"Check stock levels">>}]
    }),
    [I1, I2] = maps:get(<<"supportedInterfaces">>, C),
    ?assertEqual(<<"JSONRPC">>, maps:get(<<"protocolBinding">>, I1)),
    ?assertEqual(<<"1.0">>, maps:get(<<"protocolVersion">>, I1)),
    ?assertEqual(<<"HTTP+JSON">>, maps:get(<<"protocolBinding">>, I2)),
    ?assertEqual(<<"t">>, maps:get(<<"tenant">>, I2)),
    ?assertEqual([<<"urn:ext:a">>], beamai_a2a_card:required_extensions(C)),
    [Skill] = maps:get(<<"skills">>, C),
    ?assertEqual(<<"Check Stock">>, maps:get(<<"name">>, Skill)),
    ?assertEqual([<<"check">>], maps:get(<<"tags">>, Skill)),
    ?assertNot(maps:is_key(<<"url">>, C)),
    ?assertNot(maps:is_key(<<"protocolVersion">>, C)),
    ?assertMatch({ok, _}, beamai_a2a_card:decode(beamai_utils:encode_json(C))),
    ?assertMatch({error, {missing_required_field, url}},
                 beamai_a2a_card:generate(#{name => <<"x">>, description => <<"y">>})).

card_select_interface_test() ->
    Card = #{<<"supportedInterfaces">> => [
        #{<<"url">> => <<"g">>, <<"protocolBinding">> => <<"GRPC">>, <<"protocolVersion">> => <<"1.0">>},
        #{<<"url">> => <<"old">>, <<"protocolBinding">> => <<"JSONRPC">>, <<"protocolVersion">> => <<"0.3">>},
        #{<<"url">> => <<"r">>, <<"protocolBinding">> => <<"HTTP+JSON">>, <<"protocolVersion">> => <<"1.0.2">>},
        #{<<"url">> => <<"j">>, <<"protocolBinding">> => <<"JSONRPC">>, <<"protocolVersion">> => <<"1.0">>}]},
    ?assertMatch({ok, #{<<"url">> := <<"r">>}}, beamai_a2a_card:select_interface(Card, #{})),
    ?assertMatch({ok, #{<<"url">> := <<"j">>}},
                 beamai_a2a_card:select_interface(Card, #{bindings => [jsonrpc]})),
    ?assertEqual({error, no_compatible_interface},
                 beamai_a2a_card:select_interface(Card, #{versions => [<<"2.0">>]})).

card_etag_stable_test() ->
    {ok, C} = beamai_a2a_card:generate(#{name => <<"A">>, description => <<"d">>, url => <<"u">>}),
    ?assertEqual(beamai_a2a_card:etag(C), beamai_a2a_card:etag(C)),
    ?assertNotEqual(beamai_a2a_card:etag(C), beamai_a2a_card:etag(C#{<<"version">> => <<"2">>})).
