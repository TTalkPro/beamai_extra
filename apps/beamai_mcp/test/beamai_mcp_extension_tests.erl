%%%-------------------------------------------------------------------
%%% @doc MCP 2026 Tasks and Skills extension regression tests.
%%%-------------------------------------------------------------------
-module(beamai_mcp_extension_tests).

-include_lib("eunit/include/eunit.hrl").
-include("beamai_mcp.hrl").

extensions_test_() ->
    {setup, fun setup/0, fun cleanup/1, {with, [
        fun undeclared_extension_is_rejected/1,
        fun task_lifecycle_round_trip/1,
        fun skills_round_trip/1
    ]}}.

setup() ->
    application:ensure_all_started(beamai_mcp),
    Dir = mkdtemp(),
    SkillDir = filename:join(Dir, "demo"),
    ok = file:make_dir(SkillDir),
    Content = <<"# Demo\n\nMCP skill content\n">>,
    ok = file:write_file(filename:join(SkillDir, "SKILL.md"), Content),
    Digest = binary:encode_hex(crypto:hash(sha256, Content), lowercase),
    Manifest = #{
        <<"skills">> => [#{
            <<"name">> => <<"demo">>,
            <<"path">> => <<"demo">>,
            <<"size">> => byte_size(Content),
            <<"sha256">> => Digest
        }]
    },
    ok = file:write_file(filename:join(Dir, "skills.json"),
                         beamai_utils:encode_json(Manifest)),
    TaskHandler = fun(_Args) ->
        {task, <<"task-1">>, <<"queued">>, 25, 60000}
    end,
    TaskTool = #mcp_tool{
        name = <<"start_task">>, description = <<"Start task">>,
        input_schema = #{}, handler = TaskHandler
    },
    {ok, Server} = beamai_mcp_server:start_link(#{
        tools => [TaskTool],
        extensions => #{
            ?MCP_EXTENSION_TASKS => #{},
            ?MCP_EXTENSION_SKILLS => #{}
        },
        skills_dir => Dir,
        skills_page_size => 100
    }),
    {Server, Dir}.

cleanup({Server, Dir}) ->
    beamai_mcp_server:stop(Server),
    ok = file:delete(filename:join([Dir, "demo", "SKILL.md"])),
    ok = file:del_dir(filename:join(Dir, "demo")),
    ok = file:delete(filename:join(Dir, "skills.json")),
    ok = file:del_dir(Dir).

undeclared_extension_is_rejected({Server, _Dir}) ->
    Response = decode(beamai_mcp_server:handle_request(
        Server, request(1, <<"tasks/get">>, #{<<"taskId">> => <<"task-1">>},
                        #{}))),
    ?assertEqual(-32021, path_error_code(Response)).

task_lifecycle_round_trip({Server, _Dir}) ->
    Call = decode(beamai_mcp_server:handle_request(
        Server, request(2, <<"tools/call">>,
                        #{<<"name">> => <<"start_task">>,
                          <<"arguments">> => #{}},
                        #{?MCP_EXTENSION_TASKS => #{}}))),
    Result = maps:get(<<"result">>, Call),
    ?assertEqual(<<"task">>, maps:get(<<"resultType">>, Result)),
    ?assertEqual(<<"task-1">>, maps:get(<<"taskId">>, Result)),
    Get = decode(beamai_mcp_server:handle_request(
        Server, request(3, <<"tasks/get">>, #{<<"taskId">> => <<"task-1">>},
                        #{?MCP_EXTENSION_TASKS => #{}}))),
    ?assertEqual(<<"queued">>,
                 maps:get(<<"status">>, maps:get(<<"result">>, Get))),
    Update = decode(beamai_mcp_server:handle_request(
        Server, request(4, <<"tasks/update">>,
                        #{<<"taskId">> => <<"task-1">>,
                          <<"status">> => <<"completed">>,
                          <<"result">> => <<"done">>},
                        #{?MCP_EXTENSION_TASKS => #{}}))),
    ?assertEqual(<<"completed">>,
                 maps:get(<<"status">>, maps:get(<<"result">>, Update))),
    Cancel = decode(beamai_mcp_server:handle_request(
        Server, request(5, <<"tasks/cancel">>,
                        #{<<"taskId">> => <<"task-1">>},
                        #{?MCP_EXTENSION_TASKS => #{}}))),
    ?assertEqual(<<"cancelled">>,
                 maps:get(<<"status">>, maps:get(<<"result">>, Cancel))).

skills_round_trip({Server, _Dir}) ->
    List = decode(beamai_mcp_server:handle_request(
        Server, request(6, <<"skills/list">>, #{},
                        #{?MCP_EXTENSION_SKILLS => #{}}))),
    #{<<"result">> := #{<<"skills">> := [Skill]}} = List,
    ?assertEqual(<<"skill://demo/SKILL.md">>, maps:get(<<"uri">>, Skill)),
    Read = decode(beamai_mcp_server:handle_request(
        Server, request(7, <<"resources/read">>,
                        #{<<"uri">> => <<"skill://demo/SKILL.md">>},
                        #{?MCP_EXTENSION_SKILLS => #{}}))),
    #{<<"result">> := #{<<"contents">> := [Content]}} = Read,
    ?assertEqual(<<"# Demo\n\nMCP skill content\n">>,
                 maps:get(<<"text">>, Content)).

%%====================================================================
%% Helpers
%%====================================================================

request(Id, Method, Params, Extensions) ->
    #{
        <<"jsonrpc">> => <<"2.0">>, <<"id">> => Id, <<"method">> => Method,
        <<"params">> => Params#{
            <<"_meta">> => #{
                ?MCP_META_PROTOCOL_VERSION => ?MCP_MODERN_PROTOCOL_VERSION,
                ?MCP_META_CLIENT_CAPABILITIES => Extensions
            }
        }
    }.

decode({ok, Body}) -> json:decode(Body);
decode(Other) -> Other.

path_error_code(#{<<"error">> := Error}) -> maps:get(<<"code">>, Error).

mkdtemp() ->
    Dir = filename:join(evacuate_temp_root(),
                        binary_to_list(beamai_mcp_types:new_session_id())),
    ok = file:make_dir(Dir),
    Dir.

evacuate_temp_root() ->
    os:getenv("TMPDIR", "/tmp").
