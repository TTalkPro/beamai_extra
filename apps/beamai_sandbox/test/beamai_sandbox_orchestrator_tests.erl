-module(beamai_sandbox_orchestrator_tests).

-include_lib("eunit/include/eunit.hrl").

-define(POL, beamai_sandbox_policy).
-define(ORC, beamai_sandbox_orchestrator).
-define(APP, beamai_sandbox_approval).

%%====================================================================
%% 执行
%%====================================================================

exec_basic_test() ->
    R = beamai_sandbox_exec:run(#{argv => [<<"/bin/sh">>, <<"-c">>, <<"echo out; echo err >&2; exit 3">>]}),
    ?assertMatch(#{exit_code := 3, timed_out := false}, R),
    ?assertMatch({_, _}, binary:match(maps:get(output, R), <<"err">>)).

exec_stdin_is_eof_test() ->
    ?assertMatch(#{exit_code := 0, output := <<"done\n">>},
                 beamai_sandbox_exec:run(#{argv => [<<"/bin/sh">>, <<"-c">>, <<"cat; echo done">>],
                                           timeout_ms => 5000})).

exec_env_and_cwd_test() ->
    R = beamai_sandbox_exec:run(#{argv => [<<"/bin/sh">>, <<"-c">>, <<"echo $FOO; pwd">>], cwd => <<"/tmp">>,
                                  env => #{<<"FOO">> => <<"bar">>}}),
    ?assertEqual(<<"bar\n/tmp\n">>, maps:get(output, R)).

exec_timeout_kills_tree_test() ->
    %% 唯一的睡眠时长当标记（dash 没有 exec -a）
    Marker = "30.000" ++ integer_to_list(erlang:unique_integer([positive])),
    T0 = erlang:monotonic_time(millisecond),
    R = beamai_sandbox_exec:run(#{argv => [<<"/bin/sh">>, <<"-c">>,
                                           list_to_binary("echo started; sleep " ++ Marker ++ " & wait")],
                                  timeout_ms => 300}),
    ?assertMatch(#{exit_code := 124, timed_out := true, output := <<"started\n">>}, R),
    ?assert(erlang:monotonic_time(millisecond) - T0 < 5000),
    timer:sleep(100),
    ?assertEqual([], procs_with(list_to_binary(Marker))).

%% /proc 里 cmdline 含 Marker 的进程（只读检查，不杀任何东西）
procs_with(Marker) ->
    {ok, Names} = file:list_dir("/proc"),
    [N || N <- Names, {_, []} <- [string:to_integer(N)],
          {ok, C} <- [file:read_file("/proc/" ++ N ++ "/cmdline")],
          binary:match(C, Marker) =/= nomatch].

exec_truncates_output_test() ->
    R = beamai_sandbox_exec:run(#{argv => [<<"/bin/sh">>, <<"-c">>, <<"head -c 100000 /dev/zero | tr '\\0' a; echo END">>],
                                  max_output => 1000}),
    #{output := Out, truncated := true} = R,
    ?assert(byte_size(Out) =< 1000),
    ?assertMatch({_, _}, binary:match(Out, <<"[output truncated]">>)),
    ?assertMatch({_, _}, binary:match(Out, <<"END">>)).

exec_missing_program_test() ->
    ?assertMatch(#{exit_code := 127}, beamai_sandbox_exec:run(#{argv => [<<"no-such-prog-xyz">>]})).

%%====================================================================
%% 审批
%%====================================================================

requirement_test_() ->
    WW = ?POL:workspace_write(),
    [?_assertEqual(skip, maps:get(type, ?APP:default_requirement(?APP:never(), WW))),
     ?_assertEqual(needs_approval, maps:get(type, ?APP:default_requirement(?APP:on_request(), WW))),
     ?_assertEqual(skip, maps:get(type, ?APP:default_requirement(?APP:on_request(), ?POL:danger_full_access()))),
     ?_assertEqual(forbidden, maps:get(type, ?APP:default_requirement(?APP:granular(false), WW))),
     ?_assertEqual(needs_approval, maps:get(type, ?APP:default_requirement(?APP:unless_trusted(), ?POL:danger_full_access())))].

likely_denied_test_() ->
    Caps = #{name => <<"x">>, uses_seccomp => true},
    [?_assertNot(?APP:likely_denied(undefined, #{exit_code => 1, output => <<"Permission denied">>})),
     ?_assertNot(?APP:likely_denied(Caps, #{exit_code => 0, output => <<"Permission denied">>})),
     ?_assert(?APP:likely_denied(Caps, #{exit_code => 1, output => <<"touch: Read-only file system">>})),
     ?_assertNot(?APP:likely_denied(Caps, #{exit_code => 127, output => <<"not found">>})),
     ?_assert(?APP:likely_denied(Caps, #{exit_code => 159, output => <<>>}))].

%%====================================================================
%% 编排
%%====================================================================

ctx() -> ?POL:path_context(<<"/tmp">>).

fake(Opts) -> {beamai_sandbox_fake, Opts}.

denied_script() -> <<"echo 'touch: Permission denied'; exit 1">>.

completed_in_sandbox_test() ->
    O = ?ORC:new(fake(#{script => <<"echo inside">>, notify => self()}), fun(_) -> error(no_ask) end),
    R = ?ORC:run_exec(O, #{policy => ?POL:workspace_write(), context => ctx(), approval_policy => ?APP:never()},
                      #{argv => [<<"/bin/echo">>, <<"outside">>]}),
    ?assertMatch(#{status := completed, attempts := 1, output := #{output := <<"inside\n">>}}, R),
    receive released -> ok after 1000 -> error(not_released) end.

denied_without_escalation_test() ->
    O = ?ORC:new(fake(#{script => denied_script()}), fun(_) -> error(no_ask) end),
    R = ?ORC:run_exec(O, #{policy => ?POL:workspace_write(), context => ctx(), approval_policy => ?APP:never()},
                      #{argv => [<<"/bin/echo">>, <<"x">>]}),
    ?assertMatch(#{status := denied, attempts := 1}, R).

escalated_after_approval_test() ->
    Self = self(),
    Approver = fun(Req) -> Self ! {asked, Req}, approve end,
    O = ?ORC:new(fake(#{script => denied_script()}), Approver),
    R = ?ORC:run_exec(O, #{policy => ?POL:workspace_write(), context => ctx(),
                           approval_policy => ?APP:granular(true), approval_key => k},
                      #{argv => [<<"/bin/echo">>, <<"outside">>]}),
    %% granular(true) + 受限文件系统 ⇒ 先问一次；已批过 ⇒ 重跑不再问
    ?assertMatch(#{status := escalated, attempts := 2, output := #{output := <<"outside\n">>}}, R),
    receive {asked, #{key := k}} -> ok after 0 -> error(not_asked) end,
    receive {asked, _} -> error(asked_twice) after 0 -> ok end.

retry_asks_with_reason_test() ->
    Self = self(),
    Approver = fun(Req) -> Self ! {asked, Req}, deny end,
    O = ?ORC:new(fake(#{script => denied_script()}), Approver),
    R = ?ORC:run_exec(O, #{policy => ?POL:workspace_write(), context => ctx(),
                           approval_policy => ?APP:unless_trusted(),
                           requirement => ?APP:skip()},
                      #{argv => [<<"/bin/echo">>, <<"outside">>]}),
    ?assertMatch(#{status := rejected, reason := approval_denied}, R),
    receive {asked, #{retry_reason := retry_without_sandbox, denial := #{exit_code := 1}}} -> ok
    after 0 -> error(not_asked)
    end.

deny_entries_never_run_unsandboxed_test() ->
    Pol = ?POL:restricted([?POL:entry(?POL:special(root), read), ?POL:entry(<<"/tmp/secret">>, deny)]),
    Unavailable = #{name => <<"fake">>, available => false, unavailable_reason => nope,
                    uses_seccomp => false, network_isolated => true},
    O = ?ORC:new(fake(#{caps => Unavailable}), fun(_) -> approve end,
                 #{run_unsandboxed_when_unavailable => true}),
    R = ?ORC:run_exec(O, #{policy => Pol, context => ctx(), approval_policy => ?APP:never()},
                      #{argv => [<<"/bin/echo">>, <<"x">>]}),
    ?assertMatch(#{status := rejected, reason := {unavailable_deny_read, nope}}, R),
    %% 没有 deny、但要沙盒而沙盒不可用 ⇒ 缺省也拒
    O2 = ?ORC:new(fake(#{caps => Unavailable}), fun(_) -> approve end),
    ?assertMatch(#{status := rejected, reason := {unavailable, nope}},
                 ?ORC:run_exec(O2, #{policy => ?POL:workspace_write(), context => ctx(),
                                     approval_policy => ?APP:never()}, #{argv => [<<"/bin/true">>]})).

first_approval_denied_test() ->
    O = ?ORC:new(fake(#{}), fun(_) -> deny end),
    ?assertMatch(#{status := rejected, attempts := 0},
                 ?ORC:run_exec(O, #{policy => ?POL:workspace_write(), context => ctx()}, #{argv => [<<"/bin/true">>]})).

session_cache_test() ->
    Cache = ?APP:new_cache(),
    Counter = counters:new(1, []),
    Approver = fun(_) -> counters:add(Counter, 1, 1), approve_for_session end,
    O = ?ORC:new(fake(#{}), Approver, #{approval_cache => Cache}),
    Req = #{policy => ?POL:workspace_write(), context => ctx(), approval_key => <<"make">>},
    #{status := completed} = ?ORC:run_exec(O, Req, #{argv => [<<"/bin/true">>]}),
    #{status := completed} = ?ORC:run_exec(O, Req, #{argv => [<<"/bin/true">>]}),
    ?assertEqual(1, counters:get(Counter, 1)).

%%====================================================================
%% 真 bwrap（本机有可用的 bwrap 才跑）
%%====================================================================

bwrap_test_() ->
    {setup,
     fun() -> {ok, Apps} = application:ensure_all_started(beamai_sandbox), Apps end,
     fun(Apps) -> [application:stop(A) || A <- lists:reverse(Apps)] end,
     fun(_) ->
         case beamai_sandbox:probe(beamai_sandbox:bwrap()) of
             #{available := true} ->
                 [{timeout, 60, fun bwrap_workspace_write/0},
                  {timeout, 60, fun bwrap_network_isolated/0},
                  {timeout, 60, fun bwrap_tool/0}];
             Caps ->
                 io:format(user, "~nbwrap unavailable, skipping: ~p~n", [Caps]),
                 []
         end
     end}.

bwrap_workspace_write() ->
    Dir = tmp_dir(),
    Outside = tmp_dir(),
    try
        ok = file:make_dir(<<Dir/binary, "/secrets">>),
        ok = file:write_file(<<Dir/binary, "/secrets/key">>, <<"TOPSECRET">>),
        ok = file:write_file(<<Dir/binary, "/id.pem">>, <<"PEMDATA">>),
        Pol0 = ?POL:workspace_write([], #{exclude_tmpdir => true, exclude_slash_tmp => true}),
        Pol = Pol0#{entries => maps:get(entries, Pol0)
                       ++ [?POL:entry(<<Dir/binary, "/secrets">>, deny), ?POL:entry(?POL:glob(<<"*.pem">>), deny)]},
        Ctx = ?POL:path_context(Dir),
        O = ?ORC:new(beamai_sandbox:bwrap(), fun(_) -> deny end),
        Run = fun(Script) ->
                  ?ORC:run_exec(O, #{policy => Pol, context => Ctx, approval_policy => ?APP:never()},
                                #{argv => [<<"/bin/sh">>, <<"-c">>, Script], cwd => Dir, timeout_ms => 20000})
              end,
        %% 工作区里能写
        ?assertMatch(#{status := completed, output := #{exit_code := 0}}, Run(<<"echo hi > inside.txt && cat inside.txt">>)),
        ?assertEqual({ok, <<"hi\n">>}, file:read_file(<<Dir/binary, "/inside.txt">>)),
        %% 工作区外写不了（沙盒拒判 ⇒ denied，审批策略 never 不升级）
        R1 = Run(<<"echo x > ", Outside/binary, "/out.txt">>),
        ?assertMatch(#{status := denied}, R1),
        ?assertEqual({error, enoent}, file:read_file(<<Outside/binary, "/out.txt">>)),
        %% deny 目录与 deny glob 读不到
        R2 = Run(<<"cat secrets/key">>),
        ?assertEqual(nomatch, binary:match(maps:get(output, maps:get(output, R2)), <<"TOPSECRET">>)),
        R3 = Run(<<"cat id.pem">>),
        ?assertEqual(nomatch, binary:match(maps:get(output, maps:get(output, R3)), <<"PEMDATA">>)),
        %% .git 不存在也写不进（合成的只读空目录），跑完宿主上不留目录
        ?assertMatch(#{output := #{exit_code := C}} when C =/= 0, Run(<<"mkdir -p .git/hooks">>)),
        ?assertNot(filelib:is_dir(<<Dir/binary, "/.git/hooks">>)),
        ?assertNot(filelib:is_dir(<<Dir/binary, "/.git">>))
    after
        file:del_dir_r(Dir),
        file:del_dir_r(Outside)
    end.

bwrap_network_isolated() ->
    Dir = tmp_dir(),
    try
        O = ?ORC:new(beamai_sandbox:bwrap(), fun(_) -> deny end),
        Ctx = ?POL:path_context(Dir),
        Script = <<"cat /proc/net/dev | tail -n +3 | cut -d: -f1 | tr -d ' ' | sort | tr '\\n' ,">>,
        #{status := completed, output := #{output := Off}} =
            ?ORC:run_exec(O, #{policy => ?POL:read_only(false), context => Ctx, approval_policy => ?APP:never()},
                          #{argv => [<<"/bin/sh">>, <<"-c">>, Script]}),
        %% 断网：新的网络命名空间里只有 lo
        ?assertEqual(<<"lo,">>, Off)
    after
        file:del_dir_r(Dir)
    end.

bwrap_tool() ->
    Dir = tmp_dir(),
    try
        Pol = ?POL:workspace_write([], #{exclude_tmpdir => true, exclude_slash_tmp => true}),
        Ctx = ?POL:path_context(Dir),
        #{handler := H, name := <<"shell_execute">>} = beamai_sandbox_tool:shell_tool(#{policy => Pol, context => Ctx}),
        ?assertMatch({ok, #{success := true, output := <<"ok\n">>, sandboxed := true}},
                     H(#{<<"command">> => <<"touch a && echo ok">>}, #{})),
        ?assertMatch({ok, #{success := false, sandbox_denied := true}},
                     H(#{<<"command">> => <<"touch /etc/beamai_should_not_exist">>}, #{}))
    after
        file:del_dir_r(Dir)
    end.

guard_file_tools_test() ->
    Dir = tmp_dir(),
    try
        Pol = ?POL:restricted([?POL:entry(?POL:special(project_roots), write)]),
        Ctx = ?POL:path_context(Dir),
        Self = self(),
        Tools = [#{name => <<"file_write">>, handler => fun(Args, _) -> Self ! {called, Args}, {ok, done} end},
                 #{name => <<"other">>, handler => fun(_, _) -> {ok, untouched} end}],
        [W, Other] = beamai_sandbox_tool:guard_file_tools(Tools, Pol, Ctx),
        ?assertEqual({ok, done}, (maps:get(handler, W))(#{<<"path">> => <<"a.txt">>}, #{})),
        receive {called, #{<<"path">> := P}} -> ?assertEqual(<<Dir/binary, "/a.txt">>, P) after 0 -> error(no_call) end,
        ?assertMatch({error, {sandbox_path_denied, write_denied, <<"/etc/x">>}},
                     (maps:get(handler, W))(#{<<"path">> => <<"/etc/x">>}, #{})),
        ?assertEqual(Other, lists:nth(2, Tools))
    after
        file:del_dir_r(Dir)
    end.

tmp_dir() ->
    D = iolist_to_binary(["/tmp/beamai_sandbox_r", integer_to_list(erlang:unique_integer([positive]))]),
    ok = file:make_dir(D),
    D.
