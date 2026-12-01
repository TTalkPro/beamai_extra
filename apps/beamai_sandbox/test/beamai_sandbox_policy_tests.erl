-module(beamai_sandbox_policy_tests).

-include_lib("eunit/include/eunit.hrl").

-define(POL, beamai_sandbox_policy).
-define(P, beamai_sandbox_paths).

%%====================================================================
%% 路径
%%====================================================================

paths_test_() ->
    [?_assertEqual(<<"/a/c">>, ?P:normalize(<<"/a/./b/../c/">>)),
     ?_assertEqual(<<"/">>, ?P:normalize(<<"/../..">>)),
     ?_assertEqual(<<"../x">>, ?P:normalize(<<"a/../../x">>)),
     ?_assertEqual(<<"/w/src">>, ?P:resolve(<<"src">>, <<"/w">>)),
     ?_assertEqual(<<"/etc">>, ?P:resolve(<<"/etc">>, <<"/w">>)),
     ?_assert(?P:under(<<"/w/a/b">>, <<"/w">>)),
     ?_assert(?P:under(<<"/w">>, <<"/w">>)),
     ?_assertNot(?P:under(<<"/wx">>, <<"/w">>)),
     ?_assert(?P:under(<<"/anything">>, <<"/">>)),
     ?_assertEqual(2, ?P:depth(<<"/a/b">>)),
     ?_assertEqual(0, ?P:depth(<<"/">>)),
     ?_assertEqual(<<"/">>, ?P:dirname(<<"/a">>)),
     ?_assertEqual(undefined, ?P:dirname(<<"/">>)),
     ?_assertEqual(<<"b/c">>, ?P:relative(<<"/a">>, <<"/a/b/c">>)),
     ?_assertEqual(undefined, ?P:join_scoped(<<"/w">>, <<"../etc">>)),
     ?_assertEqual(<<"/w/docs">>, ?P:join_scoped(<<"/w">>, <<"docs">>))].

glob_test_() ->
    M = fun(G, P) -> beamai_sandbox_glob:matches(beamai_sandbox_glob:compile(G), P) end,
    [?_assert(M(<<"/w/**/*.env">>, <<"/w/a/b/.env">>) orelse M(<<"/w/**/*.env">>, <<"/w/a/b/x.env">>)),
     ?_assert(M(<<"/w/**/*.env">>, <<"/w/x.env">>)),
     ?_assertNot(M(<<"/w/*.env">>, <<"/w/a/x.env">>)),
     ?_assert(M(<<"/w/a?c">>, <<"/w/abc">>)),
     ?_assertNot(M(<<"/w/a?c">>, <<"/w/a/c">>)),
     ?_assert(M(<<"/w/[!x]1">>, <<"/w/y1">>)),
     ?_assertNot(M(<<"/w/[!x]1">>, <<"/w/x1">>)),
     ?_assert(M(<<"/w/{a,b}.txt">>, <<"/w/b.txt">>)),
     ?_assert(M(<<"/w/[unclosed">>, <<"/w/[unclosed">>)),
     ?_assert(M(<<"/w/secret\\*">>, <<"/w/secret*">>))].

%%====================================================================
%% 访问判定
%%====================================================================

ctx() -> ?POL:path_context(<<"/w">>, #{temporary_directories => [<<"/var/tmp/me">>]}).

resolve_access_test_() ->
    Pol = ?POL:restricted([?POL:entry(?POL:special(root), read),
                           ?POL:entry(?POL:special(project_roots), write),
                           ?POL:entry(<<"/w/secrets">>, deny),
                           ?POL:entry(?POL:glob(<<"**/*.pem">>), deny)]),
    Ctx = ctx(),
    [?_assertEqual(read, ?POL:resolve_access(Pol, Ctx, <<"/etc/passwd">>)),
     ?_assertEqual(write, ?POL:resolve_access(Pol, Ctx, <<"/w/src/a.erl">>)),
     ?_assertEqual(write, ?POL:resolve_access(Pol, Ctx, <<"src/a.erl">>)),
     ?_assertEqual(deny, ?POL:resolve_access(Pol, Ctx, <<"/w/secrets/k">>)),
     ?_assert(?POL:read_denied(Pol, Ctx, <<"/w/secrets">>)),
     ?_assert(?POL:read_denied(Pol, Ctx, <<"/w/a/b/server.pem">>)),
     ?_assertNot(?POL:read_denied(Pol, Ctx, <<"/w/a/b/server.key">>)),
     ?_assert(?POL:can_write(Pol, Ctx, <<"/w/src/a.erl">>)),
     %% 受保护名：可写根下的 .git 仍只读
     ?_assertNot(?POL:can_write(Pol, Ctx, <<"/w/.git/config">>)),
     ?_assertNot(?POL:can_write(Pol, Ctx, <<"/etc/x">>)),
     ?_assertNot(?POL:unsandboxed_execution_allowed(Pol)),
     ?_assertEqual([<<"/w/**/*.pem">>], ?POL:unreadable_globs(Pol, Ctx))].

predicates_test_() ->
    WW = ?POL:workspace_write(),
    [?_assert(?POL:full_disk_read_access(?POL:read_only())),
     ?_assertNot(?POL:full_disk_write_access(?POL:read_only())),
     ?_assert(?POL:full_disk_write_access(?POL:danger_full_access())),
     ?_assert(?POL:requires_platform_sandbox(WW)),
     ?_assertNot(?POL:requires_platform_sandbox(?POL:danger_full_access())),
     ?_assertNot(?POL:requires_platform_sandbox(?POL:external_sandbox())),
     %% 断网的全盘可写：仍要沙盒（只为隔网络）
     ?_assert(?POL:requires_platform_sandbox(?POL:restricted([?POL:entry(?POL:special(root), write)]))),
     ?_assert(?POL:full_disk_write_access(?POL:restricted([?POL:entry(?POL:special(root), write)]))),
     ?_assert(?POL:include_platform_defaults(?POL:restricted([?POL:entry(?POL:special(minimal), read)]))),
     ?_assertEqual(ok, ?POL:validate(WW)),
     ?_assertMatch({error, _}, ?POL:validate(WW#{network => proxied}))].

for_approved_command_keeps_denies_test() ->
    Pol = ?POL:restricted([?POL:entry(?POL:special(root), read), ?POL:entry(<<"/w/secrets">>, deny)]),
    #{entries := Es} = ?POL:for_approved_command(Pol),
    ?assertEqual([?POL:entry(?POL:special(root), write), ?POL:entry(<<"/w/secrets">>, deny)], Es).

writable_roots_test() ->
    Dir = tmp_dir(),
    try
        ok = file:make_dir(filename:join(Dir, ".git")),
        Pol = ?POL:workspace_write([], #{exclude_tmpdir => true, exclude_slash_tmp => true}),
        Ctx = ?POL:path_context(Dir),
        [#{root := Root, read_only_subpaths := RO, protected_metadata_names := Names}] = ?POL:writable_roots(Pol, Ctx),
        ?assertEqual(Dir, Root),
        ?assertEqual([<<Dir/binary, "/.git">>], RO),
        ?assertEqual([<<".git">>, <<".agents">>, <<".aws">>], Names)
    after
        file:del_dir_r(Dir)
    end.

gitdir_pointer_test() ->
    Dir = tmp_dir(),
    try
        Real = <<Dir/binary, "/realgit">>,
        ok = file:make_dir(Real),
        ok = file:write_file(<<Dir/binary, "/.git">>, <<"gitdir: realgit\n">>),
        ?assertEqual(Real, ?POL:resolve_gitdir(<<Dir/binary, "/.git">>))
    after
        file:del_dir_r(Dir)
    end.

path_guard_test_() ->
    Pol = ?POL:restricted([?POL:entry(?POL:special(project_roots), write),
                           ?POL:entry(<<"/w/secrets">>, deny)]),
    G = beamai_sandbox_path_policy:new(Pol, ctx()),
    C = fun beamai_sandbox_path_policy:check/3,
    [?_assertEqual(ok, C(G, <<"src/a.erl">>, write)),
     ?_assertEqual({deny, read_denied, <<"/w/secrets/x">>}, C(G, <<"secrets/x">>, read)),
     ?_assertEqual({deny, read_outside_roots, <<"/etc/passwd">>}, C(G, <<"/etc/passwd">>, read)),
     ?_assertEqual({deny, {protected_path, <<".git">>}, <<"/w/.git/HEAD">>}, C(G, <<".git/HEAD">>, write)),
     ?_assertEqual({deny, write_denied, <<"/etc/x">>}, C(G, <<"/etc/x">>, write))].

%%====================================================================
%% bwrap 参数
%%====================================================================

bwrap_args_shape_test() ->
    Dir = tmp_dir(),
    try
        ok = file:make_dir(<<Dir/binary, "/secrets">>),
        Pol = ?POL:restricted([?POL:entry(?POL:special(root), read),
                               ?POL:entry(?POL:special(project_roots), write),
                               ?POL:entry(<<Dir/binary, "/secrets">>, deny)]),
        Ctx = ?POL:path_context(Dir),
        #{args := Args} = beamai_sandbox_bwrap_args:build([<<"/bin/true">>], Pol, Ctx, Dir, #{}),
        Joined = iolist_to_binary(lists:join(<<" ">>, Args)),
        ?assertMatch({0, _}, binary:match(Joined, <<"--new-session --die-with-parent --ro-bind / / --dev /dev">>)),
        ?assertMatch({_, _}, binary:match(Joined, <<"--bind ", Dir/binary, " ", Dir/binary>>)),
        ?assertMatch({_, _}, binary:match(Joined, <<"--perms 000 --tmpfs ", Dir/binary, "/secrets">>)),
        %% 不存在的 .git：父目录可写 ⇒ 挂成只读空目录
        ?assertMatch({_, _}, binary:match(Joined, <<"--perms 555 --tmpfs ", Dir/binary, "/.git --remount-ro">>)),
        ?assertMatch({_, _}, binary:match(Joined, <<"--unshare-net">>)),
        ?assertEqual([<<"--">>, <<"/bin/true">>], lists:nthtail(length(Args) - 2, Args))
    after
        file:del_dir_r(Dir)
    end.

full_access_not_wrapped_test() ->
    Ctx = ?POL:path_context(<<"/">>),
    ?assertEqual(#{args => [<<"ls">>], synthetic_targets => []},
                 beamai_sandbox_bwrap_args:build([<<"ls">>], ?POL:danger_full_access(), Ctx, <<"/">>, #{network => enabled})).

search_root_test_() ->
    S = fun beamai_sandbox_bwrap_args:search_root/1,
    [?_assertEqual(<<"/w/a">>, S(<<"/w/a/**/*.pem">>)),
     ?_assertEqual(undefined, S(<<"/**/*.pem">>)),
     ?_assertEqual(<<"/w">>, S(<<"/w/x.pem">>))].

wsl_test_() ->
    W = fun beamai_sandbox_bwrap:proc_version_indicates_wsl1/1,
    [?_assert(W(<<"Linux version 4.4.0-19041-Microsoft (Microsoft@Microsoft.com)">>)),
     ?_assertNot(W(<<"Linux version 5.15.90.1-microsoft-standard-WSL2">>)),
     ?_assertNot(W(<<"Linux version 6.8.0-generic">>))].

tmp_dir() ->
    D = iolist_to_binary(["/tmp/beamai_sandbox_t", integer_to_list(erlang:unique_integer([positive]))]),
    ok = file:make_dir(D),
    D.
