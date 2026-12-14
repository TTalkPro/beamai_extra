%%%-------------------------------------------------------------------
%%% @doc Skills 扩展（SEP-2640）：规范化、清单项与各方法结果、宿主侧校验、
%%% 磁盘目录（旧清单 + 自动发现）、服务端分派（modern 与 legacy）。
%%% client ↔ server 往返在 beamai_mcp_client_tests 的 skills 组里。
%%%-------------------------------------------------------------------
-module(beamai_mcp_skills_tests).

-include_lib("eunit/include/eunit.hrl").
-include("beamai_mcp.hrl").

-define(EXT, <<"io.modelcontextprotocol/skills">>).
-define(ROOT, <<"skill://acme/billing/refunds">>).
-define(MD_URI, <<"skill://acme/billing/refunds/SKILL.md">>).
-define(POLICY_URI, <<"skill://acme/billing/refunds/references/POLICY.md">>).

refunds() ->
    #{name => <<"refunds">>, path => <<"acme/billing/refunds">>,
      description => <<"处理退款申请。何时用：用户要退款。"/utf8>>,
      frontmatter => #{license => <<"MIT">>, metadata => #{owner => <<"billing">>}},
      body => <<"# 退款\n先查订单，细则见 references/POLICY.md。"/utf8>>,
      files => #{<<"references/POLICY.md">> => <<"三十天内可退。"/utf8>>,
                 <<"templates/regional/eu.json">> =>
                     #{content => <<"{\"vat\":true}">>, mime_type => <<"application/json">>},
                 <<"assets/logo.bin">> => <<1, 2, 3, 4, 255>>}}.

live() ->
    #{name => <<"live">>, description => <<"每天变"/utf8>>, body => <<"x">>, dynamic => true}.

reason({error, {skill_verification_failed, Reason, _}}) -> Reason;
reason(Other) -> Other.

%%====================================================================
%% 规范化
%%====================================================================

normalization_test() ->
    {ok, S} = beamai_mcp_skills:skill(refunds()),
    ?assertEqual(?MD_URI, S#mcp_skill.uri),
    ?assertEqual(?ROOT, S#mcp_skill.root),
    ?assertEqual(#{<<"name">> => <<"refunds">>,
                   <<"description">> => <<"处理退款申请。何时用：用户要退款。"/utf8>>,
                   <<"license">> => <<"MIT">>,
                   <<"metadata">> => #{<<"owner">> => <<"billing">>}},
                 S#mcp_skill.frontmatter),
    ?assertEqual([<<"SKILL.md">>, <<"assets/logo.bin">>, <<"references/POLICY.md">>,
                  <<"templates/regional/eu.json">>],
                 [R || #{rel := R} <- S#mcp_skill.files]),
    ?assertEqual({ok, ?POLICY_URI},
                 beamai_mcp_skills:resolve_reference(?MD_URI, <<"references/POLICY.md">>)),
    ?assertEqual({error, invalid_path},
                 beamai_mcp_skills:resolve_reference(?MD_URI, <<"../other/SKILL.md">>)),
    %% 现成的 SKILL.md 原样发，frontmatter 从文本里解析
    Md = <<"---\nname: notes\ndescription: 记笔记\n---\n\n正文"/utf8>>,
    {ok, Notes} = beamai_mcp_skills:catalog([#{skill_md => Md}]),
    {ok, #{<<"contents">> := [#{<<"text">> := Md}]}} =
        beamai_mcp_skills:read_result(Notes, <<"skill://notes/SKILL.md">>).

rejected_at_assembly_test_() ->
    Bad = [{"名字不合规", #{name => <<"Bad_Name">>, description => <<"d">>}},
           {"没有说明", #{name => <<"ok">>, description => <<" ">>}},
           {"路径末段 ≠ name", #{name => <<"ok">>, path => <<"acme/other">>, description => <<"d">>}},
           {"路径往上跳", #{name => <<"ok">>, path => <<"../ok">>, description => <<"d">>}},
           {"附属文件往上跳", #{name => <<"ok">>, description => <<"d">>,
                               files => #{<<"../x.md">> => <<"x">>}}},
           {"绝对路径", #{name => <<"ok">>, description => <<"d">>,
                         files => #{<<"/etc/passwd">> => <<"x">>}}},
           {"SKILL.md 进了 files", #{name => <<"ok">>, description => <<"d">>,
                                    files => #{<<"SKILL.md">> => <<"x">>}}},
           {"没有 frontmatter", #{skill_md => <<"# 只有正文"/utf8>>}},
           {"frontmatter 读不懂", #{skill_md => <<"---\nname: &a ok\n---\n">>}},
           {"name 与文件不一致", #{name => <<"a">>,
                                  skill_md => <<"---\nname: b\ndescription: d\n---\n">>}},
           {"513 个文件", #{name => <<"big">>, description => <<"d">>,
                            files => maps:from_list([{integer_to_binary(I), <<"x">>}
                                                     || I <- lists:seq(1, 512)])}}],
    [{Why, ?_assertMatch({error, {invalid_skill, _, _}}, beamai_mcp_skills:skill(Def))}
     || {Why, Def} <- Bad] ++
    [?_assertMatch({error, {duplicate_skill_uri, ?MD_URI}},
                   beamai_mcp_skills:catalog([refunds(), refunds()])),
     ?_assertMatch({ok, _}, beamai_mcp_skills:skill(
                              #{name => <<"big">>, description => <<"d">>, allow_oversize => true,
                                files => maps:from_list([{integer_to_binary(I), <<"x">>}
                                                         || I <- lists:seq(1, 512)])}))].

%%====================================================================
%% 清单项、结果、目录
%%====================================================================

entry_and_results_test() ->
    {ok, Cat} = beamai_mcp_skills:catalog([refunds(), live()]),
    E = beamai_mcp_skills:entry(maps:get(?MD_URI, Cat)),
    %% 清单项：resources 完整、含 SKILL.md 自己；digest 64 位小写 hex；size 按字节
    ?assertEqual(?MD_URI, maps:get(<<"uri">>, E)),
    Resources = maps:get(<<"resources">>, E),
    ?assertEqual(4, length(Resources)),
    ?assertEqual(?MD_URI, maps:get(<<"uri">>, hd(Resources))),
    ?assert(lists:all(fun(#{<<"digest">> := D}) ->
                              re:run(D, <<"^sha256:[0-9a-f]{64}$">>) =/= nomatch
                      end, Resources)),
    [Policy] = [R || #{<<"uri">> := ?POLICY_URI} = R <- Resources],
    ?assertEqual(byte_size(<<"三十天内可退。"/utf8>>), maps:get(<<"size">>, Policy)),
    ?assertEqual({ok, E}, beamai_mcp_skills:validate_entry(E)),
    %% 发布不了稳定摘要 ⇒ "dynamic"
    LiveEntry = beamai_mcp_skills:entry(maps:get(<<"skill://live/SKILL.md">>, Cat)),
    ?assertEqual(<<"dynamic">>, maps:get(<<"resources">>, LiveEntry)),
    ?assert(beamai_mcp_skills:is_dynamic(LiveEntry)),
    %% skills/list：缺省不缓存；按名字排序；分页时清单项不拆
    {ok, All} = beamai_mcp_skills:list_result(Cat, undefined, 100),
    ?assertEqual({0, <<"private">>}, {maps:get(<<"ttlMs">>, All), maps:get(<<"cacheScope">>, All)}),
    ?assertEqual([<<"live">>, <<"refunds">>],
                 [maps:get(<<"name">>, maps:get(<<"frontmatter">>, S))
                  || S <- maps:get(<<"skills">>, All)]),
    ?assertNot(maps:is_key(<<"nextCursor">>, All)),
    {ok, P1} = beamai_mcp_skills:list_result(Cat, undefined, 1),
    {ok, P2} = beamai_mcp_skills:list_result(Cat, maps:get(<<"nextCursor">>, P1), 1),
    ?assertEqual(1, length(maps:get(<<"skills">>, P1))),
    ?assertNot(maps:is_key(<<"nextCursor">>, P2)),
    ?assertEqual({error, invalid_cursor}, beamai_mcp_skills:list_result(Cat, <<"garbage">>, 1)),
    ?assertEqual({error, invalid_cursor}, beamai_mcp_skills:list_result(Cat, <<"99">>, 1)),
    %% skills/get
    ?assertEqual({ok, #{<<"skill">> => E, <<"ttlMs">> => 0, <<"cacheScope">> => <<"private">>}},
                 beamai_mcp_skills:get_result(Cat, ?MD_URI)),
    ?assertEqual({error, not_found}, beamai_mcp_skills:get_result(Cat, ?ROOT)),
    %% resources/read：文本给 text，二进制给 blob
    {ok, #{<<"contents">> := [#{<<"text">> := <<"三十天内可退。"/utf8>>}]}} =
        beamai_mcp_skills:read_result(Cat, ?POLICY_URI),
    {ok, #{<<"contents">> := [Logo]}} =
        beamai_mcp_skills:read_result(Cat, <<?ROOT/binary, "/assets/logo.bin">>),
    ?assertEqual({ok, <<1, 2, 3, 4, 255>>}, beamai_mcp_skills:content_bytes(Logo)),
    ?assertNot(maps:is_key(<<"text">>, Logo)),
    ?assertEqual({error, not_found},
                 beamai_mcp_skills:read_result(Cat, <<?ROOT/binary, "/../refunds/SKILL.md">>)),
    %% resources/list 的项
    Listed = beamai_mcp_skills:resources(Cat),
    ?assertEqual(5, length(Listed)),
    [MdItem] = [I || #{<<"uri">> := ?MD_URI} = I <- Listed],
    ?assertEqual(<<"refunds">>, maps:get(<<"name">>, MdItem)).

directory_test() ->
    {ok, Cat} = beamai_mcp_skills:catalog([refunds()]),
    Dir = fun(Uri) ->
              case beamai_mcp_skills:directory_result(Cat, Uri) of
                  {ok, #{<<"resources">> := Rs}} ->
                      [{maps:get(<<"name">>, R), maps:get(<<"mimeType">>, R)} || R <- Rs];
                  Error -> Error
              end
          end,
    ?assertEqual([{<<"SKILL.md">>, <<"text/markdown">>},
                  {<<"assets">>, <<"inode/directory">>},
                  {<<"references">>, <<"inode/directory">>},
                  {<<"templates">>, <<"inode/directory">>}], Dir(?ROOT)),
    ?assertEqual([{<<"regional">>, <<"inode/directory">>}], Dir(<<?ROOT/binary, "/templates">>)),
    ?assertEqual([{<<"billing">>, <<"inode/directory">>}], Dir(<<"skill://acme">>)),
    ?assertEqual({error, not_a_directory}, Dir(?MD_URI)),
    ?assertEqual({error, not_a_directory}, Dir(<<?ROOT/binary, "/">>)),
    ?assertEqual({error, not_a_directory}, Dir(<<?ROOT/binary, "/..">>)),
    ?assertEqual({error, not_a_directory}, Dir(<<"skill://nope">>)).

%%====================================================================
%% 宿主侧校验
%%====================================================================

host_verification_test() ->
    {ok, S} = beamai_mcp_skills:skill(refunds()),
    E = beamai_mcp_skills:entry(S),
    {ok, Cat} = beamai_mcp_skills:catalog([S]),
    {ok, #{<<"contents">> := [#{<<"text">> := Md}]}} = beamai_mcp_skills:read_result(Cat, ?MD_URI),
    %% 字节：对得上才放行
    ?assertEqual(ok, beamai_mcp_skills:verify_file(E, ?POLICY_URI, <<"三十天内可退。"/utf8>>)),
    ?assertEqual(digest_mismatch,
                 reason(beamai_mcp_skills:verify_file(E, ?POLICY_URI, <<"三十天内可遐。"/utf8>>))),
    ?assertEqual(size_mismatch,
                 reason(beamai_mcp_skills:verify_file(E, ?POLICY_URI, <<"六十天内可退。!"/utf8>>))),
    ?assertEqual(unlisted_file,
                 reason(beamai_mcp_skills:verify_file(E, <<?ROOT/binary, "/secret.md">>, <<"x">>))),
    %% frontmatter：逐字段相等
    ?assertEqual({ok, maps:get(<<"frontmatter">>, E)}, beamai_mcp_skills:verify_frontmatter(E, Md)),
    Fm = maps:get(<<"frontmatter">>, E),
    ?assertEqual(frontmatter_mismatch,
                 reason(beamai_mcp_skills:verify_frontmatter(
                          E#{<<"frontmatter">> => Fm#{<<"description">> => <<"别的"/utf8>>}}, Md))),
    {error, {skill_verification_failed, frontmatter_mismatch, #{fields := Fields}}} =
        beamai_mcp_skills:verify_frontmatter(
          E#{<<"frontmatter">> => Fm#{<<"allowed-tools">> => <<"Bash">>}}, Md),
    ?assertEqual([<<"allowed-tools">>], Fields),
    ?assertEqual(no_frontmatter, reason(beamai_mcp_skills:verify_frontmatter(E, <<"# 正文"/utf8>>))),
    ?assertEqual(frontmatter_unparsed,
                 reason(beamai_mcp_skills:verify_frontmatter(E, <<"---\nname: &a refunds\n---\n">>))),
    %% 上限
    ?assertEqual(ok, beamai_mcp_skills:check_limits(E)),
    ?assertEqual(too_many_files, reason(beamai_mcp_skills:check_limits(E, #{max_files => 3}))),
    ?assertEqual(too_large, reason(beamai_mcp_skills:check_limits(E, #{max_bytes => 10}))),
    %% content
    ?assertEqual(no_content, reason(beamai_mcp_skills:content_bytes(#{<<"uri">> => ?MD_URI}))),
    ?assertEqual(bad_blob, reason(beamai_mcp_skills:content_bytes(#{<<"blob">> => <<"!!">>}))),
    %% dynamic：只看是否在 skill 目录之内
    Dyn = E#{<<"resources">> => <<"dynamic">>},
    ?assertEqual(ok, beamai_mcp_skills:verify_file(Dyn, ?POLICY_URI, <<"anything">>)),
    ?assertEqual(unlisted_file,
                 reason(beamai_mcp_skills:verify_file(Dyn, <<?ROOT/binary, "/../x">>, <<>>))),
    ?assertEqual(unlisted_file,
                 reason(beamai_mcp_skills:verify_file(Dyn, <<"skill://other/x">>, <<>>))).

bad_entries_test_() ->
    {ok, S} = beamai_mcp_skills:skill(refunds()),
    E = beamai_mcp_skills:entry(S),
    [Md | Rest] = maps:get(<<"resources">>, E),
    Fm = maps:get(<<"frontmatter">>, E),
    Zero = <<"sha256:", (binary:copy(<<"0">>, 64))/binary>>,
    Bad = [{"没有 resources", maps:remove(<<"resources">>, E)},
           {"resources 是别的字符串", E#{<<"resources">> => <<"static">>}},
           {"清单里没有 SKILL.md 自己", E#{<<"resources">> => Rest}},
           {"skill 目录之外的文件",
            E#{<<"resources">> => [Md, #{<<"uri">> => <<"skill://other/x.md">>,
                                         <<"digest">> => Zero, <<"size">> => 1}]}},
           {"digest 不是 64 位 hex", E#{<<"resources">> => [Md#{<<"digest">> => <<"sha256:abc">>}]}},
           {"缺 size", E#{<<"resources">> => [maps:remove(<<"size">>, Md)]}},
           {"同一个文件两次", E#{<<"resources">> => [Md, Md]}},
           {"frontmatter 缺 description", E#{<<"frontmatter">> => maps:remove(<<"description">>, Fm)}},
           {"路径末段 ≠ name", E#{<<"frontmatter">> => Fm#{<<"name">> => <<"other">>}}},
           {"uri 不是 SKILL.md", E#{<<"uri">> => ?ROOT}},
           {"不是对象", <<"x">>}],
    [{Why, ?_assertEqual(bad_entry, reason(beamai_mcp_skills:validate_entry(B)))}
     || {Why, B} <- Bad].

%%====================================================================
%% 磁盘目录
%%====================================================================

disk_test_() ->
    {setup, fun mkdtemp/0, fun rm_rf/1, fun(Dir) -> [
        ?_test(discovery(Dir)),
        ?_test(legacy_manifest(Dir)),
        ?_test(unsafe_manifest_paths(Dir))
    ] end}.

discovery(Base) ->
    Dir = filename:join(Base, "discover"),
    SkillDir = filename:join([Dir, "acme", "notes"]),
    ok = filelib:ensure_dir(filename:join([SkillDir, "references", "x"])),
    Md = <<"---\nname: notes\ndescription: 记笔记\n---\n# 正文\n"/utf8>>,
    ok = file:write_file(filename:join(SkillDir, "SKILL.md"), Md),
    ok = file:write_file(filename:join([SkillDir, "references", "GUIDE.md"]), <<"guide">>),
    ok = file:write_file(filename:join(SkillDir, ".hidden"), <<"secret">>),
    ok = file:write_file(filename:join(Base, "outside.txt"), <<"outside">>),
    ok = file:make_symlink(filename:join(Base, "outside.txt"),
                           filename:join(SkillDir, "link.txt")),
    ok = file:write_file(filename:join(Dir, "README.md"), <<"not a skill">>),
    {ok, Cat} = beamai_mcp_skills:load_dir(Dir, #{}),
    ?assertEqual([<<"skill://acme/notes/SKILL.md">>], maps:keys(Cat)),
    #mcp_skill{files = Files} = maps:get(<<"skill://acme/notes/SKILL.md">>, Cat),
    %% 隐藏文件与符号链接不发
    ?assertEqual([<<"SKILL.md">>, <<"references/GUIDE.md">>], [R || #{rel := R} <- Files]),
    {ok, #{<<"contents">> := [#{<<"text">> := <<"guide">>}]}} =
        beamai_mcp_skills:read_result(Cat, <<"skill://acme/notes/references/GUIDE.md">>),
    %% 加载后被改过：读的时候不发
    ok = file:write_file(filename:join([SkillDir, "references", "GUIDE.md"]), <<"GUIDE">>),
    ?assertEqual({error, {verification_failed, <<"size_or_sha256_mismatch">>}},
                 beamai_mcp_skills:read_result(Cat, <<"skill://acme/notes/references/GUIDE.md">>)),
    %% 发现出来的 skill 必须合规：路径末段 ≠ name 直接拒
    Bad = filename:join(Base, "bad"),
    ok = filelib:ensure_dir(filename:join([Bad, "wrong", "x"])),
    ok = file:write_file(filename:join([Bad, "wrong", "SKILL.md"]),
                         <<"---\nname: right\ndescription: d\n---\n">>),
    ?assertMatch({error, {invalid_skill, path_name_mismatch, _}},
                 beamai_mcp_skills:load_dir(Bad, #{})).

legacy_manifest(Base) ->
    Dir = filename:join(Base, "legacy"),
    ok = filelib:ensure_dir(filename:join([Dir, "demo", "x"])),
    Content = <<"# Demo\n\nMCP skill content\n">>,
    ok = file:write_file(filename:join([Dir, "demo", "SKILL.md"]), Content),
    ok = file:write_file(filename:join([Dir, "demo", "extra.txt"]), <<"extra">>),
    Manifest = #{<<"skills">> => [#{<<"name">> => <<"demo">>, <<"path">> => <<"demo">>,
                                    <<"size">> => byte_size(Content),
                                    <<"sha256">> => binary:encode_hex(
                                                      crypto:hash(sha256, Content), lowercase),
                                    <<"description">> => <<"Demo skill">>}]},
    ok = file:write_file(filename:join(Dir, "skills.json"), json:encode(Manifest)),
    {ok, Cat} = beamai_mcp_skills:load(Dir, 100),
    %% 旧接口：list/2 与 read/2 不变
    {ok, [Entry], undefined} = beamai_mcp_skills:list(Cat, undefined),
    ?assertEqual(<<"skill://demo/SKILL.md">>, maps:get(<<"uri">>, Entry)),
    ?assertEqual(<<"demo">>, maps:get(<<"name">>, Entry)),
    ?assertEqual(byte_size(Content), maps:get(<<"size">>, Entry)),
    ?assertEqual(<<"SKILL.md">>, maps:get(<<"path">>, Entry)),
    ?assertMatch({ok, Content, #mcp_skill{name = <<"demo">>}},
                 beamai_mcp_skills:read(Cat, <<"skill://demo/SKILL.md">>)),
    %% 没有 frontmatter：清单里合成一份；附属文件也发
    ?assertEqual(#{<<"name">> => <<"demo">>, <<"description">> => <<"Demo skill">>},
                 maps:get(<<"frontmatter">>, Entry)),
    ?assertEqual(2, length(maps:get(<<"resources">>, Entry))),
    %% 清单的 pin 对不上 ⇒ 加载失败
    ok = file:write_file(filename:join(Dir, "skills.json"),
                         json:encode(#{<<"skills">> => [#{<<"name">> => <<"demo">>,
                                                          <<"path">> => <<"demo">>,
                                                          <<"size">> => 1,
                                                          <<"sha256">> => <<"00">>}]})),
    ?assertEqual({error, {verification_failed, <<"size_or_sha256_mismatch">>}},
                 beamai_mcp_skills:load(Dir, 100)).

unsafe_manifest_paths(Base) ->
    Dir = filename:join(Base, "unsafe"),
    ok = filelib:ensure_dir(filename:join([Dir, ".git", "x"])),
    ok = file:write_file(filename:join([Dir, ".git", "SKILL.md"]), <<"x">>),
    Write = fun(Entry) ->
                ok = file:write_file(filename:join(Dir, "skills.json"),
                                     json:encode(#{<<"skills">> => [Entry]})),
                beamai_mcp_skills:load_dir(Dir, #{})
            end,
    ?assertMatch({error, {unsafe_skill_path, _}},
                 Write(#{<<"name">> => <<"git">>, <<"path">> => <<".git">>})),
    ?assertMatch({error, {unsafe_skill_path, _}},
                 Write(#{<<"name">> => <<"up">>, <<"path">> => <<"../..">>})),
    ?assertEqual({error, invalid_manifest},
                 Write(#{<<"name">> => <<"a/b">>, <<"path">> => <<"x">>})).

%%====================================================================
%% 服务端分派
%%====================================================================

server_test_() ->
    {setup, fun() -> application:ensure_all_started(beamai_mcp) end, fun(_) -> ok end,
     [?_test(server_declares_and_serves()),
      ?_test(server_gate_and_legacy()),
      ?_test(server_function_source_and_overrides()),
      ?_test(legacy_extension_gate_uses_session())]}.

server_declares_and_serves() ->
    {ok, Pid} = beamai_mcp_server:start_link(#{skills => [refunds(), live()],
                                               server_info => #{}}),
    try
        Caps = maps:get(<<"capabilities">>, modern(Pid, <<"server/discover">>, #{}, #{})),
        ?assertEqual(#{<<"directoryRead">> => true},
                     maps:get(?EXT, maps:get(<<"extensions">>, Caps))),
        ?assert(maps:is_key(<<"resources">>, Caps)),
        List = modern(Pid, <<"skills/list">>, #{}),
        ?assertEqual(<<"complete">>, maps:get(<<"resultType">>, List)),
        ?assertEqual(0, maps:get(<<"ttlMs">>, List)),
        ?assertEqual(2, length(maps:get(<<"skills">>, List))),
        Get = modern(Pid, <<"skills/get">>, #{<<"uri">> => ?MD_URI}),
        ?assertMatch({ok, _}, beamai_mcp_skills:validate_entry(maps:get(<<"skill">>, Get))),
        ?assertEqual(-32602, error_code(modern_raw(Pid, <<"skills/get">>,
                                                   #{<<"uri">> => <<"skill://nope/SKILL.md">>}))),
        ?assertEqual(-32602, error_code(modern_raw(Pid, <<"skills/list">>,
                                                   #{<<"cursor">> => <<"x">>}))),
        Dir = modern(Pid, <<"resources/directory/read">>, #{<<"uri">> => ?ROOT}),
        ?assertEqual(4, length(maps:get(<<"resources">>, Dir))),
        ?assertEqual(-32602, error_code(modern_raw(Pid, <<"resources/directory/read">>,
                                                   #{<<"uri">> => ?MD_URI}))),
        %% skill 文件走标准的 resources/list / resources/read
        Resources = maps:get(<<"resources">>, modern(Pid, <<"resources/list">>, #{})),
        ?assertEqual(5, length(Resources)),
        Read = modern(Pid, <<"resources/read">>, #{<<"uri">> => ?POLICY_URI}),
        ?assertMatch([#{<<"text">> := <<"三十天内可退。"/utf8>>}], maps:get(<<"contents">>, Read)),
        %% 目录外 / 往上跳的 URI：普通的「资源不存在」
        ?assertEqual(-32602, error_code(modern_raw(Pid, <<"resources/read">>,
                                                   #{<<"uri">> => <<?ROOT/binary, "/../x">>})))
    after
        beamai_mcp_server:stop(Pid)
    end.

server_gate_and_legacy() ->
    {ok, Pid} = beamai_mcp_server:start_link(#{skills => [refunds()], server_info => #{}}),
    try
        %% 客户端没声明：skills/* 与 skill 文件读取都是 -32021；resources/list 不列 skill 文件
        ?assertEqual(-32021, error_code(modern_raw(Pid, <<"skills/list">>, #{}, #{}))),
        ?assertEqual(-32021, error_code(modern_raw(Pid, <<"resources/read">>,
                                                   #{<<"uri">> => ?MD_URI}, #{}))),
        ?assertEqual([], maps:get(<<"resources">>,
                                  modern(Pid, <<"resources/list">>, #{}, #{}))),
        %% legacy：initialize 里声明了扩展就能用（结果不带 resultType，但带必填的缓存字段）
        legacy_init(Pid, #{<<"extensions">> => #{?EXT => #{}}}),
        #{<<"result">> := LegacyList} = legacy(Pid, <<"skills/list">>, #{}),
        ?assertNot(maps:is_key(<<"resultType">>, LegacyList)),
        ?assertEqual(<<"private">>, maps:get(<<"cacheScope">>, LegacyList)),
        #{<<"result">> := #{<<"contents">> := [_]}} =
            legacy(Pid, <<"resources/read">>, #{<<"uri">> => ?MD_URI})
    after
        beamai_mcp_server:stop(Pid)
    end,
    {ok, Pid2} = beamai_mcp_server:start_link(#{skills => [refunds()], server_info => #{}}),
    try
        legacy_init(Pid2, #{}),
        ?assertMatch(#{<<"error">> := #{<<"code">> := -32021}},
                     legacy(Pid2, <<"skills/list">>, #{}))
    after
        beamai_mcp_server:stop(Pid2)
    end.

server_function_source_and_overrides() ->
    %% skills 是函数：每次请求现取
    Counter = counters:new(1, []),
    Fun = fun() ->
              counters:add(Counter, 1, 1),
              case counters:get(Counter, 1) of
                  1 -> [refunds()];
                  _ -> [refunds(), live()]
              end
          end,
    {ok, Pid} = beamai_mcp_server:start_link(#{skills => Fun, server_info => #{}}),
    try
        ?assertEqual(1, length(maps:get(<<"skills">>, modern(Pid, <<"skills/list">>, #{})))),
        ?assertEqual(2, length(maps:get(<<"skills">>, modern(Pid, <<"skills/list">>, #{}))))
    after
        beamai_mcp_server:stop(Pid)
    end,
    %% 函数给出坏定义：内部错误，不崩
    {ok, Pid2} = beamai_mcp_server:start_link(#{skills => fun() -> [#{name => <<"X">>}] end,
                                                server_info => #{}}),
    try
        ?assertEqual(-32603, error_code(modern_raw(Pid2, <<"skills/list">>, #{})))
    after
        beamai_mcp_server:stop(Pid2)
    end,
    %% 显式写的扩展设置优先
    {ok, Pid3} = beamai_mcp_server:start_link(#{skills => [refunds()], server_info => #{},
                                                extensions => #{?EXT => #{}}}),
    try
        Caps = maps:get(<<"capabilities">>, modern(Pid3, <<"server/discover">>, #{}, #{})),
        ?assertEqual(#{}, maps:get(?EXT, maps:get(<<"extensions">>, Caps)))
    after
        beamai_mcp_server:stop(Pid3)
    end,
    %% 没配 skills、没声明扩展：skills/* 是未知方法，宿主可以用 methods 自己实现
    {ok, Pid4} = beamai_mcp_server:start_link(
                   #{server_info => #{},
                     methods => #{<<"skills/get">> => fun(_) -> {ok, #{<<"own">> => true}} end}}),
    try
        ?assertEqual(-32601, error_code(modern_raw(Pid4, <<"skills/list">>, #{}))),
        ?assertEqual(true, maps:get(<<"own">>, modern(Pid4, <<"skills/get">>, #{})))
    after
        beamai_mcp_server:stop(Pid4)
    end,
    %% 定义有错：server 起不来
    process_flag(trap_exit, true),
    ?assertMatch({error, {{invalid_skills_catalog, _}, _}},
                 beamai_mcp_server:start_link(#{skills => [#{name => <<"Bad">>}]})),
    process_flag(trap_exit, false).

%% legacy 的扩展闸看 initialize 声明的能力（原来对 `legacy' 做 maps:get，task 结果直接崩 server）
legacy_extension_gate_uses_session() ->
    Tool = #mcp_tool{name = <<"start">>, description = <<"s">>, input_schema = #{},
                     handler = fun(_) -> {task, <<"t-1">>, <<"queued">>, 10, 60000} end},
    Start = fun() ->
                {ok, P} = beamai_mcp_server:start_link(
                            #{tools => [Tool], server_info => #{},
                              extensions => #{<<"io.modelcontextprotocol/tasks">> => #{}}}),
                P
            end,
    Call = #{<<"name">> => <<"start">>, <<"arguments">> => #{}},
    Pid = Start(),
    try
        legacy_init(Pid, #{}),
        ?assertMatch(#{<<"error">> := #{<<"code">> := -32021}}, legacy(Pid, <<"tools/call">>, Call)),
        ?assert(is_process_alive(Pid))
    after
        beamai_mcp_server:stop(Pid)
    end,
    Pid2 = Start(),
    try
        legacy_init(Pid2, #{<<"extensions">> => #{<<"io.modelcontextprotocol/tasks">> => #{}}}),
        ?assertMatch(#{<<"result">> := #{<<"resultType">> := <<"task">>}},
                     legacy(Pid2, <<"tools/call">>, Call))
    after
        beamai_mcp_server:stop(Pid2)
    end.

%%====================================================================
%% 辅助
%%====================================================================

modern(Pid, Method, Params) ->
    modern(Pid, Method, Params, #{<<"extensions">> => #{?EXT => #{}}}).

modern(Pid, Method, Params, Caps) ->
    #{<<"result">> := Result} = modern_raw(Pid, Method, Params, Caps),
    Result.

modern_raw(Pid, Method, Params) ->
    modern_raw(Pid, Method, Params, #{<<"extensions">> => #{?EXT => #{}}}).

modern_raw(Pid, Method, Params, Caps) ->
    Req = #{<<"jsonrpc">> => <<"2.0">>, <<"id">> => 1, <<"method">> => Method,
            <<"params">> => Params#{<<"_meta">> => #{
                ?MCP_META_PROTOCOL_VERSION => ?MCP_MODERN_PROTOCOL_VERSION,
                ?MCP_META_CLIENT_CAPABILITIES => Caps}}},
    {ok, Body} = beamai_mcp_server:handle_request(Pid, Req),
    json:decode(Body).

legacy_init(Pid, Caps) ->
    #{<<"result">> := _} = legacy(Pid, <<"initialize">>,
                                  #{<<"protocolVersion">> => ?MCP_PROTOCOL_VERSION,
                                    <<"capabilities">> => Caps,
                                    <<"clientInfo">> => #{<<"name">> => <<"t">>}}),
    ok.

legacy(Pid, Method, Params) ->
    Req = #{<<"jsonrpc">> => <<"2.0">>, <<"id">> => 1, <<"method">> => Method,
            <<"params">> => Params},
    {ok, Body} = beamai_mcp_server:handle_request(Pid, Req),
    json:decode(Body).

error_code(#{<<"error">> := #{<<"code">> := Code}}) -> Code;
error_code(Other) -> {no_error, Other}.

mkdtemp() ->
    Dir = filename:join(os:getenv("TMPDIR", "/tmp"),
                        "beamai_mcp_skills_" ++ integer_to_list(erlang:unique_integer([positive]))),
    ok = file:make_dir(Dir),
    Dir.

rm_rf(Dir) ->
    ok = file:del_dir_r(Dir).
