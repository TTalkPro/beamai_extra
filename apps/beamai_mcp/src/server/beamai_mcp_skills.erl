%%%-------------------------------------------------------------------
%%% @doc Skills 扩展（`io.modelcontextprotocol/skills'，SEP-2640）的数据那一半。
%%%
%%% server 与 client 两侧共用：skill 的规范化（内存定义或磁盘目录）、清单项与
%%% `skills/list' / `skills/get' / `resources/directory/read' 的结果、skill 文件
%%% 作为标准资源的 `resources/list' / `resources/read'，以及规范要求**宿主**做的
%%% 校验（清单项形状、digest / size、frontmatter 逐字段相等、清单外文件、上限）。
%%%
%%% == 规范要点（以 ext-skills 的 skills.mdx / schema.ts 为准，SEP 是历史稿）==
%%%
%%% - skill 是一棵文件：`skill://<skill-path>/SKILL.md' 加若干附属文件；
%%%   `<skill-path>' 可以多段，**最后一段必须等于** frontmatter 的 `name'。
%%% - `SKILL.md' 以 YAML frontmatter 开头，至少有 `name' 与 `description'
%%%   （见 {@link beamai_mcp_frontmatter}）。
%%% - 清单项 `{uri, frontmatter, resources}'：`resources' 要么是**完整**的文件表
%%%   （每个文件恰好一次，含 `SKILL.md' 自己，每项 `{uri, digest, size}'），要么是
%%%   字符串 `"dynamic"'。`digest' = `sha256:' + 64 位小写 hex，`size' 按原始字节。
%%% - 目录是 `inode/directory' 资源，URI 不带尾斜杠，只列直接子项。
%%% - 上限：每个 skill 512 个文件、合计 16 MiB。
%%%
%%% == 目录来源 ==
%%%
%%% - 内存定义（server 选项 `skills'）：见 {@link skill/2}。
%%% - 磁盘目录（server 选项 `skills_dir'）：见 {@link load_dir/2}。有 `skills.json'
%%%   清单时按旧格式加载（URI 仍是 `skill://<name>/SKILL.md'）；没有清单时把
%%%   每个含 `SKILL.md' 的子目录当成一个 skill（相对路径即 `<skill-path>'）。
%%%   磁盘文件每次读取都重新核对加载时的 digest / size；符号链接与隐藏文件不发。
%%%
%%% 旧接口 `load/2'、`list/2'、`read/2' 保留，行为向后兼容。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_mcp_skills).

-include("beamai_mcp.hrl").
-include_lib("kernel/include/file.hrl").

%% 旧接口
-export([load/2, list/2, read/2]).

%% 装配
-export([skill/1, skill/2, catalog/1, catalog/2, load_dir/2, merge/2]).

%% wire 结果
-export([entry/1, list/3, list_result/3, get_result/2, read_result/2,
         directory_result/2, resources/1, is_file_uri/2,
         extension_settings/0]).

%% 宿主侧校验
-export([validate_entry/1, is_dynamic/1, check_limits/1, check_limits/2,
         content_bytes/1, verify_file/3, verify_frontmatter/2,
         verify_frontmatter/3]).

%% 工具
-export([sha256_digest/1, valid_name/1, skill_root/1, resolve_reference/2]).

-define(SKILL_FILE, <<"SKILL.md">>).
-define(DIRECTORY_MIME, <<"inode/directory">>).
-define(DYNAMIC, <<"dynamic">>).
-define(MAX_FILES, 512).
-define(MAX_BYTES, 16777216).
-define(DEFAULT_PAGE_SIZE, 100).

-type catalog() :: #{binary() => #mcp_skill{}}.
-type definition() :: map() | #mcp_skill{}.
-type verification_error() :: {skill_verification_failed, atom(), map()}.
-type invalid_skill() :: {invalid_skill, atom(), map()}.
-type cursor() :: binary() | undefined.
-type list_page() :: {ok, [map()], cursor()} | {error, invalid_cursor}.
-type read_error() :: not_found | {verification_failed, binary()}.
-export_type([catalog/0, definition/0, verification_error/0, invalid_skill/0,
              cursor/0, list_page/0, read_error/0]).

%%====================================================================
%% 旧接口
%%====================================================================

%% @doc 从磁盘目录加载并核对目录（等价于 `load_dir(Dir, #{})'）。
%%
%% PageSize 只为兼容旧签名；目录大小不再受它限制（`skills/list' 用它分页）。
-spec load(binary() | file:filename_all(), pos_integer()) -> {ok, catalog()} | {error, term()}.
load(Dir, PageSize) when is_integer(PageSize), PageSize > 0 ->
    load_dir(Dir, #{}).

%% @doc 按名字排序、偏移游标分页（每页 100）；`undefined' 表示没有下一页。
-spec list(catalog(), cursor()) -> list_page().
list(Catalog, Cursor) ->
    list(Catalog, Cursor, ?DEFAULT_PAGE_SIZE).

%% @doc 读一个 skill 文件的原始字节（磁盘文件先核对 digest / size）。
%%
%% 返回字节与它所属的 skill；对 `SKILL.md' 与旧版行为相同。
-spec read(catalog(), binary()) -> {ok, binary(), #mcp_skill{}} | {error, read_error()}.
read(Catalog, Uri) when is_binary(Uri) ->
    case find_file(Catalog, Uri) of
        {ok, Skill, File} ->
            case file_bytes(File) of
                {ok, Bytes} -> {ok, Bytes, Skill};
                {error, _} = Error -> Error
            end;
        error ->
            {error, not_found}
    end.

%%====================================================================
%% 装配
%%====================================================================

%% @doc 同 `skill/2'，不带选项。
-spec skill(term()) -> {ok, #mcp_skill{}} | {error, invalid_skill()}.
skill(Definition) ->
    skill(Definition, #{}).

%% @doc skill 定义 → 规范化的 `#mcp_skill{}'（装配期校验都在这里）。
%%
%% 两种给法：
%% - **结构化**：`#{name, description, body}'（可加 `frontmatter' 额外字段），
%%   `SKILL.md' 由本模块拼：frontmatter + 空行 + body；
%% - **现成文件**：`#{skill_md => <<"---\nname: …">>}'，原样发，frontmatter
%%   从文本里解析（或用 `frontmatter' 直接给，省掉解析）。
%%
%% 其余键：`path'（`<skill-path>'，可多段，缺省 = name，最后一段必须等于
%% name）、`scheme'（缺省 `skill'）、`files'（附属文件
%% `#{<<"references/GUIDE.md">> => Bytes | #{content, mime_type, text}}'）、
%% `dynamic'（清单里 `resources' 写 `"dynamic"'）、`meta'（清单项的 `_meta'）、
%% `allow_oversize'（超过 512 文件 / 16 MiB 也放行）。Opts：`parse_yaml'、
%% `allow_oversize'。已经规范化的 `#mcp_skill{}' 原样返回。
-spec skill(term(), map()) -> {ok, #mcp_skill{}} | {error, invalid_skill()}.
skill(#mcp_skill{} = Skill, _Opts) ->
    {ok, Skill};
skill(Definition, Opts) when is_map(Definition), is_map(Opts) ->
    try
        {ok, normalize(Definition, Opts)}
    catch
        throw:{invalid_skill, _, _} = Reason -> {error, Reason}
    end;
skill(Other, _Opts) ->
    {error, {invalid_skill, not_a_definition, #{definition => Other}}}.

%% @doc 同 `catalog/2'，不带选项。
-spec catalog([definition()]) -> {ok, catalog()} | {error, term()}.
catalog(Definitions) ->
    catalog(Definitions, #{}).

%% @doc 一组定义 → 目录（按 `SKILL.md' URI 索引）；同一个 URI 两次 ⇒ 报错。
-spec catalog(term(), map()) -> {ok, catalog()} | {error, term()}.
catalog(Definitions, Opts) when is_list(Definitions) ->
    lists:foldl(
      fun(_Def, {error, _} = Error) -> Error;
         (Def, {ok, Acc}) ->
              case skill(Def, Opts) of
                  {ok, Skill} -> add_skill(Skill, Acc);
                  {error, _} = Error -> Error
              end
      end, {ok, #{}}, Definitions);
catalog(_Other, _Opts) ->
    {error, {invalid_skill, not_a_list, #{}}}.

%% @doc 合并两份目录；URI 撞了 ⇒ `{error, {duplicate_skill_uri, Uri}}'。
-spec merge(catalog(), catalog()) -> {ok, catalog()} | {error, term()}.
merge(A, B) ->
    maps:fold(fun(_Uri, _Skill, {error, _} = Error) -> Error;
                 (_Uri, Skill, {ok, Acc}) -> add_skill(Skill, Acc)
              end, {ok, A}, B).

%% @doc 从磁盘目录加载目录（见模块头注）。Opts：`parse_yaml'、`allow_oversize'。
-spec load_dir(binary() | file:filename_all(), map()) -> {ok, catalog()} | {error, term()}.
load_dir(Dir, Opts) when is_map(Opts) ->
    Root = to_bin(filename:absname(Dir)),
    case safe_existing_dir(Root) of
        ok ->
            ManifestPath = filename:join(Root, <<"skills.json">>),
            case file:read_link_info(ManifestPath) of
                {error, enoent} ->
                    discover(Root, Opts);
                {ok, #file_info{type = regular}} ->
                    case file:read_file(ManifestPath) of
                        {ok, Body} -> decode_manifest(Root, Body, Opts);
                        {error, Reason} -> {error, {manifest_read, Reason}}
                    end;
                {ok, _} ->
                    {error, {unsafe_path, ManifestPath}};
                {error, Reason} ->
                    {error, Reason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

%%====================================================================
%% wire 结果
%%====================================================================

%% @doc skill → 清单项 `{uri, frontmatter, resources}'。
%%
%% 另带旧版的 `name' / `size' / `sha256' / `path' 四个字段（向后兼容；规范的
%% 客户端会忽略不认识的字段）。
-spec entry(#mcp_skill{}) -> map().
entry(#mcp_skill{name = Name, uri = Uri, size = Size, sha256 = Sha,
                 frontmatter = Fm, files = Files, dynamic = Dynamic,
                 meta = Meta}) ->
    Resources = case Dynamic of
        true -> ?DYNAMIC;
        false -> [#{<<"uri">> => U, <<"digest">> => D, <<"size">> => S}
                  || #{uri := U, digest := D, size := S} <- Files]
    end,
    Base = #{
        <<"uri">> => Uri,
        <<"frontmatter">> => Fm,
        <<"resources">> => Resources,
        <<"name">> => Name,
        <<"size">> => Size,
        <<"sha256">> => Sha,
        <<"path">> => ?SKILL_FILE
    },
    case Meta of
        M when is_map(M) -> Base#{<<"_meta">> => M};
        _ -> Base
    end.

%% @doc 按 (name, uri) 排序、偏移游标分页；清单项不跨页。
-spec list(catalog(), cursor(), pos_integer()) -> list_page().
list(Catalog, undefined, PageSize) ->
    list(Catalog, <<"0">>, PageSize);
list(Catalog, Cursor, PageSize) when is_binary(Cursor), is_integer(PageSize),
                                     PageSize > 0 ->
    Entries = sorted_skills(Catalog),
    case cursor_offset(Cursor) of
        {ok, Offset} when Offset =< length(Entries) ->
            Page = lists:sublist(lists:nthtail(Offset, Entries), PageSize),
            Next = Offset + length(Page),
            NextCursor = case Next >= length(Entries) of
                true -> undefined;
                false -> integer_to_binary(Next)
            end,
            {ok, [entry(S) || S <- Page], NextCursor};
        _ ->
            {error, invalid_cursor}
    end;
list(_Catalog, _Cursor, _PageSize) ->
    {error, invalid_cursor}.

%% @doc `skills/list' 的结果（缺省带「不缓存」的 `ttlMs' / `cacheScope'，规范必填）。
-spec list_result(catalog(), cursor(), pos_integer()) -> {ok, map()} | {error, invalid_cursor}.
list_result(Catalog, Cursor, PageSize) ->
    case list(Catalog, Cursor, PageSize) of
        {ok, Entries, undefined} ->
            {ok, no_cache(#{<<"skills">> => Entries})};
        {ok, Entries, Next} ->
            {ok, no_cache(#{<<"skills">> => Entries, <<"nextCursor">> => Next})};
        {error, _} = Error ->
            Error
    end.

%% @doc `skills/get' 的结果；这个 URI 上没有 skill ⇒ `{error, not_found}'。
-spec get_result(catalog(), term()) -> {ok, map()} | {error, not_found}.
get_result(Catalog, Uri) when is_binary(Uri) ->
    case maps:get(Uri, Catalog, undefined) of
        undefined -> {error, not_found};
        Skill -> {ok, no_cache(#{<<"skill">> => entry(Skill)})}
    end;
get_result(_Catalog, _Uri) ->
    {error, not_found}.

%% @doc `resources/read' 的结果（skill 文件）：文本给 `text'，二进制给 base64 `blob'。
%%
%% 另带旧版的 `size' 与 `sha256'（裸 hex）两个字段。
-spec read_result(catalog(), binary()) -> {ok, map()} | {error, read_error()}.
read_result(Catalog, Uri) ->
    case find_file(Catalog, Uri) of
        {ok, _Skill, File} ->
            case file_bytes(File) of
                {ok, Bytes} -> {ok, #{<<"contents">> => [file_content(File, Bytes)]}};
                {error, _} = Error -> Error
            end;
        error ->
            {error, not_found}
    end.

%% @doc `resources/directory/read' 的结果：只列**直接**子项（文件与子目录）。
%%
%% 目录 = 任何 skill 文件 URI 的真前缀路径（包括 skill 根之上的命名空间），
%% 不带尾斜杠；不是目录 ⇒ `{error, not_a_directory}'。
-spec directory_result(catalog(), term()) -> {ok, map()} | {error, not_a_directory}.
directory_result(Catalog, Uri) when is_binary(Uri), Uri =/= <<>> ->
    case binary:last(Uri) of
        $/ ->
            {error, not_a_directory};
        _ ->
            Prefix = <<Uri/binary, "/">>,
            PrefixLen = byte_size(Prefix),
            Children = lists:foldl(
                fun(#{uri := FileUri, mime_type := Mime}, Acc) ->
                    case FileUri of
                        <<Prefix:PrefixLen/binary, Tail/binary>> ->
                            case binary:split(Tail, <<"/">>) of
                                [Name] ->
                                    Acc#{FileUri => #{<<"uri">> => FileUri,
                                                      <<"name">> => Name,
                                                      <<"mimeType">> => Mime}};
                                [DirName, _] ->
                                    DirUri = <<Prefix/binary, DirName/binary>>,
                                    Acc#{DirUri => #{<<"uri">> => DirUri,
                                                     <<"name">> => DirName,
                                                     <<"mimeType">> => ?DIRECTORY_MIME}}
                            end;
                        _ ->
                            Acc
                    end
                end, #{}, all_files(Catalog)),
            case map_size(Children) of
                0 -> {error, not_a_directory};
                _ ->
                    Sorted = [maps:get(K, Children) || K <- lists:sort(maps:keys(Children))],
                    {ok, no_cache(#{<<"resources">> => Sorted})}
            end
    end;
directory_result(_Catalog, _Uri) ->
    {error, not_a_directory}.

%% @doc skill 文件作为标准 `Resource'（给 `resources/list'）：每个文件一项。
-spec resources(catalog()) -> [map()].
resources(Catalog) ->
    lists:append(
      [[resource_item(Skill, File) || File <- Files]
       || #mcp_skill{files = Files} = Skill <- sorted_by_uri(Catalog)]).

%% @doc 这个 URI 是不是目录里某个 skill 的文件。
-spec is_file_uri(catalog(), binary()) -> boolean().
is_file_uri(Catalog, Uri) ->
    find_file(Catalog, Uri) =/= error.

%% @doc 对外声明的扩展设置：所有目录都答得了 `resources/directory/read'。
-spec extension_settings() -> map().
extension_settings() ->
    #{<<"directoryRead">> => true}.

%%====================================================================
%% 宿主侧校验
%%====================================================================

%% @doc 清单项的形状校验；不合规的项宿主 MUST NOT 加载。
-spec validate_entry(term()) -> {ok, map()} | {error, verification_error()}.
validate_entry(Entry) ->
    try
        {ok, do_validate_entry(Entry)}
    catch
        throw:{skill_verification_failed, _, _} = Reason -> {error, Reason}
    end.

%% @doc 清单项的 `resources' 是不是 `"dynamic"'。
-spec is_dynamic(map()) -> boolean().
is_dynamic(#{<<"resources">> := ?DYNAMIC}) -> true;
is_dynamic(_) -> false.

%% @doc 同 `check_limits/2'，用规范的缺省上限（512 文件 / 16 MiB）。
-spec check_limits(map()) -> ok | {error, verification_error()}.
check_limits(Entry) ->
    check_limits(Entry, #{}).

%% @doc 上限：宿主必须支持到 512 个文件 / 16 MiB，超过的可以拒。
%%
%% Opts `max_files' / `max_bytes' 改上限；`"dynamic"' 的项没有清单可量，不拦。
-spec check_limits(map(), map()) -> ok | {error, verification_error()}.
check_limits(Entry, Opts) ->
    case is_dynamic(Entry) of
        true ->
            ok;
        false ->
            Resources = maps:get(<<"resources">>, Entry, []),
            Uri = maps:get(<<"uri">>, Entry, undefined),
            Total = lists:sum([maps:get(<<"size">>, R, 0) || R <- Resources]),
            MaxFiles = maps:get(max_files, Opts, ?MAX_FILES),
            MaxBytes = maps:get(max_bytes, Opts, ?MAX_BYTES),
            if
                length(Resources) > MaxFiles ->
                    {error, failure(too_many_files,
                                    #{uri => Uri, files => length(Resources)})};
                Total > MaxBytes ->
                    {error, failure(too_large, #{uri => Uri, bytes => Total})};
                true ->
                    ok
            end
    end.

%% @doc `resources/read' 结果里的一块 content → 原始字节（`text' 即 UTF-8，`blob' 解 base64）。
-spec content_bytes(map()) -> {ok, binary()} | {error, verification_error()}.
content_bytes(#{<<"text">> := Text}) when is_binary(Text) ->
    {ok, Text};
content_bytes(#{<<"blob">> := Blob} = Content) when is_binary(Blob) ->
    try {ok, base64:decode(Blob)}
    catch _:_ -> {error, failure(bad_blob, #{uri => maps:get(<<"uri">>, Content, undefined)})}
    end;
content_bytes(Content) ->
    Uri = case Content of
        #{<<"uri">> := U} -> U;
        _ -> undefined
    end,
    {error, failure(no_content, #{uri => Uri})}.

%% @doc 核对读回来的字节：URI 必须在清单里，`size' 与 `digest' 都要对上。
%%
%% `"dynamic"' 的项无从核对：只确认 URI 在 skill 目录之内。
-spec verify_file(map(), binary(), binary()) -> ok | {error, verification_error()}.
verify_file(Entry, Uri, Bytes) when is_binary(Bytes) ->
    case is_dynamic(Entry) of
        true ->
            case within_skill(Entry, Uri) of
                true -> ok;
                false -> {error, failure(unlisted_file, #{uri => Uri})}
            end;
        false ->
            Listed = [R || #{<<"uri">> := U} = R <- maps:get(<<"resources">>, Entry, []),
                           U =:= Uri],
            case Listed of
                [] ->
                    {error, failure(unlisted_file, #{uri => Uri})};
                [#{<<"size">> := Size, <<"digest">> := Digest} | _] ->
                    if
                        Size =/= byte_size(Bytes) ->
                            {error, failure(size_mismatch,
                                            #{uri => Uri, expected => Size,
                                              actual => byte_size(Bytes)})};
                        true ->
                            case sha256_digest(Bytes) of
                                Digest -> ok;
                                _ -> {error, failure(digest_mismatch, #{uri => Uri})}
                            end
                    end
            end
    end.

%% @doc 同 `verify_frontmatter/3'，用内置子集解析器。
-spec verify_frontmatter(map(), binary()) -> {ok, map()} | {error, verification_error()}.
verify_frontmatter(Entry, SkillMd) ->
    verify_frontmatter(Entry, SkillMd, #{}).

%% @doc 取回的 `SKILL.md' 的 frontmatter 必须与清单项的 `frontmatter' **逐字段相等**。
%%
%% 解析不了（超出内置子集、又没给 `parse_yaml'）同样按校验失败：读不懂就不加载。
-spec verify_frontmatter(map(), binary(), map()) -> {ok, map()} | {error, verification_error()}.
verify_frontmatter(Entry, SkillMd, Opts) ->
    Uri = maps:get(<<"uri">>, Entry, undefined),
    case beamai_mcp_frontmatter:parse(SkillMd, Opts) of
        none ->
            {error, failure(no_frontmatter, #{uri => Uri})};
        {error, {frontmatter_unparsed, Why, Line}} ->
            {error, failure(frontmatter_unparsed,
                            #{uri => Uri, message => Why, line => Line})};
        {ok, Fm} ->
            Listed = maps:get(<<"frontmatter">>, Entry, #{}),
            case is_map(Listed) andalso Fm == Listed of
                true ->
                    {ok, Fm};
                false ->
                    ListedMap = case is_map(Listed) of
                        true -> Listed;
                        false -> #{}
                    end,
                    Keys = lists:usort(maps:keys(Fm) ++ maps:keys(ListedMap)),
                    Fields = [K || K <- Keys,
                                   not (maps:get(K, Fm, undefined) ==
                                        maps:get(K, ListedMap, undefined))],
                    {error, failure(frontmatter_mismatch,
                                    #{uri => Uri, fields => Fields})}
            end
    end.

%%====================================================================
%% 工具
%%====================================================================

%% @doc 原始字节 → `<<"sha256:<64 位小写 hex>">>'。
-spec sha256_digest(binary()) -> binary().
sha256_digest(Bytes) ->
    <<"sha256:", (hex_sha256(Bytes))/binary>>.

%% @doc 名字合不合 Agent Skills 的命名规则：小写字母 / 数字 / 连字符，不以
%% 连字符起止、不连着两个连字符，至多 64 字节。
-spec valid_name(term()) -> boolean().
valid_name(Name) when is_binary(Name), byte_size(Name) > 0, byte_size(Name) =< 64 ->
    re:run(Name, <<"^[a-z0-9]+(-[a-z0-9]+)*$">>) =/= nomatch;
valid_name(_) ->
    false.

%% @doc `SKILL.md' 的 URI → skill 根（去掉 `/SKILL.md'）；不是 ⇒ `undefined'。
-spec skill_root(term()) -> binary() | undefined.
skill_root(Uri) when is_binary(Uri), byte_size(Uri) > 9 ->
    RootLen = byte_size(Uri) - 9,
    case Uri of
        <<Root:RootLen/binary, "/SKILL.md">> -> Root;
        _ -> undefined
    end;
skill_root(_) ->
    undefined.

%% @doc `SKILL.md' 里的相对引用 → 绝对 URI（相对 skill 根解析；不许往上跳）。
-spec resolve_reference(binary(), binary()) -> {ok, binary()} | {error, invalid_path}.
resolve_reference(SkillMdUri, Rel) ->
    case {skill_root(SkillMdUri), clean_segments(Rel)} of
        {undefined, _} -> {error, invalid_path};
        {_, error} -> {error, invalid_path};
        {Root, {ok, Segments}} -> {ok, join_uri(Root, Segments)}
    end.

%%====================================================================
%% 内部：规范化
%%====================================================================

invalid(Why, Detail) ->
    throw({invalid_skill, Why, Detail}).

normalize(D, Opts) ->
    SkillMd = maps:get(skill_md, D, undefined),
    GivenFm = case maps:get(frontmatter, D, undefined) of
        undefined -> undefined;
        F when is_map(F) -> stringify_keys(F);
        _ -> invalid(bad_frontmatter, #{name => maps:get(name, D, undefined)})
    end,
    Fm = case SkillMd of
        undefined ->
            ExtraFm = case GivenFm of
                undefined -> #{};
                _ -> maps:without([<<"name">>, <<"description">>], GivenFm)
            end,
            ExtraFm#{<<"name">> => maybe_bin(maps:get(name, D, undefined)),
                   <<"description">> => maybe_bin(maps:get(description, D, undefined))};
        Given when is_binary(Given), GivenFm =/= undefined ->
            GivenFm;
        Given when is_binary(Given) ->
            case beamai_mcp_frontmatter:parse(Given, Opts) of
                {ok, Parsed} -> Parsed;
                none -> invalid(no_frontmatter, #{name => maps:get(name, D, undefined)});
                {error, Why} -> invalid(frontmatter_unparsed, #{reason => Why})
            end;
        _ ->
            invalid(bad_skill_md, #{name => maps:get(name, D, undefined)})
    end,
    Name = maps:get(<<"name">>, Fm, undefined),
    check_name_and_description(Fm),
    case {SkillMd, maybe_bin(maps:get(name, D, undefined))} of
        {undefined, _} -> ok;
        {_, undefined} -> ok;
        {_, Name} -> ok;
        {_, GivenName} -> invalid(name_mismatch, #{name => GivenName, frontmatter_name => Name})
    end,
    SkillPath = to_bin(maps:get(path, D, Name)),
    Segments = case clean_segments(SkillPath) of
        {ok, Segs} -> Segs;
        error -> invalid(unsafe_path, #{path => SkillPath})
    end,
    case lists:last(Segments) of
        Name -> ok;
        _ -> invalid(path_name_mismatch, #{path => SkillPath, name => Name})
    end,
    Scheme = to_bin(maps:get(scheme, D, <<"skill">>)),
    Root = <<Scheme/binary, "://", SkillPath/binary>>,
    Md = case SkillMd of
        undefined ->
            Body = to_bin(maps:get(body, D, <<>>)),
            <<(beamai_mcp_frontmatter:emit(Fm))/binary, "\n", Body/binary>>;
        _ ->
            SkillMd
    end,
    SkillFile = (memory_file(Root, ?SKILL_FILE, Md, #{}))#{
        mime_type => <<"text/markdown">>},
    Extra = [memory_extra_file(Root, Rel, Content, Name)
             || {Rel, Content} <- lists:sort([{to_bin(K), V}
                                              || {K, V} <- maps:to_list(
                                                             maps:get(files, D, #{}))])],
    Files = [SkillFile | Extra],
    Uris = [U || #{uri := U} <- Files],
    case length(lists:usort(Uris)) =:= length(Uris) of
        true -> ok;
        false -> invalid(duplicate_file, #{name => Name})
    end,
    AllowOversize = maps:get(allow_oversize, D, maps:get(allow_oversize, Opts, false)),
    check_size_limits(Name, Files, AllowOversize),
    #mcp_skill{
        name = Name,
        uri = <<Root/binary, "/SKILL.md">>,
        path = undefined,
        size = byte_size(Md),
        sha256 = hex_sha256(Md),
        root = Root,
        skill_path = SkillPath,
        frontmatter = Fm,
        files = Files,
        dynamic = maps:get(dynamic, D, false) =:= true,
        meta = case maps:get(meta, D, undefined) of
            M when is_map(M) -> M;
            _ -> undefined
        end
    }.

check_name_and_description(Fm) ->
    Name = maps:get(<<"name">>, Fm, undefined),
    case valid_name(Name) of
        true -> ok;
        false -> invalid(invalid_name, #{name => Name})
    end,
    case maps:get(<<"description">>, Fm, undefined) of
        Desc when is_binary(Desc) ->
            case string:trim(Desc) of
                <<>> -> invalid(missing_description, #{name => Name});
                _ -> ok
            end;
        _ ->
            invalid(missing_description, #{name => Name})
    end.

memory_extra_file(Root, Rel0, Content, Name) ->
    Rel = case clean_segments(Rel0) of
        {ok, Segs} -> join_segments(Segs);
        error -> invalid(unsafe_path, #{path => Rel0})
    end,
    case Rel of
        ?SKILL_FILE -> invalid(skill_md_in_files, #{name => Name});
        _ -> ok
    end,
    {Bytes, Spec} = case Content of
        #{content := C} -> {to_bin(C), Content};
        C when is_binary(C); is_list(C) -> {to_bin(C), #{}};
        _ -> invalid(bad_file_content, #{path => Rel})
    end,
    memory_file(Root, Rel, Bytes, Spec).

memory_file(Root, Rel, Bytes, Spec) ->
    Mime = case maps:get(mime_type, Spec, undefined) of
        undefined -> guess_mime(Rel, Bytes);
        M -> to_bin(M)
    end,
    Text = case maps:get(text, Spec, undefined) of
        false -> false;
        true -> is_utf8(Bytes);
        undefined -> is_text(Mime, Bytes)
    end,
    file_map(Root, Rel, Mime, Text, Bytes, {bytes, Bytes}).

file_map(Root, Rel, Mime, Text, Bytes, Source) ->
    Hex = hex_sha256(Bytes),
    #{uri => <<Root/binary, "/", Rel/binary>>,
      rel => Rel,
      mime_type => Mime,
      text => Text,
      digest => <<"sha256:", Hex/binary>>,
      size => byte_size(Bytes),
      sha256 => Hex,
      source => Source}.

check_size_limits(_Name, _Files, true) ->
    ok;
check_size_limits(Name, Files, _) ->
    Total = lists:sum([S || #{size := S} <- Files]),
    case length(Files) > ?MAX_FILES orelse Total > ?MAX_BYTES of
        true -> invalid(too_large, #{name => Name, files => length(Files), bytes => Total});
        false -> ok
    end.

add_skill(#mcp_skill{uri = Uri} = Skill, Acc) ->
    case maps:is_key(Uri, Acc) of
        true -> {error, {duplicate_skill_uri, Uri}};
        false -> {ok, Acc#{Uri => Skill}}
    end.

%%====================================================================
%% 内部：磁盘目录
%%====================================================================

decode_manifest(Root, Body, Opts) ->
    try json:decode(Body) of
        Entries when is_list(Entries) ->
            load_manifest_entries(Root, Entries, Opts);
        #{<<"skills">> := Entries} when is_list(Entries) ->
            load_manifest_entries(Root, Entries, Opts);
        _ ->
            {error, invalid_manifest}
    catch
        _:_ -> {error, invalid_manifest}
    end.

load_manifest_entries(Root, Entries, Opts) ->
    try
        lists:foldl(fun(Entry, {ok, Acc}) ->
                            case add_skill(manifest_entry(Root, Entry, Opts), Acc) of
                                {ok, _} = Ok -> Ok;
                                {error, Reason} -> throw({error, Reason})
                            end
                    end, {ok, #{}}, Entries)
    catch
        throw:{error, Reason} -> {error, Reason};
        throw:{invalid_skill, _, _} = Reason -> {error, Reason}
    end.

%% 旧版清单项 `{name, path, size?, sha256?, description?}'：URI 仍是
%% `skill://<name>/SKILL.md'，`path' 只决定磁盘位置。
manifest_entry(Root, #{<<"name">> := Name, <<"path">> := Relative} = Entry, Opts)
  when is_binary(Name), is_binary(Relative) ->
    case Name =/= <<>> andalso binary:match(Name, <<"/">>) =:= nomatch
         andalso Name =/= <<".">> andalso Name =/= <<"..">> of
        true -> ok;
        false -> throw({error, invalid_manifest})
    end,
    SkillDir = safe_relative_path(Root, Relative),
    SkillMdPath = filename:join(SkillDir, ?SKILL_FILE),
    Content = case safe_regular_file(SkillMdPath) of
        ok ->
            case file:read_file(SkillMdPath) of
                {ok, C} -> C;
                {error, _} -> throw({error, {unsafe_skill_path, Relative}})
            end;
        {error, _} ->
            throw({error, {unsafe_skill_path, Relative}})
    end,
    ok = verify_manifest_pin(Entry, Content),
    Fm = case beamai_mcp_frontmatter:parse(Content, Opts) of
        {ok, #{<<"name">> := Name} = Parsed} ->
            Parsed;
        {ok, Parsed} ->
            invalid(name_mismatch, #{name => Name,
                                     frontmatter_name => maps:get(<<"name">>, Parsed, undefined)});
        none ->
            %% 旧版 SKILL.md 可以没有 frontmatter：照发，清单里合成一份；
            %% 按规范核对的客户端会拒绝加载它（no_frontmatter）
            logger:warning("MCP skill ~ts: SKILL.md has no YAML frontmatter; "
                           "spec-conforming clients will refuse to load it", [Name]),
            #{<<"name">> => Name,
              <<"description">> => case maps:get(<<"description">>, Entry, <<>>) of
                  D when is_binary(D) -> D;
                  _ -> <<>>
              end};
        {error, Why} ->
            invalid(frontmatter_unparsed, #{name => Name, reason => Why})
    end,
    disk_skill(<<"skill://", Name/binary>>, Name, Name, Fm, SkillDir, SkillMdPath,
               Content, Opts);
manifest_entry(_Root, _Entry, _Opts) ->
    throw({error, invalid_manifest}).

verify_manifest_pin(Entry, Content) ->
    SizeOk = case maps:get(<<"size">>, Entry, undefined) of
        undefined -> true;
        Size when is_integer(Size), Size >= 0 -> Size =:= byte_size(Content);
        _ -> throw({error, invalid_manifest})
    end,
    DigestOk = case maps:get(<<"sha256">>, Entry, undefined) of
        undefined -> true;
        <<"sha256:", Hex/binary>> -> string:lowercase(Hex) =:= hex_sha256(Content);
        Hex when is_binary(Hex) -> string:lowercase(Hex) =:= hex_sha256(Content);
        _ -> throw({error, invalid_manifest})
    end,
    case SizeOk andalso DigestOk of
        true -> ok;
        false -> throw({error, {verification_failed, <<"size_or_sha256_mismatch">>}})
    end.

%% 没有清单：每个含 SKILL.md 的子目录是一个 skill（相对路径 = `<skill-path>'），
%% 不再往它里面找别的 skill。
discover(Root, Opts) ->
    try
        Skills = discover_dir(Root, [], Opts),
        lists:foldl(fun(Skill, {ok, Acc}) ->
                            case add_skill(Skill, Acc) of
                                {ok, _} = Ok -> Ok;
                                {error, Reason} -> throw({error, Reason})
                            end
                    end, {ok, #{}}, Skills)
    catch
        throw:{error, Reason} -> {error, Reason};
        throw:{invalid_skill, _, _} = Reason -> {error, Reason}
    end.

discover_dir(Dir, RelSegments, Opts) ->
    lists:append(
      [case visible_entry(Dir, Name) of
           {directory, Path} ->
               Segments = RelSegments ++ [Name],
               SkillMd = filename:join(Path, ?SKILL_FILE),
               case safe_regular_file(SkillMd) of
                   ok -> [discovered_skill(Path, SkillMd, Segments, Opts)];
                   {error, _} -> discover_dir(Path, Segments, Opts)
               end;
           _ ->
               []
       end || Name <- list_dir(Dir)]).

discovered_skill(Dir, SkillMd, Segments, Opts) ->
    SkillPath = join_segments(Segments),
    Content = case file:read_file(SkillMd) of
        {ok, C} -> C;
        {error, Reason} -> throw({error, {skill_read, SkillPath, Reason}})
    end,
    Fm = case beamai_mcp_frontmatter:parse(Content, Opts) of
        {ok, Parsed} -> Parsed;
        none -> invalid(no_frontmatter, #{path => SkillPath});
        {error, Why} -> invalid(frontmatter_unparsed, #{path => SkillPath, reason => Why})
    end,
    check_name_and_description(Fm),
    Name = maps:get(<<"name">>, Fm),
    case lists:last(Segments) of
        Name -> ok;
        _ -> invalid(path_name_mismatch, #{path => SkillPath, name => Name})
    end,
    disk_skill(<<"skill://", SkillPath/binary>>, Name, SkillPath, Fm, Dir, SkillMd,
               Content, Opts).

disk_skill(Root, Name, SkillPath, Fm, Dir, SkillMdPath, Content, Opts) ->
    SkillFile = file_map(Root, ?SKILL_FILE, <<"text/markdown">>, is_utf8(Content),
                         Content, {file, SkillMdPath}),
    Extra = [disk_file(Root, Rel, Path)
             || {Rel, Path} <- lists:sort(walk_files(Dir, [])), Rel =/= ?SKILL_FILE],
    Files = [SkillFile | Extra],
    check_size_limits(Name, Files, maps:get(allow_oversize, Opts, false)),
    #mcp_skill{
        name = Name,
        uri = <<Root/binary, "/SKILL.md">>,
        path = SkillMdPath,
        size = byte_size(Content),
        sha256 = hex_sha256(Content),
        root = Root,
        skill_path = SkillPath,
        frontmatter = Fm,
        files = Files
    }.

disk_file(Root, Rel, Path) ->
    Bytes = case file:read_file(Path) of
        {ok, B} -> B;
        {error, Reason} -> throw({error, {skill_read, Rel, Reason}})
    end,
    Mime = guess_mime(Rel, Bytes),
    file_map(Root, Rel, Mime, is_text(Mime, Bytes), Bytes, {file, Path}).

%% skill 目录下的全部普通文件（递归）：隐藏文件 / 目录与符号链接不发。
walk_files(Dir, RelSegments) ->
    lists:append(
      [case visible_entry(Dir, Name) of
           {directory, Path} -> walk_files(Path, RelSegments ++ [Name]);
           {regular, Path} -> [{join_segments(RelSegments ++ [Name]), Path}];
           skip -> []
       end || Name <- list_dir(Dir)]).

list_dir(Dir) ->
    case file:list_dir(Dir) of
        {ok, Names} -> lists:sort([to_bin(N) || N <- Names]);
        {error, Reason} -> throw({error, {skill_read, Dir, Reason}})
    end.

visible_entry(_Dir, <<".", _/binary>>) ->
    skip;
visible_entry(Dir, Name) ->
    Path = filename:join(Dir, Name),
    case file:read_link_info(Path) of
        {ok, #file_info{type = directory}} -> {directory, Path};
        {ok, #file_info{type = regular}} -> {regular, Path};
        {ok, #file_info{type = symlink}} ->
            logger:warning("MCP skills: skipping symlink ~ts", [Path]),
            skip;
        _ -> skip
    end.

safe_relative_path(Root, Relative) ->
    Parts = [Part || Part <- binary:split(Relative, <<"/">>, [global]),
                     Part =/= <<>>, Part =/= <<".">>, Part =/= <<"..">>],
    Hidden = [Part || Part <- Parts, binary:first(Part) =:= $.],
    case Parts =:= [] orelse Hidden =/= [] of
        true -> throw({error, {unsafe_skill_path, Relative}});
        false -> filename:join([Root | Parts])
    end.

safe_existing_dir(Path) ->
    case file:read_link_info(Path) of
        {ok, #file_info{type = directory}} -> ok;
        {ok, _} -> {error, {unsafe_path, Path}};
        {error, Reason} -> {error, Reason}
    end.

safe_regular_file(Path) ->
    case file:read_link_info(Path) of
        {ok, #file_info{type = regular}} -> ok;
        {ok, _} -> {error, {unsafe_path, Path}};
        {error, Reason} -> {error, Reason}
    end.

%%====================================================================
%% 内部：读取与查找
%%====================================================================

find_file(Catalog, Uri) when is_binary(Uri) ->
    find_file_in(maps:values(Catalog), Uri);
find_file(_Catalog, _Uri) ->
    error.

find_file_in([], _Uri) ->
    error;
find_file_in([#mcp_skill{root = Root, files = Files} = Skill | Rest], Uri) ->
    RootLen = byte_size(Root),
    case Uri of
        <<Root:RootLen/binary, "/", _/binary>> ->
            case [F || #{uri := U} = F <- Files, U =:= Uri] of
                [File | _] -> {ok, Skill, File};
                [] -> find_file_in(Rest, Uri)
            end;
        _ ->
            find_file_in(Rest, Uri)
    end.

%% 磁盘文件每次读都重新核对加载时的 size / digest（被改过就不发）。
file_bytes(#{source := {bytes, Bytes}}) ->
    {ok, Bytes};
file_bytes(#{source := {file, Path}, size := Size, sha256 := Hex}) ->
    case safe_regular_file(Path) of
        ok ->
            case file:read_file(Path) of
                {ok, Bytes} ->
                    case byte_size(Bytes) =:= Size andalso hex_sha256(Bytes) =:= Hex of
                        true -> {ok, Bytes};
                        false -> {error, {verification_failed, <<"size_or_sha256_mismatch">>}}
                    end;
                {error, Reason} ->
                    {error, {verification_failed, atom_to_binary(Reason, utf8)}}
            end;
        {error, _} ->
            {error, {verification_failed, <<"unsafe_or_missing_file">>}}
    end.

file_content(#{uri := Uri, mime_type := Mime, text := Text, size := Size,
               sha256 := Hex}, Bytes) ->
    Base = #{<<"uri">> => Uri, <<"mimeType">> => Mime,
             <<"size">> => Size, <<"sha256">> => Hex},
    case Text of
        true -> Base#{<<"text">> => Bytes};
        false -> Base#{<<"blob">> => base64:encode(Bytes)}
    end.

resource_item(#mcp_skill{name = Name, frontmatter = Fm},
              #{uri := Uri, rel := Rel, mime_type := Mime, size := Size}) ->
    Base = #{<<"uri">> => Uri, <<"mimeType">> => Mime, <<"size">> => Size},
    case Rel of
        ?SKILL_FILE ->
            Item = Base#{<<"name">> => Name},
            case maps:get(<<"description">>, Fm, undefined) of
                D when is_binary(D) -> Item#{<<"description">> => D};
                _ -> Item
            end;
        _ ->
            Base#{<<"name">> => Rel}
    end.

all_files(Catalog) ->
    lists:append([Files || #mcp_skill{files = Files} <- maps:values(Catalog)]).

sorted_skills(Catalog) ->
    lists:sort(fun(#mcp_skill{name = NA, uri = UA}, #mcp_skill{name = NB, uri = UB}) ->
                       {NA, UA} =< {NB, UB}
               end, maps:values(Catalog)).

sorted_by_uri(Catalog) ->
    [maps:get(U, Catalog) || U <- lists:sort(maps:keys(Catalog))].

cursor_offset(Cursor) ->
    try binary_to_integer(Cursor) of
        N when N >= 0 -> {ok, N};
        _ -> error
    catch
        _:_ -> error
    end.

no_cache(Result) ->
    Result#{<<"ttlMs">> => 0, <<"cacheScope">> => <<"private">>}.

%%====================================================================
%% 内部：校验
%%====================================================================

failure(Reason, Detail) ->
    {skill_verification_failed, Reason, Detail}.

bad_entry(Uri, Why) ->
    throw(failure(bad_entry, #{uri => Uri, message => Why})).

do_validate_entry(Entry) when is_map(Entry) ->
    Uri = maps:get(<<"uri">>, Entry, undefined),
    Root = case skill_root(Uri) of
        undefined -> bad_entry(Uri, <<"uri is not a SKILL.md URI">>);
        R -> R
    end,
    Fm = maps:get(<<"frontmatter">>, Entry, undefined),
    case Fm of
        #{<<"name">> := N, <<"description">> := D} when is_binary(N), is_binary(D) -> ok;
        _ -> bad_entry(Uri, <<"frontmatter lacks name / description">>)
    end,
    case last_segment(Root) =:= maps:get(<<"name">>, Fm) of
        true -> ok;
        false -> bad_entry(Uri, <<"last path segment differs from frontmatter name">>)
    end,
    case maps:get(<<"resources">>, Entry, undefined) of
        ?DYNAMIC ->
            Entry;
        Resources when is_list(Resources) ->
            Prefix = <<Root/binary, "/">>,
            lists:foreach(fun(R) -> validate_resource(Uri, Prefix, R) end, Resources),
            ResUris = [maps:get(<<"uri">>, R) || R <- Resources],
            case length(lists:usort(ResUris)) =:= length(ResUris) of
                true -> ok;
                false -> bad_entry(Uri, <<"a file is listed twice">>)
            end,
            case lists:member(Uri, ResUris) of
                true -> Entry;
                false -> bad_entry(Uri, <<"resources lacks SKILL.md itself">>)
            end;
        _ ->
            bad_entry(Uri, <<"resources is neither a list nor \"dynamic\"">>)
    end;
do_validate_entry(_Other) ->
    bad_entry(undefined, <<"entry is not an object">>).

validate_resource(Uri, Prefix, #{<<"uri">> := RUri, <<"size">> := Size,
                                 <<"digest">> := Digest})
  when is_binary(RUri), is_integer(Size), Size >= 0, is_binary(Digest) ->
    case re:run(Digest, <<"^sha256:[0-9a-f]{64}$">>) of
        {match, _} -> ok;
        nomatch -> bad_entry(Uri, <<"digest is not sha256:<64 hex>">>)
    end,
    PrefixLen = byte_size(Prefix),
    case RUri of
        <<Prefix:PrefixLen/binary, _/binary>> -> ok;
        _ -> bad_entry(Uri, <<"resources lists a file outside the skill">>)
    end;
validate_resource(Uri, _Prefix, _R) ->
    bad_entry(Uri, <<"resource item must be {uri, digest, size}">>).

within_skill(Entry, Uri) ->
    case skill_root(maps:get(<<"uri">>, Entry, undefined)) of
        undefined ->
            false;
        Root ->
            Prefix = <<Root/binary, "/">>,
            PrefixLen = byte_size(Prefix),
            case Uri of
                <<Prefix:PrefixLen/binary, Rest/binary>> ->
                    clean_segments(Rest) =/= error;
                _ ->
                    false
            end
    end.

%%====================================================================
%% 内部：路径、MIME、字节
%%====================================================================

%% 相对路径 → 段表。空段 / `.' / `..' / 反斜杠 / 前导斜杠一律拒绝（不替调用方「修」路径）。
clean_segments(Path) when is_binary(Path), Path =/= <<>> ->
    Segments = binary:split(Path, <<"/">>, [global]),
    Bad = [S || S <- Segments,
                S =:= <<>> orelse S =:= <<".">> orelse S =:= <<"..">>
                    orelse binary:match(S, <<"\\">>) =/= nomatch],
    case Bad of
        [] -> {ok, Segments};
        _ -> error
    end;
clean_segments(_) ->
    error.

join_segments(Segments) ->
    iolist_to_binary(lists:join(<<"/">>, Segments)).

join_uri(Root, Segments) ->
    <<Root/binary, "/", (join_segments(Segments))/binary>>.

last_segment(Uri) ->
    lists:last(binary:split(Uri, <<"/">>, [global])).

guess_mime(Rel, Bytes) ->
    Ext = case binary:split(Rel, <<".">>, [global]) of
        [_] -> <<>>;
        Parts -> string:lowercase(lists:last(Parts))
    end,
    case mime_by_ext(Ext) of
        undefined ->
            case is_utf8(Bytes) of
                true -> <<"text/plain">>;
                false -> <<"application/octet-stream">>
            end;
        Mime ->
            Mime
    end.

mime_by_ext(<<"md">>) -> <<"text/markdown">>;
mime_by_ext(<<"markdown">>) -> <<"text/markdown">>;
mime_by_ext(<<"txt">>) -> <<"text/plain">>;
mime_by_ext(<<"json">>) -> <<"application/json">>;
mime_by_ext(<<"yaml">>) -> <<"application/yaml">>;
mime_by_ext(<<"yml">>) -> <<"application/yaml">>;
mime_by_ext(<<"html">>) -> <<"text/html">>;
mime_by_ext(<<"csv">>) -> <<"text/csv">>;
mime_by_ext(<<"xml">>) -> <<"application/xml">>;
mime_by_ext(<<"py">>) -> <<"text/x-python">>;
mime_by_ext(<<"sh">>) -> <<"application/x-sh">>;
mime_by_ext(<<"js">>) -> <<"text/javascript">>;
mime_by_ext(<<"erl">>) -> <<"text/x-erlang">>;
mime_by_ext(<<"png">>) -> <<"image/png">>;
mime_by_ext(<<"jpg">>) -> <<"image/jpeg">>;
mime_by_ext(<<"jpeg">>) -> <<"image/jpeg">>;
mime_by_ext(<<"gif">>) -> <<"image/gif">>;
mime_by_ext(<<"svg">>) -> <<"image/svg+xml">>;
mime_by_ext(<<"pdf">>) -> <<"application/pdf">>;
mime_by_ext(_) -> undefined.

%% 文本 = MIME 是文本类且字节是合法 UTF-8（否则走 blob，字节才能原样往返）。
is_text(Mime, Bytes) ->
    Texty = case Mime of
        <<"text/", _/binary>> -> true;
        <<"image/svg+xml">> -> true;
        _ -> lists:member(Mime, [<<"application/json">>, <<"application/yaml">>,
                                 <<"application/xml">>, <<"application/x-sh">>])
    end,
    Texty andalso is_utf8(Bytes).

is_utf8(Bytes) ->
    case unicode:characters_to_binary(Bytes, utf8, utf8) of
        Bytes -> true;
        _ -> false
    end.

hex_sha256(Bytes) ->
    binary:encode_hex(crypto:hash(sha256, Bytes), lowercase).

stringify_keys(M) when is_map(M) ->
    maps:fold(fun(K, V, Acc) -> Acc#{to_bin(K) => stringify_keys(V)} end, #{}, M);
stringify_keys(L) when is_list(L) ->
    [stringify_keys(V) || V <- L];
stringify_keys(V) ->
    V.

maybe_bin(L) when is_list(L) -> unicode:characters_to_binary(L);
maybe_bin(V) -> V.

to_bin(B) when is_binary(B) -> B;
to_bin(A) when is_atom(A) -> atom_to_binary(A, utf8);
to_bin(I) when is_integer(I) -> integer_to_binary(I);
to_bin(L) when is_list(L) -> unicode:characters_to_binary(L).
