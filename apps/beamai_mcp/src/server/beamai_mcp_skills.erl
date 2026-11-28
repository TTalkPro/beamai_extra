%%%-------------------------------------------------------------------
%%% @doc Read-only catalog and verified reader for MCP Skills extension.
%%%
%%% The catalog manifest is `skills.json' inside the configured directory.
%%% Each entry is:
%%% `{"name":"demo","path":"demo","size":123,"sha256":"..."}'. Reads always
%%% return `SKILL.md' and verify the published byte size and SHA-256 digest.
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_mcp_skills).

-include("beamai_mcp.hrl").
-include_lib("kernel/include/file.hrl").

-export([load/2, list/2, read/2]).

-type catalog() :: #{binary() => #mcp_skill{}}.
-export_type([catalog/0]).

%% @doc Load and fully verify a catalog before it is published.
-spec load(binary() | file:filename_all(), pos_integer()) ->
    {ok, catalog()} | {error, term()}.
load(Dir, PageSize) when is_integer(PageSize), PageSize > 0 ->
    Root = filename:absname(Dir),
    case safe_existing_dir(Root) of
        ok ->
            ManifestPath = filename:join(Root, <<"skills.json">>),
            case safe_regular_file(ManifestPath) of
                ok ->
                    case file:read_file(ManifestPath) of
                        {ok, Body} ->
                            decode_manifest(Root, Body, PageSize);
                        {error, Reason} -> {error, {manifest_read, Reason}}
                    end;
                {error, Reason} -> {error, Reason}
            end;
        {error, Reason} -> {error, Reason}
    end.

%% @doc Deterministic listing with simple offset cursors.
%% @doc Deterministic listing with simple offset cursors. `undefined` means
%% there are no further pages.
-spec do_list(catalog(), binary() | undefined, pos_integer()) ->
    {ok, [map()], binary() | undefined} | {error, invalid_cursor}.
do_list(Catalog, undefined, PageSize) ->
    do_list(Catalog, <<"0">>, PageSize);
do_list(Catalog, Cursor, PageSize) when is_binary(Cursor), is_integer(PageSize),
                                      PageSize > 0 ->
    try binary_to_integer(Cursor) of
        Offset when Offset >= 0 ->
            Entries = lists:sort(fun(A, B) ->
                A#mcp_skill.name =< B#mcp_skill.name
            end, maps:values(Catalog)),
            case Offset =< length(Entries) of
                false ->
                    {error, invalid_cursor};
                true ->
                    Page = lists:nthtail(Offset, Entries),
                    PageItems = lists:sublist(Page, PageSize),
                    NextOffset = Offset + length(PageItems),
                    NextCursor = case NextOffset of
                        Length when Length >= length(Entries) -> undefined;
                        _ -> integer_to_binary(NextOffset)
                    end,
                    {ok, [skill_map(S) || S <- PageItems], NextCursor}
            end;
        _ ->
            {error, invalid_cursor}
    catch
        _:_ -> {error, invalid_cursor}
    end.

%% @doc Backward-compatible default page size.
-spec list(catalog(), binary() | undefined) ->
    {ok, [map()], binary() | undefined} | {error, invalid_cursor}.
list(Catalog, Cursor) ->
    do_list(Catalog, Cursor, 100).

%% @doc Verify a skill URI before returning SKILL.md bytes.
-spec read(catalog(), binary()) ->
    {ok, binary(), #mcp_skill{}} |
    {error, not_found | {verification_failed, binary()}}.
read(Catalog, Uri) when is_binary(Uri) ->
    case maps:get(Uri, Catalog, undefined) of
        undefined ->
            {error, not_found};
        Skill ->
            case safe_regular_file(Skill#mcp_skill.path) of
                ok ->
                    case file:read_file(Skill#mcp_skill.path) of
                        {ok, Content} ->
                            case verify_content(Skill, Content) of
                                ok -> {ok, Content, Skill};
                                Error -> Error
                            end;
                        {error, Reason} ->
                            {error, {verification_failed,
                                     atom_to_binary(Reason, utf8)}}
                    end;
                {error, _} ->
                    {error, {verification_failed, <<"unsafe_or_missing_file">>}}
            end
    end.

%%====================================================================
%% Internal functions
%%====================================================================

decode_manifest(Root, Body, PageSize) ->
    try json:decode(Body) of
        Entries when is_list(Entries) ->
            load_entries(Root, Entries, PageSize);
        #{<<"skills">> := Entries} when is_list(Entries) ->
            load_entries(Root, Entries, PageSize);
        _ ->
            {error, invalid_manifest}
    catch
        _:_ -> {error, invalid_manifest}
    end.

load_entries(Root, Entries, PageSize) ->
    try
        Loaded = lists:foldl(fun(Entry, Acc) ->
            Skill = load_entry(Root, Entry),
            Acc#{Skill#mcp_skill.uri => Skill}
        end, #{}, Entries),
        case map_size(Loaded) > PageSize of
            true -> {error, catalog_too_large};
            false -> {ok, Loaded}
        end
    catch
        throw:{error, Reason} -> {error, Reason};
        _:_ -> {error, invalid_manifest}
    end.

load_entry(Root, #{<<"name">> := Name, <<"path">> := Relative,
                   <<"size">> := Size, <<"sha256">> := Digest})
  when is_binary(Name), is_binary(Relative), is_integer(Size), Size >= 0,
       is_binary(Digest) ->
    SafePath = safe_relative_path(Root, Relative),
    SkillPath = filename:join(SafePath, <<"SKILL.md">>),
    case safe_regular_file(SkillPath) of
        ok ->
            {ok, Content} = file:read_file(SkillPath),
            Skill = #mcp_skill{
                name = Name,
                uri = <<"skill://", Name/binary, "/SKILL.md">>,
                path = SkillPath,
                size = Size,
                sha256 = Digest
            },
            case verify_content(Skill, Content) of
                ok -> Skill;
                {error, Reason} -> throw({error, Reason})
            end;
        {error, _} ->
            throw({error, {unsafe_skill_path, Relative}})
    end;
load_entry(_Root, _Entry) ->
    throw({error, invalid_manifest}).

safe_relative_path(Root, Relative) ->
    Parts = [Part || Part <- binary:split(Relative, <<"/">>, [global]),
                     Part =/= <<>>, Part =/= <<".">>, Part =/= <<"..">>],
    NoHidden = [Part || Part <- Parts, binary:part(Part, 0, 1) =:= <<".">>],
    case Parts =:= [] orelse NoHidden =/= [] of
        true -> throw({error, {unsafe_skill_path, Relative}});
        false -> filename:join([Root | [P || P <- Parts]])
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

verify_content(#mcp_skill{size = Size, sha256 = Digest}, Content) ->
    ActualDigest = binary:encode_hex(crypto:hash(sha256, Content), lowercase),
    case byte_size(Content) =:= Size andalso ActualDigest =:= Digest of
        true -> ok;
        false -> {error, {verification_failed, <<"size_or_sha256_mismatch">>}}
    end.


skill_map(#mcp_skill{name = Name, uri = Uri, size = Size, sha256 = Digest}) ->
    #{
        <<"name">> => Name,
        <<"uri">> => Uri,
        <<"size">> => Size,
        <<"sha256">> => Digest,
        <<"path">> => <<"SKILL.md">>
    }.
