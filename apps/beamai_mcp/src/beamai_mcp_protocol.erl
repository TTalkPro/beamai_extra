%%%-------------------------------------------------------------------
%%% @doc MCP protocol-era helpers.
%%%
%%% This module is the single place where the 2026-07-28 request envelope is
%%% classified and where modern result metadata is attached. It deliberately
%%% keeps legacy maps untouched so both eras can share the same primitive
%%% handlers during migration.
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_mcp_protocol).

-include("beamai_mcp.hrl").

-export([
    is_modern_mode/1,
    is_modern_request/1,
    request_context/1,
    log_filter/1,
    should_log/2,
    modern_error/4,
    complete_result/3,
    cacheable_result/5,
    validate_modern_headers/3,
    header_name/1
]).

-type request_context() :: #{
    protocol_version := binary(),
    client_info => map(),
    client_capabilities => map(),
    log_level => binary() | undefined
}.

-type log_filter() :: opt_out | {opt_in, binary()}.

-export_type([request_context/0]).

%% @doc Return true only for the explicit 2026 mode; absence means latest.
%%
%% The latest protocol behavior is the default at every unconfigured boundary.
%% `legacy' remains an explicit migration escape hatch. `auto' is the existing
%% transport compatibility value, not a synonym for latest.
-spec is_modern_mode(map()) -> boolean().
is_modern_mode(Config) when is_map(Config) ->
    maps:get(protocol_mode, Config, modern) =:= modern;
is_modern_mode(_Config) ->
    false.

%% @doc Return true only for a request carrying a modern protocol claim.
-spec is_modern_request(map()) -> boolean().
is_modern_request(#{<<"params">> := #{<<"_meta">> := Meta}}) when is_map(Meta) ->
    maps:is_key(?MCP_META_PROTOCOL_VERSION, Meta);
is_modern_request(_) ->
    false.

%% @doc Parse and validate the modern request envelope.
%%
%% A request that carries any modern protocol-version claim must carry a
%% supported binary value. Absence of the key means a legacy request and
%% returns the atom legacy.
-spec request_context(map()) ->
    {ok, legacy | request_context()} |
    {error, unsupported_protocol_version, binary()} |
    {error, invalid_envelope}.
request_context(#{<<"params">> := #{<<"_meta">> := Meta}})
  when is_map(Meta) ->
    case maps:get(?MCP_META_PROTOCOL_VERSION, Meta, undefined) of
        undefined ->
            {ok, legacy};
        Version when is_binary(Version) ->
            case lists:member(Version, ?MCP_MODERN_SUPPORTED_VERSIONS) of
                true ->
                    {ok, #{
                        protocol_version => Version,
                        client_info => optional_map(Meta, ?MCP_META_CLIENT_INFO),
                        client_capabilities =>
                            optional_map(Meta, ?MCP_META_CLIENT_CAPABILITIES),
                        log_level => maps:get(?MCP_META_LOG_LEVEL, Meta,
                                              undefined)
                    }};
                false ->
                    {error, unsupported_protocol_version, Version}
            end;
        _ ->
            {error, invalid_envelope}
    end;
request_context(#{<<"params">> := #{<<"_meta">> := _}}) ->
    {error, invalid_envelope};
request_context(_) ->
    {ok, legacy}.

%% @doc Parse the modern request-scoped logging opt-in.
%%
%% Missing metadata is an explicit opt-out. Legacy requests do not gain modern
%% request logging, so they are also opt-out.
-spec log_filter(legacy | request_context()) ->
    {ok, log_filter()} | {error, invalid_log_level}.
log_filter(legacy) ->
    {ok, opt_out};
log_filter(#{log_level := undefined}) ->
    {ok, opt_out};
log_filter(#{log_level := Level}) when is_binary(Level) ->
    case lists:member(Level, ?MCP_LOG_LEVELS) of
        true -> {ok, {opt_in, Level}};
        false -> {error, invalid_log_level}
    end;
log_filter(#{log_level := _}) ->
    {error, invalid_log_level}.

%% @doc Apply a parsed request filter to an emitted MCP logging level.
-spec should_log(log_filter(), binary()) -> boolean().
should_log(opt_out, _Level) ->
    false;
should_log({opt_in, Required}, Level) when is_binary(Level) ->
    case {level_severity(Required), level_severity(Level)} of
        {{ok, RequiredSeverity}, {ok, LevelSeverity}} ->
            LevelSeverity >= RequiredSeverity;
        _ ->
            false
    end.

%% @doc Build a modern protocol error body.
-spec modern_error(null | binary() | integer(), atom() | integer(),
                   binary(), map() | null) -> map().
modern_error(Id, unsupported_protocol_version, Message, Data) ->
    beamai_jsonrpc:custom_error(
        Id, ?MCP_ERROR_UNSUPPORTED_PROTOCOL_VERSION, Message, Data);
modern_error(Id, header_mismatch, Message, Data) ->
    beamai_jsonrpc:custom_error(
        Id, ?MCP_ERROR_HEADER_MISMATCH, Message, Data);
modern_error(Id, missing_client_capability, Message, Data) ->
    beamai_jsonrpc:custom_error(
        Id, ?MCP_ERROR_MISSING_CLIENT_CAPABILITY, Message, Data);
modern_error(Id, Code, Message, Data) when is_integer(Code) ->
    beamai_jsonrpc:custom_error(Id, Code, Message, Data).

%% @doc Attach required modern result envelope fields.
%%
%% A result produced by MRTR or a task extension already owns its resultType;
%% ordinary results are explicitly complete.
-spec complete_result(map(), map(), binary() | integer()) -> map().
complete_result(Result, ServerInfo, _Id) when is_map(Result) ->
    Meta0 = maps:get(<<"_meta">>, Result, #{}),
    Meta = case map_size(ServerInfo) of
        0 -> Meta0;
        _ -> Meta0#{?MCP_META_SERVER_INFO => ServerInfo}
    end,
    Result1 = case maps:is_key(<<"resultType">>, Result) of
        true -> Result;
        false -> Result#{<<"resultType">> => <<"complete">>}
    end,
    case map_size(Meta) of
        0 -> Result1;
        _ -> Result1#{<<"_meta">> => Meta}
    end.

%% @doc Attach cache fields, then the common complete envelope.
-spec cacheable_result(map(), map(), binary() | integer(),
                       non_neg_integer(), public | private) -> map().
cacheable_result(Result, ServerInfo, Id, TtlMs, Scope)
  when is_integer(TtlMs), TtlMs >= 0, Scope =:= public ->
    cacheable_with_scope(Result, ServerInfo, Id, TtlMs, Scope);
cacheable_result(Result, ServerInfo, Id, TtlMs, Scope)
  when is_integer(TtlMs), TtlMs >= 0, Scope =:= private ->
    cacheable_with_scope(Result, ServerInfo, Id, TtlMs, Scope).

%% @doc Validate the required 2026-07-28 HTTP headers.
%%
%% The method header must equal the body method. A name header is required only
%% when the method addresses a named primitive.
-spec validate_modern_headers([{binary(), binary()}], binary(),
                              binary() | undefined) ->
    ok |
    {error, missing_protocol_version} |
    {error, unsupported_protocol_version, binary()} |
    {error, missing_method_header} |
    {error, header_mismatch, binary()} |
    {error, missing_name_header}.
validate_modern_headers(Headers, Method, Name) ->
    Version = beamai_mcp_types:get_header(
        Headers, header_name(protocol_version)),
    MethodHeader = beamai_mcp_types:get_header(Headers, header_name(method)),
    NameHeader = beamai_mcp_types:get_header(Headers, header_name(name)),
    case Version of
        undefined ->
            {error, missing_protocol_version};
        ?MCP_MODERN_PROTOCOL_VERSION ->
            case MethodHeader of
                undefined ->
                    {error, missing_method_header};
                Method ->
                    required_name_header(Name, NameHeader);
                Other ->
                    {error, header_mismatch, Other}
            end;
        OtherVersion ->
            {error, unsupported_protocol_version, OtherVersion}
    end.

%% @doc Lower-case HTTP header name for a logical modern header.
-spec header_name(protocol_version | method | name) -> binary().
header_name(protocol_version) -> <<"mcp-protocol-version">>;
header_name(method) -> <<"mcp-method">>;
header_name(name) -> <<"mcp-name">>.

%% @private
cacheable_with_scope(Result, ServerInfo, Id, TtlMs, Scope) ->
    WithCache = Result#{
        <<"ttlMs">> => TtlMs,
        <<"cacheScope">> => atom_to_binary(Scope, utf8)
    },
    complete_result(WithCache, ServerInfo, Id).

%% @private
required_name_header(undefined, _NameHeader) -> ok;
required_name_header(_Name, undefined) -> {error, missing_name_header};
required_name_header(Name, Name) -> ok;
required_name_header(_Name, Other) -> {error, header_mismatch, Other}.

%% @private
optional_map(Meta, Key) ->
    case maps:get(Key, Meta, #{}) of
        Value when is_map(Value) -> Value;
        _ -> #{}
    end.

%% @private MCP log levels are ordered from least to most severe.
level_severity(Level) ->
    case lists:member(Level, ?MCP_LOG_LEVELS) of
        false -> error;
        true -> {ok, index_of(Level, ?MCP_LOG_LEVELS, 0)}
    end.

index_of(Level, [Level | _], Index) -> Index;
index_of(Level, [_ | Rest], Index) -> index_of(Level, Rest, Index + 1).
