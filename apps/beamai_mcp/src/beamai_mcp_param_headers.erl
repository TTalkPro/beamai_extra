%%%-------------------------------------------------------------------
%%% @doc SEP-2243 Mcp-Param-* header codec.
%%%
%%% This module owns the reusable half of the 2026-07-28 custom-tool-parameter
%%% transport: scanning @code{x-mcp-header} declarations, encoding argument
%%% values, and validating the copy sent in HTTP headers against the copy in
%%% the JSON-RPC body. HTTP adapters share this validator instead of reusing
%%% the standard-header classifier, which cannot know the named tool schema.
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_mcp_param_headers).

-export([
    scan/1,
    build_headers/2,
    encode_value/1,
    decode_value/1,
    validate/3
]).

-type declaration() :: #{
    path := [binary()],
    header_name := binary(),
    type := binary()
}.

-type validation_error() ::
    {missing, binary()} |
    {mismatch, binary()} |
    {invalid_encoding, binary()}.

-export_type([declaration/0, validation_error/0]).

-define(ANNOTATION, <<"x-mcp-header">>).
-define(PREFIX, <<"Mcp-Param-">>).
-define(BASE64_PREFIX, <<"=?base64?">>).
-define(BASE64_SUFFIX, <<"?=">>).
-define(FORBIDDEN_KEYS, [
    <<"items">>, <<"prefixItems">>, <<"contains">>,
    <<"additionalProperties">>, <<"unevaluatedProperties">>,
    <<"unevaluatedItems">>, <<"propertyNames">>, <<"patternProperties">>,
    <<"dependentSchemas">>, <<"oneOf">>, <<"anyOf">>, <<"allOf">>,
    <<"not">>, <<"if">>, <<"then">>, <<"else">>, <<"$defs">>,
    <<"definitions">>
]).
-define(ALLOWED_TYPES, [<<"string">>, <<"integer">>, <<"boolean">>]).

%% Recursive schema walkers intentionally keep error fallbacks for every
%% invalid JSON-Schema shape; success typing can over-narrow the tuple union.
-dialyzer({nowarn_function, [scan/1, visit_properties/5]}).

%% @doc Scan an input schema for valid parameter-header declarations.
-spec scan(map()) -> {ok, [declaration()]} | {error, atom()}.
scan(Schema) when is_map(Schema) ->
    case visit(Schema, [], true, #{}, []) of
        {error, Reason} ->
            {error, Reason};
        {_Seen, Decls} ->
            {ok, sort_declarations(Decls)}
    end;
scan(_) ->
    {error, invalid_schema}.

%% @doc Build HTTP headers for annotated primitive arguments.
-spec build_headers(map(), map()) ->
    {ok, [{binary(), binary()}]} | {error, atom()}.
build_headers(Schema, Args) when is_map(Schema) ->
    case scan(Schema) of
        {ok, Declarations} ->
            Headers = lists:filtermap(
                fun(Declaration) ->
                    case encoded_value(Declaration, Args) of
                        {ok, HeaderName, HeaderValue} ->
                            {true, {header_key(HeaderName), HeaderValue}};
                        none -> false
                    end
                end, Declarations),
            {ok, Headers};
        Error -> Error
    end;
build_headers(_, _) ->
    {error, invalid_schema}.

%% @doc Encode a primitive string using the SEP-2243 field-value rules.
-spec encode_value(binary()) -> binary().
encode_value(Value) when is_binary(Value) ->
    case needs_base64(Value) of
        true ->
            iolist_to_binary([
                ?BASE64_PREFIX, base64:encode(Value), ?BASE64_SUFFIX]);
        false ->
            Value
    end.

%% @doc Decode a header value; invalid sentinel payloads return an error.
-spec decode_value(binary()) -> {ok, binary()} | {error, invalid_encoding}.
decode_value(Value) when is_binary(Value) ->
    case sentinel_payload(Value) of
        false -> {ok, Value};
        {true, Payload} ->
            case canonical_base64(Payload) of
                true ->
                    try
                        {ok, base64:decode(Payload)}
                    catch
                        _:_ -> {error, invalid_encoding}
                    end;
                false ->
                    {error, invalid_encoding}
            end
    end.

%% @doc Validate headers against the named tool's annotated arguments.
-spec validate(map(), map(), [{binary(), binary()}]) ->
    ok | {error, atom()} | {error, validation_error()}.
validate(Schema, Args, Headers) when is_map(Schema), is_map(Args) ->
    case scan(Schema) of
        {ok, Declarations} -> validate_declarations(Declarations, Args, Headers);
        Error -> Error
    end;
validate(_, _, _) ->
    {error, invalid_schema}.

%%====================================================================
%% Internal functions
%%====================================================================

visit(Schema, Path, Reachable, Seen, Acc) when is_map(Schema) ->
    case forbidden_annotation(Schema) of
        {error, Reason} -> {error, Reason};
        ok ->
            case visit_annotation(Schema, Path, Reachable, Seen, Acc) of
                {error, Reason} -> {error, Reason};
                {Seen2, Acc2} ->
                    visit_properties(Schema, Path, Reachable, Seen2, Acc2)
            end
    end;
visit(_, _, _, _, _) ->
    {error, invalid_schema}.

forbidden_annotation(Schema) ->
    lists:foldl(fun(Key, ok) ->
        case child_schema(Schema, Key) of
            {ok, Child} ->
                case contains_annotation(Child) of
                    true -> {error, unreachable_annotation};
                    false -> ok
                end;
            error -> ok
        end;
       (_, Error) -> Error
    end, ok, ?FORBIDDEN_KEYS).

contains_annotation(Schema) when is_map(Schema) ->
    maps:is_key(?ANNOTATION, Schema) orelse
    maps:is_key(x_mcp_header, Schema) orelse
    lists:any(fun contains_annotation/1, maps:values(Schema));
contains_annotation(_) ->
    false.

visit_annotation(Schema, Path, Reachable, Seen, Acc) ->
    case annotation_name(Schema) of
        none ->
            {Seen, Acc};
        {ok, Name} ->
            validate_annotation(Schema, Path, Reachable, Seen, Name, Acc);
        {error, Reason} ->
            {error, Reason}
    end.

validate_annotation(_Schema, [], _Reachable, _Seen, _Name, _Acc) ->
    {error, unreachable_annotation};
validate_annotation(Schema, Path, true, Seen, Name, Acc) ->
    case valid_header_name(Name) of
        false -> {error, invalid_header_name};
        true ->
            Lower = string:lowercase(Name),
            case maps:is_key(Lower, Seen) of
                true -> {error, duplicate_header_name};
                false ->
                    Type = schema_type(Schema),
                    case lists:member(Type, ?ALLOWED_TYPES) of
                        false -> {error, invalid_annotation_type};
                        true ->
                            Declaration = #{
                                path => Path,
                                header_name => Name,
                                type => Type
                            },
                            {Seen#{Lower => true}, [Declaration | Acc]}
                    end
            end
    end.

visit_properties(Schema, Path, _Reachable, Seen, Acc) ->
    case child_schema(Schema, properties) of
        {ok, Properties} when is_map(Properties) ->
            lists:foldl(fun({Key, Child}, {S, A}) ->
                case visit(Child, Path ++ [key_binary(Key)], true, S, A) of
                    {S2, A2} -> {S2, A2};
                    Error -> Error
                end
            end, {Seen, Acc}, maps:to_list(Properties));
        _ ->
            {Seen, Acc}
    end.

validate_declarations([], _Args, _Headers) ->
    ok;
validate_declarations([Declaration | Rest], Args, Headers) ->
    HeaderName = header_key(maps:get(header_name, Declaration)),
    BodyValue = path_value(Args, maps:get(path, Declaration)),
    case compare(Declaration, BodyValue, Headers, HeaderName) of
        ok -> validate_declarations(Rest, Args, Headers);
        Error -> Error
    end.

compare(_Declaration, undefined, _Headers, _HeaderName) ->
    ok;
compare(_Declaration, null, _Headers, _HeaderName) ->
    ok;
compare(_Declaration, BodyValue, Headers, HeaderName)
  when is_map(BodyValue); is_list(BodyValue) ->
    case header_value(Headers, HeaderName) of
        undefined -> {error, {missing, HeaderName}};
        _ -> {error, {mismatch, HeaderName}}
    end;
compare(Declaration, BodyValue, Headers, HeaderName) ->
    case primitive_string(BodyValue) of
        error ->
            case header_value(Headers, HeaderName) of
                undefined -> ok;
                _ -> {error, {mismatch, HeaderName}}
            end;
        {ok, BodyString} ->
            case header_value(Headers, HeaderName) of
                undefined ->
                    {error, {missing, HeaderName}};
                HeaderValue ->
                    case decode_value(HeaderValue) of
                        {error, invalid_encoding} ->
                            {error, {invalid_encoding, HeaderName}};
                        {ok, Decoded} ->
                            equal_value(Declaration, Decoded, BodyValue,
                                        BodyString, HeaderName)
                    end
            end
    end.

equal_value(Declaration, Decoded, BodyValue, BodyString, HeaderName) ->
    case maps:get(type, Declaration) of
        <<"integer">> when is_number(BodyValue) ->
            case decimal_integer(Decoded) of
                {ok, HeaderNumber} ->
                    case numeric_equal(HeaderNumber, BodyValue) of
                        true -> ok;
                        false -> mismatch(HeaderName)
                    end;
                error -> mismatch(HeaderName)
            end;
        _ when Decoded =:= BodyString -> ok;
        _ -> mismatch(HeaderName)
    end.

mismatch(HeaderName) ->
    {error, {mismatch, HeaderName}}.

encoded_value(Declaration, Args) ->
    case path_value(Args, maps:get(path, Declaration)) of
        Value when Value =/= undefined, Value =/= null ->
            case primitive_string(Value) of
                {ok, String} ->
                    {ok, maps:get(header_name, Declaration), encode_value(String)};
                error -> none
            end;
        _ -> none
    end.

primitive_string(Value) when is_binary(Value) -> {ok, Value};
primitive_string(true) -> {ok, <<"true">>};
primitive_string(false) -> {ok, <<"false">>};
primitive_string(Value) when is_integer(Value) ->
    {ok, integer_to_binary(Value)};
primitive_string(Value) when is_float(Value) ->
    {ok, float_to_binary(Value, [{decimals, 10}, compact])};
primitive_string(_) ->
    error.

needs_base64(Value) when is_binary(Value) ->
    byte_size(Value) =:= 0 orelse
    sentinel_payload(Value) =/= false orelse
    Value =/= string:trim(Value) orelse
    not safe_ascii(Value).

safe_ascii(Value) ->
    lists:all(fun(Byte) -> Byte >= 32 andalso Byte =< 126 end,
              binary_to_list(Value)).

sentinel_payload(Value) ->
    PrefixSize = byte_size(?BASE64_PREFIX),
    SuffixSize = byte_size(?BASE64_SUFFIX),
    case byte_size(Value) >= PrefixSize + SuffixSize andalso
         binary:part(Value, 0, PrefixSize) =:= ?BASE64_PREFIX andalso
         binary:part(Value, byte_size(Value) - SuffixSize, SuffixSize)
             =:= ?BASE64_SUFFIX of
        true ->
            Payload = binary:part(Value, PrefixSize,
                                  byte_size(Value) - PrefixSize - SuffixSize),
            {true, Payload};
        false ->
            false
    end.

canonical_base64(Payload) ->
    byte_size(Payload) rem 4 =:= 0 andalso
    byte_size(Payload) > 0 andalso
    lists:all(fun(Byte) ->
        (Byte >= $A andalso Byte =< $Z) orelse
        (Byte >= $a andalso Byte =< $z) orelse
        (Byte >= $0 andalso Byte =< $9) orelse
        Byte =:= $+ orelse Byte =:= $/ orelse Byte =:= $=
    end, binary_to_list(Payload)) andalso canonical_padding(Payload).

canonical_padding(Payload) ->
    Size = byte_size(Payload),
    EqualAt = fun(Index) ->
        binary:at(Payload, Size - Index) =:= $=
    end,
    case Size rem 4 of
        0 -> not EqualAt(1);
        2 -> EqualAt(1) andalso EqualAt(2) andalso not EqualAt(3);
        3 -> EqualAt(1) andalso not EqualAt(2);
        _ -> false
    end.

valid_header_name(Name) when is_binary(Name), byte_size(Name) > 0 ->
    lists:all(fun is_token_byte/1, binary_to_list(Name));
valid_header_name(_) ->
    false.

is_token_byte(Byte) ->
    (Byte >= $a andalso Byte =< $z) orelse
    (Byte >= $A andalso Byte =< $Z) orelse
    (Byte >= $0 andalso Byte =< $9) orelse
    lists:member(Byte, "!#$%&'*+-.^_`|~").

header_key(Name) ->
    <<?PREFIX/binary, Name/binary>>.

header_value(Headers, Name) ->
    Lower = string:lowercase(Name),
    Normalized = [{string:lowercase(K), V} || {K, V} <- Headers],
    case lists:keyfind(Lower, 1, Normalized) of
        {_, Value} -> Value;
        false -> undefined
    end.

path_value(Map, [Key]) ->
    direct_value(Map, Key);
path_value(Map, [Key | Rest]) ->
    case direct_value(Map, Key) of
        Value when is_map(Value) -> path_value(Value, Rest);
        _ -> undefined
    end;
path_value(_, _) ->
    undefined.

sort_declarations(Declarations) ->
    lists:sort(
      fun(A, B) ->
          declaration_key(A) =< declaration_key(B)
      end, Declarations).

declaration_key(Declaration) ->
    iolist_to_binary(lists:join(<<".">>, maps:get(path, Declaration))).

direct_value(Map, Key) ->
    Binary = key_binary(Key),
    case maps:get(Binary, Map, undefined) of
        undefined -> existing_atom_get(Binary, Map);
        Value -> Value
    end.

key_binary(Key) when is_binary(Key) -> Key;
key_binary(Key) when is_atom(Key) -> atom_to_binary(Key, utf8);
key_binary(Key) -> iolist_to_binary(io_lib:format("~p", [Key])).

schema_type(Schema) ->
    case value_key(Schema, type) of
        Type when is_binary(Type) -> Type;
        _ -> <<>>
    end.

annotation_name(Schema) ->
    case value_key(Schema, 'x-mcp-header') of
        undefined ->
            case value_key(Schema, <<"x-mcp-header">>) of
                undefined -> none;
                Name -> name_value(Name)
            end;
        Name ->
            name_value(Name)
    end.

name_value(Name) when is_binary(Name), byte_size(Name) > 0 -> {ok, Name};
name_value(_) -> {error, invalid_header_name}.

value_key(Map, Atom) when is_atom(Atom) ->
    case maps:get(Atom, Map, undefined) of
        undefined -> maps:get(atom_to_binary(Atom, utf8), Map, undefined);
        Value -> Value
    end;
value_key(Map, Binary) when is_binary(Binary) ->
    case maps:get(Binary, Map, undefined) of
        undefined -> existing_atom_get(Binary, Map);
        Value -> Value
    end.

%% @private 按**已存在的** atom 键取值（该 atom 不存在 ⇒ map 里不可能有这个键）。
%% 不用 binary_to_atom/2：声明路径里的属性名来自工具 schema——作为 MCP 客户端时是远端
%% server 的 tools/list，属于外部输入；atom 不回收，不从外部输入新建 atom。
existing_atom_get(Binary, Map) ->
    try maps:get(binary_to_existing_atom(Binary, utf8), Map, undefined)
    catch error:badarg -> undefined
    end.

child_schema(Schema, Key) ->
    case value_key(Schema, Key) of
        Value when is_map(Value); is_list(Value) -> {ok, Value};
        _ -> error
    end.

decimal_integer(Binary) ->
    case is_canonical_integer(Binary) of
        true -> {ok, binary_to_integer(Binary)};
        false -> error
    end.

is_canonical_integer(Binary) ->
    Parts = binary:split(Binary, <<"-">>, [global]),
    {Body, SignCount} = case Parts of
        [<<>> | Rest] -> {iolist_to_binary(Rest), 1};
        _ -> {Binary, 0}
    end,
    SignCount =< 1 andalso Body =/= <<>> andalso
    lists:all(fun(Byte) -> Byte >= $0 andalso Byte =< $9 end,
              binary_to_list(Body)).

numeric_equal(HeaderInteger, BodyValue) when is_number(BodyValue) ->
    HeaderInteger =:= BodyValue.
