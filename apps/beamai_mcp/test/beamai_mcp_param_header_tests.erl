%%%-------------------------------------------------------------------
%%% @doc SEP-2243 Mcp-Param-* scanner/codec tests.
%%%-------------------------------------------------------------------
-module(beamai_mcp_param_header_tests).

-include_lib("eunit/include/eunit.hrl").

param_header_test_() ->
    {foreach, fun() -> ok end, fun(_) -> ok end, [
        fun valid_schema_scan/0,
        fun invalid_schema_scan/0,
        fun value_encoding/0,
        fun header_building/0,
        fun header_validation/0
    ]}.

valid_schema_scan() ->
    Schema = schema(
        #{<<"plain">> => string_property(<<"Plain">>),
          <<"nested">> => #{
              <<"properties">> => #{
                  <<"flag">> => #{<<"type">> => <<"boolean">>,
                                  <<"x-mcp-header">> => <<"Flag">>}}}}),
    ?assertMatch({ok, [
        #{path := [<<"nested">>, <<"flag">>], header_name := <<"Flag">>,
          type := <<"boolean">>},
        #{path := [<<"plain">>], header_name := <<"Plain">>,
          type := <<"string">>}
    ]}, beamai_mcp_param_headers:scan(Schema)).

invalid_schema_scan() ->
    ?assertEqual({error, invalid_annotation_type},
                 beamai_mcp_param_headers:scan(
                     schema(#{<<"x">> => #{<<"type">> => <<"number">>,
                                           <<"x-mcp-header">> => <<"X">>}}))),
    ?assertEqual({error, invalid_header_name},
                 beamai_mcp_param_headers:scan(
                     schema(#{<<"x">> => #{<<"type">> => <<"string">>,
                                           <<"x-mcp-header">> => <<"bad name">>}}))),
    ?assertEqual({error, duplicate_header_name},
                 beamai_mcp_param_headers:scan(
                     schema(#{
                         <<"a">> => string_property(<<"Same">>),
                         <<"b">> => string_property(<<"same">>)}))),
    ?assertEqual({error, unreachable_annotation},
                 beamai_mcp_param_headers:scan(
                     #{<<"type">> => <<"object">>,
                       <<"properties">> => #{<<"x">> => string_property(<<"X">>)},
                       <<"items">> => string_property(<<"Y">>)})).

value_encoding() ->
    Codec = beamai_mcp_param_headers,
    ?assertEqual(<<"plain">>, Codec:encode_value(<<"plain">>)),
    ?assertEqual(<<"=?base64?5Lit5paH?=">>, Codec:encode_value(<<"中文"/utf8>>)),
    Encoded = <<"=?base64?5Lit5paH?=">>,
    ?assertEqual({ok, <<"中文"/utf8>>}, Codec:decode_value(Encoded)),
    ?assertEqual({error, invalid_encoding}, Codec:decode_value(<<"=?base64?*?=">>)).

header_building() ->
    Schema = schema(#{
        <<"tenant">> => string_property(<<"Tenant">>),
        <<"empty">> => string_property(<<"Empty">>),
        <<"count">> => #{<<"type">> => <<"integer">>,
                         <<"x-mcp-header">> => <<"Count">>},
        <<"enabled">> => #{<<"type">> => <<"boolean">>,
                           <<"x-mcp-header">> => <<"Enabled">>}}),
    Args = #{
        <<"tenant">> => <<"acme">>,
        <<"empty">> => <<>>,
        <<"count">> => 42,
        <<"enabled">> => true
    },
    ?assertEqual({ok, [
        {<<"Mcp-Param-Count">>, <<"42">>},
        {<<"Mcp-Param-Empty">>, <<"=?base64??=">>},
        {<<"Mcp-Param-Enabled">>, <<"true">>},
        {<<"Mcp-Param-Tenant">>, <<"acme">>}
    ]}, beamai_mcp_param_headers:build_headers(Schema, Args)).

header_validation() ->
    Schema = schema(#{<<"tenant">> => string_property(<<"Tenant">>)}),
    Codec = beamai_mcp_param_headers,
    Good = [{<<"mcp-param-tenant">>, <<"acme">>}],
    ?assertEqual(ok, Codec:validate(Schema, #{<<"tenant">> => <<"acme">>}, Good)),
    ?assertEqual(ok, Codec:validate(Schema, #{}, Good)),
    ?assertEqual(ok, Codec:validate(Schema, #{<<"tenant">> => null}, Good)),
    ?assertEqual({error, {missing, <<"Mcp-Param-Tenant">>}},
                 Codec:validate(Schema, #{<<"tenant">> => <<"acme">>}, [])),
    ?assertEqual({error, {mismatch, <<"Mcp-Param-Tenant">>}},
                 Codec:validate(Schema, #{<<"tenant">> => <<"other">>}, Good)),
    ?assertEqual({error, {invalid_encoding, <<"Mcp-Param-Tenant">>}},
                 Codec:validate(Schema, #{<<"tenant">> => <<"acme">>},
                                [{<<"mcp-param-tenant">>, <<"=?base64?**?=">>}])).

schema(Properties) ->
    #{<<"type">> => <<"object">>, <<"properties">> => Properties}.

string_property(Name) ->
    #{<<"type">> => <<"string">>, <<"x-mcp-header">> => Name}.

%% 属性名来自远端 server 的 tools/list（外部输入）：每次换一批名字也不能新建 atom
%% （atom 不回收，原来 direct_value/2 用 binary_to_atom/2）
no_atom_growth_from_remote_schema_test() ->
    Run = fun(I) ->
              Tag = integer_to_binary(I),
              Prop = <<"remote_prop_", Tag/binary>>,
              Nested = <<"remote_obj_", Tag/binary>>,
              Schema = schema(#{Prop => string_property(<<"P", Tag/binary>>),
                                Nested => #{<<"properties">> =>
                                                #{<<"leaf_", Tag/binary>> =>
                                                      #{<<"type">> => <<"string">>,
                                                        <<"x-mcp-header">> => <<"L", Tag/binary>>}}}}),
              _ = beamai_mcp_param_headers:build_headers(Schema, #{}),
              _ = beamai_mcp_param_headers:validate(Schema, #{}, [])
          end,
    Run(0),
    Before = erlang:system_info(atom_count),
    lists:foreach(Run, lists:seq(1, 2000)),
    ?assertEqual(Before, erlang:system_info(atom_count)).
