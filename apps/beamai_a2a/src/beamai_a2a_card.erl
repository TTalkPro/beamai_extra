%%%-------------------------------------------------------------------
%%% @doc A2A 1.0 Agent Card
%%%
%%% 名片就是线上 JSON map（binary key）。本模块：
%%% - `generate/2'：从配置生成名片（可选签名）；
%%% - `decode/1'：客户端校验对端名片；
%%% - `select_interface/2'：按名片顺序挑第一个双方都支持的接口；
%%% - `etag/1'、`required_extensions/1' 等辅助。
%%%
%%% == 生成配置 ==
%%%
%%% ```erlang
%%% #{
%%%     name => <<"Echo">>,                       %% 必需
%%%     description => <<"Echoes input">>,        %% 必需
%%%     url => <<"https://a.example.com/a2a">>,   %% 单个 JSON-RPC 接口；或给 interfaces
%%%     interfaces => [#{url => ..., binding => jsonrpc | http_json | binary(),
%%%                      tenant => ..., protocol_version => <<"1.0">>}],
%%%     version => <<"1.0.0">>,
%%%     provider => #{organization => ..., url => ...},
%%%     documentation_url => ..., icon_url => ...,
%%%     skills => [#{id, name, description, tags, examples, input_modes, output_modes}],
%%%     tools => [...],                            %% 无 skills 时由工具推出技能
%%%     default_input_modes => [<<"text/plain">>, ...],
%%%     default_output_modes => [...],
%%%     extensions => [#{uri, description, required, params}],
%%%     security_schemes => #{<<"bearer">> => #{<<"httpAuthSecurityScheme">> => ...}},
%%%     security_requirements => [#{<<"schemes">> => ...}],
%%%     sign => #{key => ..., kid => ..., alg => <<"ES256">>}   %% 见 beamai_a2a_card_sign
%%% }
%%% '''
%%% 能力（capabilities）由 server 按实际开关传入。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_card).

-export([
    generate/1,
    generate/2,
    decode/1,
    select_interface/2,
    etag/1,
    required_extensions/1,
    capability/2,
    tools_to_skills/1,
    binding_name/1
]).

-define(DEFAULT_INPUT_MODES, [<<"text/plain">>, <<"application/json">>]).
-define(DEFAULT_OUTPUT_MODES, [<<"text/plain">>, <<"application/json">>]).
-define(BINDINGS, [<<"JSONRPC">>, <<"HTTP+JSON">>]).

%%====================================================================
%% 生成
%%====================================================================

%% @doc 生成名片（能力取缺省：streaming / pushNotifications 开，extendedAgentCard 关）
-spec generate(map()) -> {ok, map()} | {error, term()}.
generate(Config) ->
    generate(Config, #{streaming => true, push_notifications => true,
                       extended_agent_card => false}).

%% @doc 生成名片
-spec generate(map(), map()) -> {ok, map()} | {error, term()}.
generate(Config, Caps) ->
    try
        Name = req(Config, name),
        Description = req(Config, description),
        Interfaces = interfaces(Config),
        Interfaces =/= [] orelse throw({missing_required_field, url}),
        Skills = case maps:get(skills, Config, undefined) of
            undefined -> tools_to_skills(maps:get(tools, Config, []));
            Ss -> [skill(S) || S <- Ss]
        end,
        Card0 = #{
            <<"name">> => bin(Name),
            <<"description">> => bin(Description),
            <<"supportedInterfaces">> => Interfaces,
            <<"version">> => bin(maps:get(version, Config, <<"1.0.0">>)),
            <<"capabilities">> => capabilities(Caps, maps:get(extensions, Config, [])),
            <<"defaultInputModes">> => maps:get(default_input_modes, Config, ?DEFAULT_INPUT_MODES),
            <<"defaultOutputModes">> => maps:get(default_output_modes, Config, ?DEFAULT_OUTPUT_MODES),
            <<"skills">> => Skills
        },
        Card1 = lists:foldl(fun({K, J}, Acc) -> put_opt(J, maps:get(K, Config, undefined), Acc) end,
                            Card0,
                            [{documentation_url, <<"documentationUrl">>},
                             {icon_url, <<"iconUrl">>},
                             {security_schemes, <<"securitySchemes">>},
                             {security_requirements, <<"securityRequirements">>}]),
        Card2 = case maps:get(provider, Config, undefined) of
            undefined -> Card1;
            P -> Card1#{<<"provider">> => provider(P)}
        end,
        case maps:get(sign, Config, undefined) of
            undefined -> {ok, Card2};
            SignCfg -> beamai_a2a_card_sign:sign(Card2, SignCfg)
        end
    catch
        throw:Reason -> {error, Reason};
        error:{badkey, Key} -> {error, {missing_required_field, Key}}
    end.

%%====================================================================
%% 客户端：校验 / 选接口
%%====================================================================

%% @doc 校验对端名片（JSON map 或 JSON 串）
-spec decode(map() | binary()) -> {ok, map()} | {error, term()}.
decode(Bin) when is_binary(Bin) ->
    try json:decode(Bin) of
        M when is_map(M) -> decode(M);
        _ -> {error, invalid_agent_card}
    catch
        _:_ -> {error, invalid_agent_card}
    end;
decode(Card) when is_map(Card) ->
    Required = [<<"name">>, <<"description">>, <<"supportedInterfaces">>, <<"version">>,
                <<"capabilities">>, <<"defaultInputModes">>, <<"defaultOutputModes">>,
                <<"skills">>],
    case [K || K <- Required, not maps:is_key(K, Card)] of
        [] ->
            case valid_interfaces(maps:get(<<"supportedInterfaces">>, Card)) of
                true -> {ok, Card};
                false -> {error, {invalid_agent_card, supportedInterfaces}}
            end;
        Missing ->
            {error, {invalid_agent_card, {missing_fields, Missing}}}
    end;
decode(_) ->
    {error, invalid_agent_card}.

%% @doc 选接口：按名片顺序取第一个绑定与版本都被客户端支持的
%%
%% Opts：`bindings'（缺省 JSONRPC、HTTP+JSON）、`versions'（缺省 [1.0]）。
-spec select_interface(map(), map()) -> {ok, map()} | {error, no_compatible_interface}.
select_interface(Card, Opts) ->
    Bindings = [binding_name(B) || B <- maps:get(bindings, Opts, ?BINDINGS)],
    Versions = maps:get(versions, Opts, [beamai_a2a_types:protocol_version()]),
    Ifaces = maps:get(<<"supportedInterfaces">>, Card, []),
    case [I || I <- Ifaces, is_map(I),
               lists:member(maps:get(<<"protocolBinding">>, I, undefined), Bindings),
               lists:member(major_minor(maps:get(<<"protocolVersion">>, I, <<>>)), Versions)] of
        [I | _] -> {ok, I};
        [] -> {error, no_compatible_interface}
    end.

%%====================================================================
%% 辅助
%%====================================================================

%% @doc 强 ETag（名片 JSON 的 SHA-256）
-spec etag(map()) -> binary().
etag(Card) ->
    Hash = crypto:hash(sha256, beamai_utils:encode_json(Card)),
    <<"\"", (binary:encode_hex(binary:part(Hash, 0, 16), lowercase))/binary, "\"">>.

%% @doc 名片里 required = true 的扩展 URI
-spec required_extensions(map()) -> [binary()].
required_extensions(Card) ->
    Exts = maps:get(<<"extensions">>, maps:get(<<"capabilities">>, Card, #{}), []),
    [U || #{<<"uri">> := U, <<"required">> := true} <- Exts].

%% @doc 名片是否声明某能力（streaming / pushNotifications / extendedAgentCard）
-spec capability(map(), binary()) -> boolean().
capability(Card, Key) ->
    maps:get(Key, maps:get(<<"capabilities">>, Card, #{}), false) =:= true.

%% @doc 绑定名规范化
-spec binding_name(atom() | binary()) -> binary().
binding_name(jsonrpc) -> <<"JSONRPC">>;
binding_name(http_json) -> <<"HTTP+JSON">>;
binding_name(rest) -> <<"HTTP+JSON">>;
binding_name(grpc) -> <<"GRPC">>;
binding_name(B) when is_binary(B) -> B.

%% @doc 工具 → 技能
-spec tools_to_skills([map()]) -> [map()].
tools_to_skills(Tools) ->
    [tool_to_skill(T) || T <- Tools].

%%====================================================================
%% 内部
%%====================================================================

req(Config, Key) ->
    case maps:get(Key, Config, undefined) of
        undefined -> throw({missing_required_field, Key});
        V -> V
    end.

interfaces(Config) ->
    case maps:get(interfaces, Config, undefined) of
        undefined ->
            case maps:get(url, Config, undefined) of
                undefined -> [];
                Url -> [interface(#{url => Url, binding => jsonrpc})]
            end;
        L when is_list(L) ->
            [interface(I) || I <- L]
    end.

interface(I) ->
    Base = #{
        <<"url">> => bin(maps:get(url, I)),
        <<"protocolBinding">> => binding_name(maps:get(binding, I, jsonrpc)),
        <<"protocolVersion">> => maps:get(protocol_version, I, beamai_a2a_types:protocol_version())
    },
    put_opt(<<"tenant">>, maps:get(tenant, I, undefined), Base).

capabilities(Caps, Extensions) ->
    Base = #{
        <<"streaming">> => maps:get(streaming, Caps, true),
        <<"pushNotifications">> => maps:get(push_notifications, Caps, true),
        <<"extendedAgentCard">> => maps:get(extended_agent_card, Caps, false)
    },
    case [extension(E) || E <- Extensions] of
        [] -> Base;
        Exts -> Base#{<<"extensions">> => Exts}
    end.

extension(E) ->
    Base = #{<<"uri">> => bin(maps:get(uri, E))},
    B1 = put_opt(<<"description">>, maps:get(description, E, undefined), Base),
    B2 = case maps:get(required, E, false) of
        true -> B1#{<<"required">> => true};
        false -> B1
    end,
    put_opt(<<"params">>, maps:get(params, E, undefined), B2).

provider(P) ->
    #{<<"organization">> => bin(maps:get(organization, P)),
      <<"url">> => bin(maps:get(url, P, <<>>))}.

skill(S) ->
    Base = #{
        <<"id">> => bin(maps:get(id, S)),
        <<"name">> => bin(maps:get(name, S)),
        <<"description">> => bin(maps:get(description, S, <<>>)),
        <<"tags">> => maps:get(tags, S, [])
    },
    lists:foldl(fun({K, J}, Acc) -> put_opt(J, maps:get(K, S, undefined), Acc) end, Base,
                [{examples, <<"examples">>},
                 {input_modes, <<"inputModes">>},
                 {output_modes, <<"outputModes">>},
                 {security_requirements, <<"securityRequirements">>}]).

tool_to_skill(Tool) ->
    Name = maps:get(name, Tool, maps:get(<<"name">>, Tool, <<"unknown">>)),
    Description = maps:get(description, Tool, maps:get(<<"description">>, Tool, <<>>)),
    #{
        <<"id">> => bin(Name),
        <<"name">> => tool_name_to_human(bin(Name)),
        <<"description">> => bin(Description),
        <<"tags">> => extract_tags(bin(Description))
    }.

tool_name_to_human(Name) ->
    Words = binary:split(Name, [<<"_">>, <<"-">>], [global]),
    iolist_to_binary(lists:join(<<" ">>, [capitalize(W) || W <- Words])).

capitalize(<<First, Rest/binary>>) when First >= $a, First =< $z ->
    <<(First - 32), Rest/binary>>;
capitalize(Bin) -> Bin.

extract_tags(Description) ->
    Keywords = [<<"query">>, <<"search">>, <<"create">>, <<"update">>,
                <<"delete">>, <<"get">>, <<"list">>, <<"check">>,
                <<"reserve">>, <<"book">>, <<"cancel">>],
    Lower = string:lowercase(Description),
    [K || K <- Keywords, binary:match(Lower, K) =/= nomatch].

valid_interfaces([_ | _] = L) ->
    lists:all(fun(#{<<"url">> := U, <<"protocolBinding">> := B, <<"protocolVersion">> := V})
                    when is_binary(U), is_binary(B), is_binary(V) -> true;
                 (_) -> false
              end, L);
valid_interfaces(_) ->
    false.

major_minor(V) when is_binary(V) ->
    case binary:split(V, <<".">>, [global]) of
        [Major, Minor | _] -> <<Major/binary, ".", Minor/binary>>;
        _ -> V
    end;
major_minor(_) ->
    <<>>.

put_opt(_Key, undefined, M) -> M;
put_opt(_Key, <<>>, M) -> M;
put_opt(Key, V, M) when is_list(V); is_atom(V); is_binary(V) ->
    M#{Key => bin_or_keep(V)};
put_opt(Key, V, M) -> M#{Key => V}.

bin_or_keep(V) when is_atom(V), V =/= true, V =/= false, V =/= null -> atom_to_binary(V, utf8);
bin_or_keep(V) -> V.

bin(V) when is_binary(V) -> V;
bin(V) when is_list(V) -> unicode:characters_to_binary(V);
bin(V) when is_atom(V) -> atom_to_binary(V, utf8);
bin(V) -> V.
