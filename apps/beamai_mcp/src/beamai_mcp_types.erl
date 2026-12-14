%%%-------------------------------------------------------------------
%%% @doc MCP 类型定义模块
%%%
%%% 定义 MCP 协议相关的类型和转换函数。
%%%
%%% == MCP 协议概述 ==
%%%
%%% MCP 定义三种基本原语:
%%% - Tools: 模型可调用的函数（模型控制）
%%% - Resources: 应用提供的数据（应用控制）
%%% - Prompts: 用户可选择的提示模板（用户控制）
%%%
%%% == 类型导出 ==
%%%
%%% 本模块导出以下类型:
%%% - mcp_tool/0: 工具定义
%%% - mcp_resource/0: 资源定义
%%% - mcp_prompt/0: 提示定义
%%% - mcp_capabilities/0: 能力定义
%%% - content_type/0: 内容类型
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_mcp_types).

-include("beamai_mcp.hrl").

%%====================================================================
%% API 导出
%%====================================================================

%% 类型导出
-export_type([
    mcp_tool/0,
    mcp_resource/0,
    mcp_resource_template/0,
    mcp_prompt/0,
    mcp_prompt_arg/0,
    mcp_server_capabilities/0,
    mcp_client_capabilities/0,
    mcp_session/0,
    content_type/0,
    transport_type/0
]).

%% 转换函数
-export([
    tool_to_map/1,
    resource_to_map/1,
    resource_template_to_map/1,
    prompt_to_map/1,
    prompt_arg_to_map/1,
    server_capabilities_to_map/1,
    client_capabilities_to_map/1
]).

%% 构造函数
-export([
    make_tool/4,
    make_tool/5,
    make_resource/4,
    make_resource/6,
    make_resource_template/3,
    make_prompt/3,
    make_prompt/4,
    make_prompt_arg/2,
    make_prompt_arg/3,
    make_server_capabilities/0,
    make_server_capabilities/1,
    make_client_capabilities/0,
    make_client_capabilities/1
]).

%% 显示用字段（title / annotations / icons / size / _meta）
-export([with_display/2]).

%% MRTR inputRequests 构造函数与工具结果直通
-export([
    elicitation_request/1,
    url_elicitation_request/2,
    sampling_request/1,
    roots_request/1,
    call_tool_result/1
]).

%% 内容构造函数
-export([
    text_content/1,
    image_content/2,
    image_content/3,
    resource_content/2
]).

%% 会话工具
-export([new_session_id/0]).

%% HTTP 工具
-export([get_header/2]).

%%====================================================================
%% 类型定义
%%
%% MCP 协议定义了多种类型，这里使用 Erlang record 来表示。
%% 每种类型都有对应的构造函数和转换函数。
%%====================================================================

%% MCP 工具类型 - 模型可调用的函数
-type mcp_tool() :: #mcp_tool{}.

%% MCP 资源类型 - 应用暴露的数据
-type mcp_resource() :: #mcp_resource{}.

%% MCP 资源模板类型 - 动态资源的 URI 模板
-type mcp_resource_template() :: #mcp_resource_template{}.

%% MCP 提示类型 - 用户可选择的提示模板
-type mcp_prompt() :: #mcp_prompt{}.

%% MCP 提示参数类型
-type mcp_prompt_arg() :: #mcp_prompt_arg{}.

%% MCP 服务器能力类型
-type mcp_server_capabilities() :: #mcp_server_capabilities{}.

%% MCP 客户端能力类型
-type mcp_client_capabilities() :: #mcp_client_capabilities{}.

%% MCP 会话类型
-type mcp_session() :: #mcp_session{}.

%% 可带显示用字段的记录
-type display_record() :: mcp_tool() | mcp_resource() | mcp_resource_template() | mcp_prompt().

%% 内容类型: text=文本, image=图片, resource=资源引用
-type content_type() :: text | image | resource.

%% 传输类型: stdio=标准IO, sse=服务器推送事件, http=HTTP
-type transport_type() :: stdio | sse | http.

%%====================================================================
%% 构造函数
%%
%% 提供创建 MCP 类型实例的便捷函数。
%% 使用这些函数而非直接构造 record，以确保字段正确初始化。
%%====================================================================

%% @doc 创建工具定义
%%
%% @param Name 工具名称
%% @param Description 工具描述
%% @param InputSchema 输入参数的 JSON Schema
%% @param Handler 处理函数
%% @returns mcp_tool()
-spec make_tool(binary(), binary(), map(), function()) -> mcp_tool().
make_tool(Name, Description, InputSchema, Handler) ->
    #mcp_tool{
        name = Name,
        description = Description,
        input_schema = InputSchema,
        handler = Handler
    }.

%% @doc 创建工具定义（带输出 Schema）
-spec make_tool(binary(), binary(), map(), map() | undefined, function()) -> mcp_tool().
make_tool(Name, Description, InputSchema, OutputSchema, Handler) ->
    #mcp_tool{
        name = Name,
        description = Description,
        input_schema = InputSchema,
        output_schema = OutputSchema,
        handler = Handler
    }.

%% @doc 创建资源定义（简化版）
%%
%% @param Uri 资源 URI
%% @param Name 资源名称
%% @param Description 资源描述
%% @param Handler 处理函数
%% @returns mcp_resource()
-spec make_resource(binary(), binary(), binary(), function()) -> mcp_resource().
make_resource(Uri, Name, Description, Handler) ->
    #mcp_resource{
        uri = Uri,
        name = Name,
        description = Description,
        handler = Handler
    }.

%% @doc 创建资源定义（完整版）
-spec make_resource(binary(), binary(), binary() | undefined, binary() | undefined,
                    binary() | undefined, function()) -> mcp_resource().
make_resource(Uri, Name, Title, Description, MimeType, Handler) ->
    #mcp_resource{
        uri = Uri,
        name = Name,
        title = Title,
        description = Description,
        mime_type = MimeType,
        handler = Handler
    }.

%% @doc 创建资源模板定义
-spec make_resource_template(binary(), binary(), binary() | undefined) -> mcp_resource_template().
make_resource_template(UriTemplate, Name, Description) ->
    #mcp_resource_template{
        uri_template = UriTemplate,
        name = Name,
        description = Description
    }.

%% @doc 创建提示定义（无参数）
-spec make_prompt(binary(), binary(), function()) -> mcp_prompt().
make_prompt(Name, Description, Handler) ->
    #mcp_prompt{
        name = Name,
        description = Description,
        arguments = [],
        handler = Handler
    }.

%% @doc 创建提示定义（带参数）
-spec make_prompt(binary(), binary(), [mcp_prompt_arg()], function()) -> mcp_prompt().
make_prompt(Name, Description, Arguments, Handler) ->
    #mcp_prompt{
        name = Name,
        description = Description,
        arguments = Arguments,
        handler = Handler
    }.

%% @doc 创建提示参数（可选）
-spec make_prompt_arg(binary(), binary()) -> mcp_prompt_arg().
make_prompt_arg(Name, Description) ->
    #mcp_prompt_arg{
        name = Name,
        description = Description,
        required = false
    }.

%% @doc 创建提示参数（指定必填）
-spec make_prompt_arg(binary(), binary(), boolean()) -> mcp_prompt_arg().
make_prompt_arg(Name, Description, Required) ->
    #mcp_prompt_arg{
        name = Name,
        description = Description,
        required = Required
    }.

%% @doc 创建默认服务器能力
-spec make_server_capabilities() -> mcp_server_capabilities().
make_server_capabilities() ->
    #mcp_server_capabilities{}.

%% @doc 创建服务器能力（从 map）
-spec make_server_capabilities(map()) -> mcp_server_capabilities().
make_server_capabilities(Map) ->
    #mcp_server_capabilities{
        tools = maps:get(tools, Map, false),
        resources = maps:get(resources, Map, false),
        prompts = maps:get(prompts, Map, false),
        logging = maps:get(logging, Map, false),
        extensions = ensure_extension_map(maps:get(extensions, Map, #{}))
    }.

%% @doc 创建默认客户端能力
-spec make_client_capabilities() -> mcp_client_capabilities().
make_client_capabilities() ->
    #mcp_client_capabilities{}.

%% @doc 创建客户端能力（从 map）
-spec make_client_capabilities(map()) -> mcp_client_capabilities().
make_client_capabilities(Map) ->
    #mcp_client_capabilities{
        roots = maps:get(roots, Map, false),
        sampling = maps:get(sampling, Map, false),
        elicitation = maps:get(elicitation, Map, false),
        extensions = ensure_extension_map(maps:get(extensions, Map, #{}))
    }.

%% @doc 给 Tool / Resource / ResourceTemplate / Prompt 记录补显示用字段。
%%
%% Opts 可含 `title'、`annotations'、`icons'、`size'（仅 Resource）、`meta'
%% （编码为 `_meta'）。记录类型不支持的键被忽略；值原样直通 wire，不做校验——
%% 那是定义方的事（与 clj-agent M-09 一致）。
-spec with_display(display_record(), map()) -> display_record().
with_display(#mcp_tool{} = T, Opts) ->
    T#mcp_tool{
        title = maps:get(title, Opts, T#mcp_tool.title),
        annotations = maps:get(annotations, Opts, T#mcp_tool.annotations),
        icons = maps:get(icons, Opts, T#mcp_tool.icons),
        meta = maps:get(meta, Opts, T#mcp_tool.meta)
    };
with_display(#mcp_resource{} = R, Opts) ->
    R#mcp_resource{
        title = maps:get(title, Opts, R#mcp_resource.title),
        annotations = maps:get(annotations, Opts, R#mcp_resource.annotations),
        icons = maps:get(icons, Opts, R#mcp_resource.icons),
        size = maps:get(size, Opts, R#mcp_resource.size),
        meta = maps:get(meta, Opts, R#mcp_resource.meta)
    };
with_display(#mcp_resource_template{} = R, Opts) ->
    R#mcp_resource_template{
        title = maps:get(title, Opts, R#mcp_resource_template.title),
        annotations = maps:get(annotations, Opts,
                               R#mcp_resource_template.annotations),
        icons = maps:get(icons, Opts, R#mcp_resource_template.icons),
        meta = maps:get(meta, Opts, R#mcp_resource_template.meta)
    };
with_display(#mcp_prompt{} = P, Opts) ->
    P#mcp_prompt{
        title = maps:get(title, Opts, P#mcp_prompt.title),
        icons = maps:get(icons, Opts, P#mcp_prompt.icons),
        meta = maps:get(meta, Opts, P#mcp_prompt.meta)
    }.

%%====================================================================
%% MRTR inputRequests 构造函数
%%
%% handler 返回 `{input_required, #{Id => Request}, State}' 时，Request 用下面
%% 几个函数组：服务端据此做 -32021 能力闸（客户端没在本请求的
%% clientCapabilities 里声明对应能力 ⇒ 不发 input_required）。
%%====================================================================

%% @doc form 模式的 elicitation 请求（`elicitation/create'）。
-spec elicitation_request(map()) -> map().
elicitation_request(Params) when is_map(Params) ->
    #{<<"method">> => ?MCP_METHOD_ELICITATION_CREATE, <<"params">> => Params}.

%% @doc URL 模式的 elicitation：把用户引到一个地址做带外交互（登录、授权、填密钥）。
%%
%% 规范：密钥与凭据 MUST 走 URL 模式。`accept' 只表示用户同意前往，结果由
%% server 在重试时自己核对。Message 可为 `undefined'。
-spec url_elicitation_request(binary(), binary() | undefined) -> map().
url_elicitation_request(Url, Message) when is_binary(Url), byte_size(Url) > 0 ->
    Params0 = #{<<"mode">> => <<"url">>, <<"url">> => Url},
    Params = case Message of
        undefined -> Params0;
        _ when is_binary(Message) -> Params0#{<<"message">> => Message}
    end,
    elicitation_request(Params).

%% @doc sampling 请求（`sampling/createMessage'）。
-spec sampling_request(map()) -> map().
sampling_request(Params) when is_map(Params) ->
    #{<<"method">> => ?MCP_METHOD_SAMPLING_CREATE_MESSAGE, <<"params">> => Params}.

%% @doc roots 请求（`roots/list'）。
-spec roots_request(map()) -> map().
roots_request(Params) when is_map(Params) ->
    #{<<"method">> => ?MCP_METHOD_ROOTS_LIST, <<"params">> => Params}.

%% @doc 工具 handler 自己组好的 CallToolResult：服务端原样回给客户端
%% （`structuredContent'、`isError'、多块 content、`_meta' 都保留），不再经
%% 「binary ⇒ text、map ⇒ 一块 content」的缺省包装。
-spec call_tool_result(map()) -> {call_tool_result, map()}.
call_tool_result(Result) when is_map(Result) ->
    {call_tool_result, Result}.

%%====================================================================
%% 内容构造函数
%%
%% MCP 协议定义了三种内容类型：
%% - text: 纯文本内容
%% - image: Base64 编码的图片数据
%% - resource: 引用已有资源的内容
%%====================================================================

%% @doc 创建文本内容
%%
%% 这是最常用的内容类型，用于返回纯文本结果。
-spec text_content(binary()) -> map().
text_content(Text) ->
    #{
        <<"type">> => <<"text">>,
        <<"text">> => Text
    }.

%% @doc 创建图片内容
-spec image_content(binary(), binary()) -> map().
image_content(Data, MimeType) ->
    #{
        <<"type">> => <<"image">>,
        <<"data">> => Data,
        <<"mimeType">> => MimeType
    }.

%% @doc 创建图片内容（带注释）
-spec image_content(binary(), binary(), map()) -> map().
image_content(Data, MimeType, Annotations) ->
    #{
        <<"type">> => <<"image">>,
        <<"data">> => Data,
        <<"mimeType">> => MimeType,
        <<"annotations">> => Annotations
    }.

%% @doc 创建资源引用内容
-spec resource_content(binary(), binary()) -> map().
resource_content(Uri, MimeType) ->
    #{
        <<"type">> => <<"resource">>,
        <<"resource">> => #{
            <<"uri">> => Uri,
            <<"mimeType">> => MimeType
        }
    }.

%%====================================================================
%% 转换函数
%%
%% 将 Erlang record 转换为 MCP 协议的 JSON 格式（map）。
%% 这些函数用于构建 JSON-RPC 响应。
%%====================================================================

%% @doc 工具记录转为 map
%%
%% 转换后的 map 可直接用于 JSON 编码。
%% 显示用字段（title / annotations / icons / _meta）原样直通；显示名的取用顺序
%% 由客户端决定（title → annotations.title → name），这里不校验 icon 的 scheme / MIME。
-spec tool_to_map(mcp_tool()) -> map().
tool_to_map(#mcp_tool{name = Name, description = Desc, input_schema = Schema,
                       output_schema = OutputSchema, title = Title,
                       annotations = Annotations, icons = Icons, meta = Meta}) ->
    Base = #{
        <<"name">> => Name,
        <<"description">> => Desc,
        <<"inputSchema">> => Schema
    },
    add_optional_fields(Base, [
        {<<"outputSchema">>, OutputSchema},
        {<<"title">>, Title},
        {<<"annotations">>, Annotations},
        {<<"icons">>, non_empty(Icons)},
        {<<"_meta">>, Meta}
    ]).

%% @doc 资源记录转为 map
-spec resource_to_map(mcp_resource()) -> map().
resource_to_map(#mcp_resource{uri = Uri, name = Name, title = Title,
                              description = Desc, mime_type = MimeType,
                              annotations = Annotations, icons = Icons,
                              size = Size, meta = Meta}) ->
    Base = #{
        <<"uri">> => Uri,
        <<"name">> => Name
    },
    add_optional_fields(Base, [
        {<<"title">>, Title},
        {<<"description">>, Desc},
        {<<"mimeType">>, MimeType},
        {<<"annotations">>, Annotations},
        {<<"size">>, Size},
        {<<"icons">>, non_empty(Icons)},
        {<<"_meta">>, Meta}
    ]).

%% @doc 资源模板记录转为 map
-spec resource_template_to_map(mcp_resource_template()) -> map().
resource_template_to_map(#mcp_resource_template{uri_template = UriTemplate,
                                                 name = Name, title = Title,
                                                 description = Desc, mime_type = MimeType,
                                                 annotations = Annotations,
                                                 icons = Icons, meta = Meta}) ->
    Base = #{
        <<"uriTemplate">> => UriTemplate,
        <<"name">> => Name
    },
    add_optional_fields(Base, [
        {<<"title">>, Title},
        {<<"description">>, Desc},
        {<<"mimeType">>, MimeType},
        {<<"annotations">>, Annotations},
        {<<"icons">>, non_empty(Icons)},
        {<<"_meta">>, Meta}
    ]).

%% @doc 提示记录转为 map
-spec prompt_to_map(mcp_prompt()) -> map().
prompt_to_map(#mcp_prompt{name = Name, title = Title, description = Desc,
                          arguments = Args, icons = Icons, meta = Meta}) ->
    Base = #{
        <<"name">> => Name
    },
    WithOptional = add_optional_fields(Base, [
        {<<"title">>, Title},
        {<<"description">>, Desc},
        {<<"icons">>, non_empty(Icons)},
        {<<"_meta">>, Meta}
    ]),
    case Args of
        [] -> WithOptional;
        _ -> WithOptional#{<<"arguments">> => [prompt_arg_to_map(A) || A <- Args]}
    end.

%% @doc 提示参数记录转为 map
-spec prompt_arg_to_map(mcp_prompt_arg()) -> map().
prompt_arg_to_map(#mcp_prompt_arg{name = Name, description = Desc, required = Required}) ->
    Base = #{
        <<"name">> => Name,
        <<"required">> => Required
    },
    add_optional_fields(Base, [{<<"description">>, Desc}]).

%% @doc 服务器能力转为 map
-spec server_capabilities_to_map(mcp_server_capabilities()) -> map().
server_capabilities_to_map(#mcp_server_capabilities{tools = Tools, resources = Resources,
                                                      prompts = Prompts, logging = Logging,
                                                      extensions = Extensions,
                                                      completions = Completions}) ->
    Caps = #{},
    Caps1 = add_capability(Caps, <<"tools">>, Tools),
    Caps2 = add_capability(Caps1, <<"resources">>, Resources),
    Caps3 = add_capability(Caps2, <<"prompts">>, Prompts),
    Caps4 = add_capability(Caps3, <<"logging">>, Logging),
    Caps5 = add_capability(Caps4, <<"completions">>, Completions),
    add_capability(Caps5, <<"extensions">>, Extensions).

%% @doc 客户端能力转为 map
-spec client_capabilities_to_map(mcp_client_capabilities()) -> map().
client_capabilities_to_map(#mcp_client_capabilities{roots = Roots, sampling = Sampling,
                                                      elicitation = Elicitation,
                                                      extensions = Extensions}) ->
    Caps = #{},
    Caps1 = add_capability(Caps, <<"roots">>, Roots),
    Caps2 = add_capability(Caps1, <<"sampling">>, Sampling),
    Caps3 = add_capability(Caps2, <<"elicitation">>, Elicitation),
    add_capability(Caps3, <<"extensions">>, Extensions).

%%====================================================================
%% 内部函数
%%
%% 辅助函数用于简化转换逻辑，处理可选字段和能力配置。
%%====================================================================

%% @private 空的 icons 列表等同于没给（不发空数组）。
non_empty([]) -> undefined;
non_empty(Value) -> Value.

%% @private 添加可选字段到 map
%%
%% 跳过 undefined 值，只添加有效的可选字段。
-spec add_optional_fields(map(), [{binary(), term()}]) -> map().
add_optional_fields(Map, []) ->
    Map;
add_optional_fields(Map, [{_Key, undefined} | Rest]) ->
    add_optional_fields(Map, Rest);
add_optional_fields(Map, [{Key, Value} | Rest]) ->
    add_optional_fields(Map#{Key => Value}, Rest).

%% @private 添加能力到 map
%%
%% 根据能力值的类型决定如何添加：
%% - false: 不添加（能力未启用）
%% - true: 添加空 map（能力已启用，使用默认配置）
%% - map: 添加该 map（能力已启用，有自定义配置）
-spec add_capability(map(), binary(), boolean() | map()) -> map().
add_capability(Map, _Key, false) ->
    Map;
add_capability(Map, <<"extensions">>, Extensions) when is_map(Extensions) ->
    case map_size(Extensions) of
        0 -> Map;
        _ -> Map#{<<"extensions">> => Extensions}
    end;
add_capability(Map, Key, true) ->
    Map#{Key => #{}};
add_capability(Map, Key, SubCaps) when is_map(SubCaps) ->
    Map#{Key => capability_keys_to_wire(SubCaps)}.

%% @private 子能力的 atom 键转 wire 名：`list_changed' → `listChanged'。
%% binary 键原样保留（调用方已经写成 wire 名）；`false' 值的子能力不发。
capability_keys_to_wire(SubCaps) ->
    maps:fold(fun(_K, false, Acc) -> Acc;
                 (K, V, Acc) -> Acc#{capability_key(K) => V}
              end, #{}, SubCaps).

capability_key(list_changed) -> <<"listChanged">>;
capability_key(K) when is_atom(K) -> atom_to_binary(K, utf8);
capability_key(K) -> K.

%%====================================================================
%% 会话工具
%%====================================================================

%% @doc 生成 MCP 会话 ID。
%%
%% session id 承担鉴权语义（拿到 id 即可续接会话），必须 crypto 强随机。
%% 早前 server / handler / cowboy_handler 各有一份逐字节相同的实现，
%% 这里收敛为单一来源。
-spec new_session_id() -> binary().
new_session_id() ->
    Hex = binary:encode_hex(crypto:strong_rand_bytes(16), lowercase),
    <<"mcp-", Hex/binary>>.

%% @doc 大小写不敏感地从 HTTP 头列表取值，缺失返回 undefined。
%%
%% 早前 transport_http / transport_http_gun / handler 各有一份逐字节相同的实现，
%% 这里收敛为单一来源。
-spec get_header([{binary(), binary()}], binary()) -> binary() | undefined.
get_header(Headers, Name) ->
    LowerName = string:lowercase(Name),
    case lists:keyfind(LowerName, 1, [{string:lowercase(K), V} || {K, V} <- Headers]) of
        {_, Value} -> Value;
        false -> undefined
    end.

%% @private Normalize caller-supplied extension configuration.
ensure_extension_map(Map) when is_map(Map) -> Map;
ensure_extension_map(_) -> #{}.
