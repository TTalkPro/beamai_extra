%%%-------------------------------------------------------------------
%%% @doc MCP Tool 到 beamai_agent Tool 转换器
%%%
%%% 将 MCP 工具定义转换为 beamai_agent 兼容格式。
%%%
%%% == 主要功能 ==
%%%
%%% - 转换单个或批量 MCP 工具
%%% - 适配 MCP handler 为 beamai_agent handler
%%% - 提取和转换 MCP 内容格式
%%%
%%% == 使用示例 ==
%%%
%%% ```erlang
%%% %% 转换 MCP 工具
%%% McpTool = beamai_mcp_types:make_tool(...),
%%% AgentTool = beamai_mcp_adapter:mcp_tool_to_beamai_tool(McpTool),
%%%
%%% %% 使用转换后的工具
%%% {ok, Agent} = beamai_agent:start_link(<<"my_agent">>, #{
%%%     tools => [AgentTool],
%%%     ...
%%% }).
%%% ```
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_mcp_adapter).

-include("beamai_mcp.hrl").

-dialyzer({nowarn_function, json_schema_to_parameter/1}).

%%====================================================================
%% API 导出
%%====================================================================

-export([
    mcp_tool_to_beamai_tool/1,
    mcp_tools_to_beamai_tools/1,
    adapt_handler/1,
    adapt_handler/2
]).

%% 内容提取
-export([
    extract_text_from_contents/1,
    extract_content/1
]).

%% 错误格式化
-export([
    format_error/1
]).

%%====================================================================
%% API 函数
%%====================================================================

%% @doc 转换单个 MCP tool 为 beamai_agent tool
%%
%% MCP tool 使用 record 结构，beamai_agent 使用 map。
%% 主要转换：
%% - name 清洗成 provider 认的工具名（`^[a-zA-Z0-9_-]{1,64}$`，OpenAI 与 Anthropic
%%   的交集；规则用 beamai 的 `beamai_tool:sanitize_name/1`）：MCP server 的工具名常带 `.` `/`，原样发出去
%%   会被 provider 400。原名记在 `metadata => #{mcp_name => 原名}`；handler 是 MCP
%%   侧的闭包，调 server 时用的仍是原名
%% - description 保持不变
%% - input_schema（JSON Schema）**原样**作为 beamai tool 的 `input_schema`：
%%   beamai ≥ 2.3 把它原样发给模型，并在调用前按放行优先（lenient）模式校验
%%   （见 beamai designs/tool_schema_unify.md）；同时保留有损转换出的 `parameters`，
%%   供旧版 beamai（不认 input_schema）使用
%% - handler 需要适配返回格式
%%
%% @param McpTool MCP 工具 record
%% @returns beamai_agent 工具 map
-spec mcp_tool_to_beamai_tool(#mcp_tool{}) -> map().
mcp_tool_to_beamai_tool(#mcp_tool{
    name = Name,
    description = Description,
    input_schema = InputSchema,
    handler = Handler
}) ->
    #{
        name => beamai_tool:sanitize_name(Name),
        description => Description,
        input_schema => InputSchema,
        parameters => json_schema_to_parameters(InputSchema),
        handler => adapt_handler(Handler),
        metadata => #{mcp_name => Name}
    }.

%% @doc 批量转换 MCP tools
%%
%% 名字清洗同 mcp_tool_to_beamai_tool/1；同一批里清洗后撞名（`a.b` 与 `a/b` 都成
%% `a_b`，或撞上另一个本来就合法的名字）的，被改过名的那些再加 6 位哈希后缀
%% （由原名算出，确定性）。本来就合法的名字不动。
%%
%% @param McpTools MCP 工具列表
%% @returns beamai_agent 工具列表
-spec mcp_tools_to_beamai_tools([#mcp_tool{}]) -> [map()].
mcp_tools_to_beamai_tools(McpTools) ->
    Tools = [mcp_tool_to_beamai_tool(T) || T <- McpTools],
    Counts = lists:foldl(fun(#{name := N}, Acc) -> maps:update_with(N, fun(C) -> C + 1 end, 1, Acc) end,
                         #{}, Tools),
    [case Tool of
         #{name := N, metadata := #{mcp_name := Orig}} when N =/= Orig ->
             case maps:get(N, Counts) > 1 of
                 true -> Tool#{name => hashed_name(N, Orig)};
                 false -> Tool
             end;
         _ ->
             Tool
     end || Tool <- Tools].

%% @doc 适配 MCP handler 为 beamai_agent handler (arity/1)
%%
%% MCP handler 返回格式：
%% - 成功: {ok, [ContentObject]}
%% - 失败: {error, Reason}
%%
%% beamai_core tool executor 只接受 tagged result：
%% - 成功: {ok, Value}（或 {ok, Value, Writes}）
%% - 失败: {error, Reason}
%%
%% @param McpHandler MCP 风格的处理函数
%% @returns beamai_agent 风格的处理函数
-spec adapt_handler(function()) -> function().
adapt_handler(McpHandler) ->
    fun(Args) ->
        case safe_call_mcp_handler(McpHandler, Args) of
            {ok, Contents} ->
                %% 提取文本内容
                {ok, extract_text_from_contents(Contents)};
            {error, Reason} ->
                {error, format_error(Reason)}
        end
    end.

%% @doc 适配 MCP handler 为 beamai_agent handler (arity/2，带 Context)
%%
%% 某些 beamai_agent handler 接受两个参数：Args 和 Context。
%% 这个版本忽略 Context，只传递 Args 给 MCP handler。
%%
%% @param McpHandler MCP 风格的处理函数
%% @returns beamai_agent 风格的处理函数（arity/2）
-spec adapt_handler(function(), ignore_context) -> function().
adapt_handler(McpHandler, ignore_context) ->
    fun(Args, _Context) ->
        case safe_call_mcp_handler(McpHandler, Args) of
            {ok, Contents} ->
                {ok, extract_text_from_contents(Contents)};
            {error, Reason} ->
                {error, format_error(Reason)}
        end
    end.

%% @doc 从 MCP 内容对象列表中提取文本
%%
%% MCP 内容格式：
%% ```
%% [
%%   #{<<"type">> => <<"text">>, <<"text">> => <<"content">>},
%%   #{<<"type">> => <<"image">>, <<"data">> => <<"base64">>, ...}
%% ]
%% ```
%%
%% 当前实现只提取 text 类型的内容。
%%
%% @param Contents MCP 内容对象列表
%% @returns 提取的文本内容（二进制）
-spec extract_text_from_contents([map()]) -> binary().
extract_text_from_contents([]) ->
    <<"No content returned">>;
extract_text_from_contents(Contents) when is_list(Contents) ->
    TextParts = lists:filtermap(fun(Content) ->
        case maps:get(<<"type">>, Content, undefined) of
            <<"text">> ->
                {true, maps:get(<<"text">>, Content, <<>>)};
            _ ->
                %% 忽略其他类型（image, resource）
                false
        end
    end, Contents),
    case TextParts of
        [] -> <<"No text content">>;
        Parts -> iolist_to_binary(lists:join(<<"\n">>, Parts))
    end;
extract_text_from_contents(_) ->
    <<"Invalid content format">>.

%% @doc 从 MCP 工具调用结果中提取内容
%%
%% MCP 工具返回格式：
%% ```
%% #{
%%   <<"content">> => [ContentObject],
%%   <<"isError">> => false
%% }
%% ```
%%
%% @param Result MCP 工具调用结果
%% @returns 提取的文本内容
-spec extract_content(map()) -> binary().
%% isError 必须**排在前面**判断。
%%
%% 旧顺序把 `#{<<"content">> := Contents} when is_list(Contents)' 放在首位，
%% 而任何符合 MCP 规范的结果（无论成功还是失败）都带 list 型 content——
%% 于是 isError 那条子句永远匹配不到，是死代码：工具报的错会被当成**正常内容**
%% 交给模型，"Error: " 前缀从来没加上过。模型看到 "file not found"
%% 会以为那就是工具的正常返回值。
extract_content(#{<<"isError">> := true, <<"content">> := Contents}) when is_list(Contents) ->
    <<"Error: ", (extract_text_from_contents(Contents))/binary>>;
extract_content(#{<<"content">> := Contents}) when is_list(Contents) ->
    extract_text_from_contents(Contents);
extract_content(Result) when is_map(Result) ->
    %% 尝试转换为 JSON
    try
        beamai_utils:encode_json(Result)
    catch
        _:_ -> <<"Success">>
    end;
extract_content(_) ->
    <<"Success">>.

%% @doc 格式化错误为可读字符串
%%
%% 支持多种错误格式：
%% - MCP JSON-RPC 错误 map
%% - 二进制字符串
%% - 其他 Erlang term
%%
%% @param Error 错误信息
%% @returns 格式化的错误字符串
-spec format_error(term()) -> binary().
format_error(#{<<"message">> := Msg, <<"code">> := Code}) when is_binary(Msg) ->
    CodeBin = integer_to_binary(Code),
    <<"Error [", CodeBin/binary, "]: ", Msg/binary>>;
format_error(#{<<"message">> := Msg}) when is_binary(Msg) ->
    <<"Error: ", Msg/binary>>;
format_error(Error) when is_binary(Error) ->
    <<"Error: ", Error/binary>>;
format_error(Error) when is_atom(Error) ->
    ErrorBin = atom_to_binary(Error, utf8),
    <<"Error: ", ErrorBin/binary>>;
format_error(Error) ->
    ErrorBin = iolist_to_binary(io_lib:format("~p", [Error])),
    <<"Error: ", ErrorBin/binary>>.

%%====================================================================
%% 内部函数
%%====================================================================

%% @private 同一批撞名时：截到 57 个字符 + `_` + 原名的 6 位哈希（总长 ≤ 64）
-spec hashed_name(binary(), binary()) -> binary().
hashed_name(Clean, Orig) ->
    Prefix = case byte_size(Clean) > 57 of
                 true -> binary:part(Clean, 0, 57);
                 false -> Clean
             end,
    <<Prefix/binary, "_", (name_hash(Orig))/binary>>.

-spec name_hash(binary()) -> binary().
name_hash(Name) ->
    iolist_to_binary(io_lib:format("~6.16.0b", [erlang:phash2(Name, 16#1000000)])).

%% @private 把 MCP 的 JSON Schema 转成 beamai_tool 参数 DSL。
%%
%% beamai_tool:build_json_schema/1 把 parameters map 的每一项当作“参数声明”，
%% 不能直接接收 JSON Schema。这里保留 type、description、required、enum、
%% items 和 properties；其它关键字不影响 beamai 当前执行路径，先安全省略。
%% 投影的固定结构键与类型值是 atom，但远端属性名 / 枚举值保持 binary；
%% 不从外部输入新建 atom。原始 input_schema 仍透传并在 beamai 执行路径优先，
%% 因此本投影只是兼容用的近似，不是完整 schema 或安全边界。
-spec json_schema_to_parameters(map()) -> map().
json_schema_to_parameters(Schema) ->
    case schema_type(Schema) of
        object ->
            Required = maps:get(<<"required">>, Schema, []),
            Properties = maps:get(<<"properties">>, Schema, #{}),
            maps:fold(fun(Key, SubSchema, Acc) ->
                Base = json_schema_to_parameter(SubSchema),
                RequiredFlag = lists:member(to_binary(Key), Required),
                Acc#{Key => Base#{required => RequiredFlag}}
            end, #{}, Properties);
        _ ->
            %% 非对象输入 schema 无参数可声明；保持 beamai 可用的保守兼容。
            #{}
    end.

-spec json_schema_to_parameter(term()) -> map().
json_schema_to_parameter(Schema) when is_map(Schema) ->
    Base = case schema_type(Schema) of
        undefined -> #{};
        Type -> #{type => Type}
    end,
    WithDescription = case maps:get(<<"description">>, Schema, undefined) of
        undefined -> Base;
        Description -> Base#{description => Description}
    end,
    WithEnum = case maps:get(<<"enum">>, Schema, undefined) of
        undefined -> WithDescription;
        Enum -> WithDescription#{enum => Enum}
    end,
    WithItems = case maps:get(<<"items">>, Schema, undefined) of
        Item when is_map(Item) -> WithEnum#{items => json_schema_to_parameter(Item)};
        _ -> WithEnum
    end,
    %% 读原 schema 的 properties（原来误读转换后的 map，嵌套属性一律丢失）
    case maps:get(<<"properties">>, Schema, undefined) of
        Properties when is_map(Properties) ->
            WithItems#{properties =>
                       maps:map(fun(_, SubSchema) ->
                                    json_schema_to_parameter(SubSchema)
                                end, Properties)};
        _ ->
            WithItems
    end;
json_schema_to_parameter(_) ->
    #{}.

-spec to_binary(binary() | atom() | string()) -> binary().
to_binary(Key) when is_binary(Key) -> Key;
to_binary(Key) when is_atom(Key) -> atom_to_binary(Key, utf8);
to_binary(Key) when is_list(Key) -> list_to_binary(Key).

-spec schema_type(map()) -> atom() | undefined.
schema_type(#{<<"type">> := <<"object">>}) -> object;
schema_type(#{<<"type">> := <<"string">>}) -> string;
schema_type(#{<<"type">> := <<"integer">>}) -> integer;
schema_type(#{<<"type">> := <<"number">>}) -> float;
schema_type(#{<<"type">> := <<"boolean">>}) -> boolean;
schema_type(#{<<"type">> := <<"array">>}) -> array;
schema_type(#{type := object}) -> object;
schema_type(#{type := string}) -> string;
schema_type(#{type := integer}) -> integer;
schema_type(#{type := number}) -> float;
schema_type(#{type := boolean}) -> boolean;
schema_type(#{type := array}) -> array;
schema_type(_) -> undefined.

%% @private 安全调用 MCP handler
%%
%% 捕获所有异常并转换为 {error, Reason} 格式。
-spec safe_call_mcp_handler(function(), map()) ->
    {ok, [map()]} | {error, term()}.
safe_call_mcp_handler(Handler, Args) ->
    try
        case erlang:fun_info(Handler, arity) of
            {arity, 1} ->
                Handler(Args);
            {arity, 0} ->
                Handler();
            _ ->
                {error, invalid_handler_arity}
        end
    catch
        Class:Reason:_Stack ->
            {error, {Class, Reason}}
    end.
