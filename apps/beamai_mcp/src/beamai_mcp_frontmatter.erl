%%%-------------------------------------------------------------------
%%% @doc `SKILL.md' 的 YAML frontmatter：写与读（Skills 扩展，SEP-2640）。
%%%
%%% 本模块不带 YAML 依赖。
%%%
%%% - **写**（`emit/1'）：值一律写成 JSON。YAML 1.2 是 JSON 的超集（双引号
%%%   字符串 / 流式 map / 流式 list 都是合法 YAML），所以写出去的 frontmatter
%%%   任何 YAML 解析器都读得回来。`name' 与 `description' 排最前，其余按键排序。
%%% - **读**（`parse/1,2'）：内置 YAML **子集**解析器——顶层与嵌套的
%%%   `key: value'、块 list、`|' / `>' 块标量（含 `-' / `+' chomp）、单双引号
%%%   标量、JSON 写法的流式值、`#' 注释、BOM 与 CRLF。子集之外的写法（锚点 /
%%%   别名 / 标签、list 项里的 map、多行普通标量、重复的键……）**报错而不是猜**：
%%%   在校验路径上等价于「读不懂就不加载」。要完整 YAML 就用 `parse/2' 的
%%%   `parse_yaml' 选项换成真解析器。
%%%
%%% 读出来的 map 一律 binary 键；`true' / `false' / `null' 是原子，数字是
%%% integer / float——与 `json:decode/1' 解出来的清单项同形，可以直接比较。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_mcp_frontmatter).

-export([split/1, parse/1, parse/2, parse_yaml/1, emit/1]).

-type parse_error() :: {frontmatter_unparsed, binary(), pos_integer() | undefined}.
-export_type([parse_error/0]).

%%====================================================================
%% API
%%====================================================================

%% @doc `SKILL.md' 全文 → `{ok, YamlText, Body}'；不以 frontmatter 开头 ⇒ `none'。
%%
%% 开头允许 UTF-8 BOM；分隔行是单独一行的 `---'（收尾也认 `...'，行尾空白不计）。
-spec split(binary()) -> {ok, binary(), binary()} | none.
split(Text0) when is_binary(Text0) ->
    Text = case Text0 of
        <<16#EF, 16#BB, 16#BF, Rest/binary>> -> Rest;
        _ -> Text0
    end,
    Lines = lines(Text),
    try
        case Lines of
            [First | More] ->
                case rtrim(First) of
                    <<"---">> -> split_end(More, []);
                    _ -> none
                end;
            [] ->
                none
        end
    catch
        %% 不是合法 UTF-8：当作没有 frontmatter
        error:_ -> none
    end.

%% @doc 同 `parse/2'，用内置子集解析器。
-spec parse(binary()) -> {ok, map()} | none | {error, parse_error()}.
parse(Text) ->
    parse(Text, #{}).

%% @doc `SKILL.md' 全文 → frontmatter map（binary 键）。
%%
%% 不以 frontmatter 开头 ⇒ `none'；超出子集 ⇒ `{error, {frontmatter_unparsed, Why, Line}}'。
%% 选项 `parse_yaml'：`fun((binary()) -> map() | {ok, map()} | {error, term()})'，
%% 换成完整的 YAML 解析器（结果的键会统一转成 binary）。
-spec parse(binary(), map()) -> {ok, map()} | none | {error, parse_error()}.
parse(Text, Opts) when is_binary(Text), is_map(Opts) ->
    case split(Text) of
        none ->
            none;
        {ok, Yaml, _Body} ->
            case maps:get(parse_yaml, Opts, undefined) of
                undefined ->
                    parse_yaml(Yaml);
                Fun when is_function(Fun, 1) ->
                    custom_parse(Fun, Yaml)
            end
    end.

%% @doc 内置 YAML **子集**解析器：顶层必须是一张 map。
-spec parse_yaml(binary()) -> {ok, map()} | {error, parse_error()}.
parse_yaml(Yaml) when is_binary(Yaml) ->
    %% 末尾换行后面那个空串不是一行（否则 `|+' 会多出一个换行）
    Lines = case lists:reverse(lines(Yaml)) of
        [<<>> | Rev] -> lists:reverse(Rev);
        _ -> lines(Yaml)
    end,
    Numbered = lists:zip(lists:seq(1, length(Lines)), Lines),
    try
        {Map, Rest} = parse_block(Numbered, 0),
        case [NL || NL <- Rest, not blank_or_comment(NL)] of
            [] -> {ok, Map};
            _ -> unparsed(<<"顶层不是一张 map"/utf8>>, undefined)
        end
    catch
        throw:{frontmatter_unparsed, _, _} = Reason -> {error, Reason};
        %% 不是合法 UTF-8 等：同样按「读不懂」处理，不让异常漏出去
        _:_ -> {error, {frontmatter_unparsed, <<"不是可解析的 UTF-8 文本"/utf8>>, undefined}}
    end.

%% @doc frontmatter map → `<<"---\n…\n---\n">>'。值一律写成 JSON（合法的 YAML 流式写法）。
%%
%% 键可以是 atom 或 binary（嵌套 map 也是）；`name' 与 `description' 排最前。
-spec emit(map()) -> binary().
emit(Frontmatter) when is_map(Frontmatter) ->
    Fm = stringify_keys(Frontmatter),
    Front = [K || K <- [<<"name">>, <<"description">>], maps:is_key(K, Fm)],
    Others = lists:sort(maps:keys(maps:without(Front, Fm))),
    Body = [[yaml_key(K), <<": ">>, json:encode(maps:get(K, Fm)), <<"\n">>]
            || K <- Front ++ Others],
    iolist_to_binary([<<"---\n">>, Body, <<"---\n">>]).

%%====================================================================
%% 内部：分隔
%%====================================================================

split_end([], _Acc) ->
    none;
split_end([Line | More], Acc) ->
    case rtrim(Line) of
        End when End =:= <<"---">>; End =:= <<"...">> ->
            {ok, join(lists:reverse(Acc)), join(More)};
        _ ->
            split_end(More, [Line | Acc])
    end.

lines(Text) ->
    Normalized = binary:replace(Text, <<"\r\n">>, <<"\n">>, [global]),
    binary:split(Normalized, <<"\n">>, [global]).

join(Lines) ->
    iolist_to_binary(lists:join(<<"\n">>, Lines)).

%%====================================================================
%% 内部：YAML 子集
%%====================================================================

unparsed(Why, Line) ->
    throw({frontmatter_unparsed, Why, Line}).

indent_of(Line) ->
    indent_of(Line, 0).

indent_of(<<$\s, Rest/binary>>, N) -> indent_of(Rest, N + 1);
indent_of(_, N) -> N.

blank_or_comment({_, Line}) ->
    case trim(Line) of
        <<>> -> true;
        <<"#", _/binary>> -> true;
        _ -> false
    end.

drop_blank(Lines) ->
    lists:dropwhile(fun blank_or_comment/1, Lines).

is_list_item(Line) ->
    re:run(Line, <<"^\\s*-(\\s|$)">>, [unicode]) =/= nomatch.

%% 一层 map：缩进恰为 Indent 的 `key: value' 行 → {Map, 剩下的行}。
parse_block(Lines, Indent) ->
    parse_block(drop_blank(Lines), Indent, #{}).

parse_block([], _Indent, Acc) ->
    {Acc, []};
parse_block([{N, Line} | More] = Lines, Indent, Acc) ->
    LineIndent = indent_of(Line),
    if
        LineIndent < Indent ->
            {Acc, Lines};
        LineIndent > Indent ->
            unparsed(<<"缩进对不上"/utf8>>, N);
        true ->
            Body = binary:part(Line, Indent, byte_size(Line) - Indent),
            {Key, Value} = key_value(Body, N),
            case maps:is_key(Key, Acc) of
                true -> unparsed(<<"重复的键 "/utf8, Key/binary>>, N);
                false -> ok
            end,
            {Parsed, Rest} = entry_value(Value, More, Indent, N),
            parse_block(drop_blank(Rest), Indent, Acc#{Key => Parsed})
    end.

key_value(Body, N) ->
    Re = <<"^(\"(?:[^\"\\\\]|\\\\.)*\"|'[^']*'|[^\\s:#\\[\\]{},&*!|>'\"%@`-][^:]*?)"
           "\\s*:(?:\\s+(.*)|\\s*)$">>,
    case re:run(Body, Re, [unicode, {capture, all_but_first, binary}]) of
        {match, [RawKey]} -> {key(trim(RawKey), N), <<>>};
        {match, [RawKey, Value]} -> {key(trim(RawKey), N), trim(Value)};
        nomatch -> unparsed(<<"不是 `key: value`: "/utf8, (trim(Body))/binary>>, N)
    end.

key(<<"\"", _/binary>> = Quoted, N) ->
    case decode_json(Quoted) of
        {ok, K} when is_binary(K) -> K;
        _ -> unparsed(<<"双引号键里有 JSON 不认识的转义"/utf8>>, N)
    end;
key(<<"'", _/binary>> = Quoted, _N) ->
    Inner = binary:part(Quoted, 1, byte_size(Quoted) - 2),
    binary:replace(Inner, <<"''">>, <<"'">>, [global]);
key(K, _N) ->
    K.

%% 一个键的值：块标量 / 嵌套块 / 块 list / 行内标量。
entry_value(<<C, _/binary>> = Header, More, Indent, N) when C =:= $|; C =:= $> ->
    block_scalar(Header, More, Indent, N);
entry_value(Value, More, Indent, N) ->
    case Value =:= <<>> orelse binary:first(Value) =:= $# of
        true -> nested_value(More, Indent, N);
        false -> {scalar(Value, N), More}
    end.

nested_value(More, Indent, N) ->
    case drop_blank(More) of
        [] ->
            {null, More};
        [{_, Next} | _] = Rest ->
            NextIndent = indent_of(Next),
            IsItem = is_list_item(Next),
            if
                NextIndent < Indent ->
                    {null, More};
                NextIndent =:= Indent, not IsItem ->
                    {null, More};
                IsItem ->
                    %% 块 list（YAML 允许 list 与键同缩进）
                    parse_list(Rest, NextIndent, N + 1);
                true ->
                    parse_block(Rest, NextIndent)
            end
    end.

%% 块 list：每项以 `- ' 起头、缩进恰为 Indent → {[值], 剩下的行}。
parse_list(Lines, Indent, Line0) ->
    parse_list(drop_blank(Lines), Indent, Line0, []).

parse_list([{N, Line} | More] = Lines, Indent, _Prev, Acc) ->
    case indent_of(Line) =:= Indent andalso is_list_item(Line) of
        true ->
            Tail = binary:part(Line, Indent, byte_size(Line) - Indent),
            Item = re:replace(Tail, <<"^-\\s*">>, <<>>, [unicode, {return, binary}]),
            MapLike = re:run(Item, <<"^[A-Za-z0-9_\"'][^:]*:(\\s.*)?$">>, [unicode]),
            if
                Item =:= <<>> ->
                    unparsed(<<"list 项里的嵌套块"/utf8>>, N);
                MapLike =/= nomatch ->
                    unparsed(<<"list 项里的 map"/utf8>>, N);
                true ->
                    parse_list(drop_blank(More), Indent, N, [scalar(Item, N) | Acc])
            end;
        false ->
            {lists:reverse(Acc), Lines}
    end;
parse_list([], _Indent, _N, Acc) ->
    {lists:reverse(Acc), []}.

%% `|' / `>' 块标量：吃掉比 Indent 缩进更深的行（与空行）。
block_scalar(Header, More, Indent, N) ->
    Style = binary:first(Header),
    Chomp = case re:run(Header, <<"^[|>]([-+]?)\\s*(#.*)?$">>,
                        [unicode, {capture, [1], binary}]) of
        {match, [C]} -> C;
        nomatch -> unparsed(<<"块标量的缩进指示符"/utf8>>, N)
    end,
    {BodyLines, Rest} = lists:splitwith(
        fun({_, L}) -> trim(L) =:= <<>> orelse indent_of(L) > Indent end, More),
    Used = [indent_of(L) || {_, L} <- BodyLines, trim(L) =/= <<>>],
    Base = case Used of
        [] -> 0;
        _ -> lists:min(Used)
    end,
    Cut = [case trim(L) of
               <<>> -> <<>>;
               _ -> binary:part(L, Base, byte_size(L) - Base)
           end || {_, L} <- BodyLines],
    Trimmed = lists:reverse(lists:dropwhile(fun(L) -> L =:= <<>> end,
                                            lists:reverse(Cut))),
    Text = case Style of
        $| -> join(Trimmed);
        $> -> fold(Trimmed)
    end,
    Value = case Chomp of
        <<"-">> ->
            Text;
        <<"+">> ->
            Extra = length(Cut) - length(Trimmed) + 1,
            <<Text/binary, (binary:copy(<<"\n">>, Extra))/binary>>;
        _ when Text =:= <<>> ->
            <<>>;
        _ ->
            <<Text/binary, "\n">>
    end,
    {Value, Rest}.

%% 折叠：相邻非空行用空格接；k 个空行变成 k 个换行。
fold(Lines) ->
    Groups = group_by_empty(Lines),
    Parts = [case G of
                 [<<>> | _] -> binary:copy(<<"\n">>, length(G));
                 _ -> iolist_to_binary(lists:join(<<" ">>, G))
             end || G <- Groups],
    lists:foldl(fun(Part, <<>>) -> Part;
                   (<<"\n", PartRest/binary>>, Acc) -> <<Acc/binary, PartRest/binary, "\n">>;
                   (Part, Acc) ->
                        case binary:last(Acc) of
                            $\n -> <<Acc/binary, Part/binary>>;
                            _ -> <<Acc/binary, " ", Part/binary>>
                        end
                end, <<>>, Parts).

group_by_empty([]) ->
    [];
group_by_empty([H | _] = Lines) ->
    IsEmpty = H =:= <<>>,
    {Group, Rest} = lists:splitwith(fun(L) -> (L =:= <<>>) =:= IsEmpty end, Lines),
    [Group | group_by_empty(Rest)].

%% 行内标量。引号 / 流式值走 JSON；普通标量认 true / false / null / 数字，其余是字符串。
scalar(Raw, N) ->
    case trim(Raw) of
        <<>> -> null;
        <<"\"", _/binary>> = S -> double_quoted(S, N);
        <<"'", _/binary>> = S -> single_quoted(S, N);
        <<C, _/binary>> = S when C =:= $[; C =:= ${ ->
            case decode_json(S) of
                {ok, V} -> V;
                error -> unparsed(<<"流式 list / map 不是 JSON 写法"/utf8>>, N)
            end;
        <<C, _/binary>> when C =:= $&; C =:= $*; C =:= $!; C =:= $%;
                             C =:= $@; C =:= $` ->
            unparsed(<<"锚点 / 别名 / 标签"/utf8>>, N);
        S ->
            plain(strip_comment(S))
    end.

double_quoted(S, N) ->
    case dq_end(S, 1) of
        {ok, End} ->
            Quoted = binary:part(S, 0, End),
            Tail = binary:part(S, End, byte_size(S) - End),
            ok = trailing_ok(Tail, N),
            case decode_json(Quoted) of
                {ok, V} when is_binary(V) -> V;
                _ -> unparsed(<<"双引号标量里有 JSON 不认识的转义"/utf8>>, N)
            end;
        error ->
            unparsed(<<"双引号标量没有收尾"/utf8>>, N)
    end.

%% 找双引号标量的收尾位置（收尾引号之后的偏移）。
dq_end(S, I) when I >= byte_size(S) -> error;
dq_end(S, I) ->
    case binary:at(S, I) of
        $\\ -> dq_end(S, I + 2);
        $" -> {ok, I + 1};
        _ -> dq_end(S, I + 1)
    end.

single_quoted(S, N) ->
    case sq_end(S, 1) of
        {ok, End} ->
            Inner = binary:part(S, 1, End - 2),
            Tail = binary:part(S, End, byte_size(S) - End),
            ok = trailing_ok(Tail, N),
            binary:replace(Inner, <<"''">>, <<"'">>, [global]);
        error ->
            unparsed(<<"单引号标量没有收尾"/utf8>>, N)
    end.

sq_end(S, I) when I >= byte_size(S) -> error;
sq_end(S, I) ->
    case binary:at(S, I) of
        $' when I + 1 < byte_size(S) ->
            case binary:at(S, I + 1) of
                $' -> sq_end(S, I + 2);
                _ -> {ok, I + 1}
            end;
        $' -> {ok, I + 1};
        _ -> sq_end(S, I + 1)
    end.

%% 引号标量之后只许有空白或 ` # 注释'。
trailing_ok(Tail, N) ->
    case trim(Tail) of
        <<>> -> ok;
        <<"#", _/binary>> when Tail =/= <<>> ->
            case binary:first(Tail) of
                C when C =:= $\s; C =:= $\t -> ok;
                _ -> unparsed(<<"引号标量后面有多余内容"/utf8>>, N)
            end;
        _ -> unparsed(<<"引号标量后面有多余内容"/utf8>>, N)
    end.

%% 去掉普通标量后面的 ` # 注释'（`#' 前必须有空白）。
strip_comment(S) ->
    case re:run(S, <<"\\s+#">>, [unicode]) of
        {match, [{Pos, _}]} -> rtrim(binary:part(S, 0, Pos));
        nomatch -> S
    end.

plain(T) when T =:= <<"true">>; T =:= <<"True">>; T =:= <<"TRUE">> -> true;
plain(T) when T =:= <<"false">>; T =:= <<"False">>; T =:= <<"FALSE">> -> false;
plain(T) when T =:= <<"null">>; T =:= <<"Null">>; T =:= <<"NULL">>; T =:= <<"~">> -> null;
plain(T) ->
    case re:run(T, <<"^[-+]?(0|[1-9][0-9]*)$">>) of
        {match, _} ->
            binary_to_integer(strip_plus(T));
        nomatch ->
            case re:run(T, <<"^[-+]?([0-9]+\\.[0-9]*|\\.[0-9]+)([eE][-+]?[0-9]+)?$">>) of
                {match, _} -> to_float(strip_plus(T));
                nomatch -> T
            end
    end.

strip_plus(<<"+", Rest/binary>>) -> Rest;
strip_plus(T) -> T.

%% `.5' / `1.' / `-.5e3' 这类 YAML 合法但 binary_to_float 不认的写法补成 D.D。
to_float(T) ->
    {Sign, Digits} = case T of
        <<"-", R/binary>> -> {<<"-">>, R};
        _ -> {<<>>, T}
    end,
    [Mantissa | Exp] = re:split(Digits, <<"[eE]">>, [{return, binary}, {parts, 2}]),
    [IntPart, FracPart] = binary:split(Mantissa, <<".">>),
    Int = case IntPart of <<>> -> <<"0">>; _ -> IntPart end,
    Frac = case FracPart of <<>> -> <<"0">>; _ -> FracPart end,
    ExpPart = case Exp of [] -> <<>>; [E] -> <<"e", E/binary>> end,
    binary_to_float(<<Sign/binary, Int/binary, ".", Frac/binary, ExpPart/binary>>).

decode_json(Bin) ->
    try {ok, json:decode(Bin)}
    catch _:_ -> error
    end.

custom_parse(Fun, Yaml) ->
    try Fun(Yaml) of
        {ok, Map} when is_map(Map) -> {ok, stringify_keys(Map)};
        Map when is_map(Map) -> {ok, stringify_keys(Map)};
        _ -> {error, {frontmatter_unparsed, <<"frontmatter 不是一张 map"/utf8>>, undefined}}
    catch
        _:_ -> {error, {frontmatter_unparsed, <<"YAML 解析器报错"/utf8>>, undefined}}
    end.

%%====================================================================
%% 内部：写
%%====================================================================

yaml_key(K) ->
    case re:run(K, <<"^[A-Za-z0-9_][A-Za-z0-9_.-]*$">>) of
        {match, _} -> K;
        nomatch -> json:encode(K)
    end.

stringify_keys(M) when is_map(M) ->
    maps:fold(fun(K, V, Acc) -> Acc#{key_to_binary(K) => stringify_keys(V)} end,
              #{}, M);
stringify_keys(L) when is_list(L) ->
    [stringify_keys(V) || V <- L];
stringify_keys(V) ->
    V.

key_to_binary(K) when is_binary(K) -> K;
key_to_binary(K) when is_atom(K) -> atom_to_binary(K, utf8);
key_to_binary(K) when is_integer(K) -> integer_to_binary(K);
key_to_binary(K) when is_list(K) -> unicode:characters_to_binary(K).

trim(B) -> string:trim(B).

rtrim(B) -> string:trim(B, trailing).
