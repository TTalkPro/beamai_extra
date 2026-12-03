%%%-------------------------------------------------------------------
%%% @doc A2A 1.0 HTTP+JSON（REST）路由
%%%
%%% 把 `{Method, PathSegments}' 映射到操作与路径参数（规范 §11.3，
%%% 以 a2a.proto 的 google.api.http 注解为准）：
%%%
%%% | 方法 | 路径 | 操作 |
%%% |---|---|---|
%%% | POST | `/message:send' | send_message |
%%% | POST | `/message:stream' | send_streaming_message |
%%% | GET | `/tasks/{id}' | get_task |
%%% | GET | `/tasks' | list_tasks |
%%% | POST | `/tasks/{id}:cancel' | cancel_task |
%%% | POST / GET | `/tasks/{id}:subscribe' | subscribe_to_task |
%%% | POST | `/tasks/{taskId}/pushNotificationConfigs' | create_push_config |
%%% | GET | `/tasks/{taskId}/pushNotificationConfigs' | list_push_configs |
%%% | GET | `/tasks/{taskId}/pushNotificationConfigs/{id}' | get_push_config |
%%% | DELETE | `/tasks/{taskId}/pushNotificationConfigs/{id}' | delete_push_config |
%%% | GET | `/extendedAgentCard' | get_extended_agent_card |
%%%
%%% 以上路径都可带 `/{tenant}' 前缀。`SubscribeToTask' 规范正文写 POST、
%%% proto 写 GET，两种都收。
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_a2a_rest).

-export([
    route/2,
    split_path/1,
    path_for/2
]).

%% @doc 路由：返回操作与路径参数（JSON 字段名）
-spec route(binary(), [binary()]) ->
    {ok, beamai_a2a_handler:operation(), map()} | {error, not_found | method_not_allowed}.
route(Method, Segments) ->
    case match(Method, Segments) of
        {ok, _, _} = Hit ->
            Hit;
        Miss ->
            case Segments of
                [Tenant | Rest] when Rest =/= [] ->
                    case match(Method, Rest) of
                        {ok, Op, Params} -> {ok, Op, Params#{<<"tenant">> => Tenant}};
                        _ -> Miss
                    end;
                _ ->
                    Miss
            end
    end.

%% @doc 路径 → 已解码的段（去掉空段）
-spec split_path(binary()) -> [binary()].
split_path(Path) ->
    [uri_string:percent_decode(S) || S <- binary:split(Path, <<"/">>, [global]), S =/= <<>>].

%% @doc 客户端用：操作 + 参数 → {方法, 相对路径}
-spec path_for(beamai_a2a_handler:operation(), map()) -> {binary(), binary()}.
path_for(Op, Params) ->
    Prefix = case maps:get(<<"tenant">>, Params, undefined) of
        T when is_binary(T), T =/= <<>> -> <<"/", (enc(T))/binary>>;
        _ -> <<>>
    end,
    {Method, Path} = op_path(Op, Params),
    {Method, <<Prefix/binary, Path/binary>>}.

%%====================================================================
%% 内部
%%====================================================================

match(<<"POST">>, [<<"message:send">>]) -> {ok, send_message, #{}};
match(<<"POST">>, [<<"message:stream">>]) -> {ok, send_streaming_message, #{}};
match(<<"GET">>, [<<"tasks">>]) -> {ok, list_tasks, #{}};
match(<<"GET">>, [<<"extendedAgentCard">>]) -> {ok, get_extended_agent_card, #{}};
match(Method, [<<"tasks">>, Seg]) ->
    case action(Seg) of
        {Id, <<"cancel">>} when Method =:= <<"POST">> -> {ok, cancel_task, #{<<"id">> => Id}};
        {Id, <<"subscribe">>} when Method =:= <<"POST">>; Method =:= <<"GET">> ->
            {ok, subscribe_to_task, #{<<"id">> => Id}};
        {_Id, Action} when Action =:= <<"cancel">>; Action =:= <<"subscribe">> ->
            {error, method_not_allowed};
        _ when Method =:= <<"GET">> -> {ok, get_task, #{<<"id">> => Seg}};
        _ -> {error, method_not_allowed}
    end;
match(<<"POST">>, [<<"tasks">>, TaskId, <<"pushNotificationConfigs">>]) ->
    {ok, create_push_config, #{<<"taskId">> => TaskId}};
match(<<"GET">>, [<<"tasks">>, TaskId, <<"pushNotificationConfigs">>]) ->
    {ok, list_push_configs, #{<<"taskId">> => TaskId}};
match(<<"GET">>, [<<"tasks">>, TaskId, <<"pushNotificationConfigs">>, Id]) ->
    {ok, get_push_config, #{<<"taskId">> => TaskId, <<"id">> => Id}};
match(<<"DELETE">>, [<<"tasks">>, TaskId, <<"pushNotificationConfigs">>, Id]) ->
    {ok, delete_push_config, #{<<"taskId">> => TaskId, <<"id">> => Id}};
match(_, [<<"message:send">>]) -> {error, method_not_allowed};
match(_, [<<"message:stream">>]) -> {error, method_not_allowed};
match(_, [<<"tasks">> | _]) -> {error, method_not_allowed};
match(_, [<<"extendedAgentCard">>]) -> {error, method_not_allowed};
match(_, _) -> {error, not_found}.

%% `task_x:cancel' → {<<"task_x">>, <<"cancel">>}
action(Seg) ->
    case binary:matches(Seg, <<":">>) of
        [] -> Seg;
        Matches ->
            {Pos, 1} = lists:last(Matches),
            {binary:part(Seg, 0, Pos), binary:part(Seg, Pos + 1, byte_size(Seg) - Pos - 1)}
    end.

op_path(send_message, _) -> {<<"POST">>, <<"/message:send">>};
op_path(send_streaming_message, _) -> {<<"POST">>, <<"/message:stream">>};
op_path(get_task, #{<<"id">> := Id}) -> {<<"GET">>, <<"/tasks/", (enc(Id))/binary>>};
op_path(list_tasks, _) -> {<<"GET">>, <<"/tasks">>};
op_path(cancel_task, #{<<"id">> := Id}) -> {<<"POST">>, <<"/tasks/", (enc(Id))/binary, ":cancel">>};
op_path(subscribe_to_task, #{<<"id">> := Id}) ->
    {<<"POST">>, <<"/tasks/", (enc(Id))/binary, ":subscribe">>};
op_path(create_push_config, #{<<"taskId">> := T}) ->
    {<<"POST">>, <<"/tasks/", (enc(T))/binary, "/pushNotificationConfigs">>};
op_path(list_push_configs, #{<<"taskId">> := T}) ->
    {<<"GET">>, <<"/tasks/", (enc(T))/binary, "/pushNotificationConfigs">>};
op_path(get_push_config, #{<<"taskId">> := T, <<"id">> := Id}) ->
    {<<"GET">>, <<"/tasks/", (enc(T))/binary, "/pushNotificationConfigs/", (enc(Id))/binary>>};
op_path(delete_push_config, #{<<"taskId">> := T, <<"id">> := Id}) ->
    {<<"DELETE">>, <<"/tasks/", (enc(T))/binary, "/pushNotificationConfigs/", (enc(Id))/binary>>};
op_path(get_extended_agent_card, _) -> {<<"GET">>, <<"/extendedAgentCard">>}.

enc(S) ->
    uri_string:quote(S).
