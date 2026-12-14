%%%-------------------------------------------------------------------
%%% @doc MCP 传输层行为定义
%%%
%%% 定义 MCP 传输层的通用接口。
%%% 所有传输实现（Stdio、SSE、HTTP）都需要实现此行为。
%%%
%%% == 传输类型 ==
%%%
%%% - Stdio: 通过标准输入输出与本地进程通信（仅客户端）
%%% - SSE: Server-Sent Events 流式传输（客户端和服务端）
%%% - HTTP: Streamable HTTP POST + SSE（客户端和服务端）
%%%
%%% == 回调函数 ==
%%%
%%% - connect/1: 建立连接
%%% - send/2: 发送消息
%%% - recv/2: 接收消息
%%% - close/1: 关闭连接
%%%
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_mcp_transport).

%%====================================================================
%% 行为定义
%%====================================================================

%% @doc 建立传输连接
%%
%% @param Config 传输配置
%% @returns {ok, State} | {error, Reason}
-callback connect(Config :: map()) ->
    {ok, State :: term()} | {error, Reason :: term()}.

%% @doc 发送消息
%%
%% @param Message 要发送的消息（已编码的 JSON）
%% @param State 传输状态
%% @returns {ok, NewState} | {error, Reason}
-callback send(Message :: binary(), State :: term()) ->
    {ok, NewState :: term()} | {error, Reason :: term()}.

%% @doc 接收消息
%%
%% @param Timeout 超时时间（毫秒）
%% @param State 传输状态
%%
%% 返回 `{wait, NewState}' 表示“这一轮没有读到完整消息”，但 NewState 里
%% 可能已经攒下了本次到达的分块（body 片段、半个 SSE 事件、半行 stdio）。
%% 调用方**必须**保存 NewState 再继续轮询：底层事件（gun 事件、port 数据）
%% 已经从队列里取走，不会再来第二次，丢掉 state 就等于丢掉已到手的字节。
%%
%% `{error, Reason}' 只用于真正失败的场景（连接断、worker 死、响应过大）。
%%
%% @returns {ok, Message, NewState} | {wait, NewState} | {error, Reason}
-callback recv(Timeout :: timeout(), State :: term()) ->
    {ok, Message :: binary(), NewState :: term()} |
    {wait, NewState :: term()} |
    {error, Reason :: term()}.

%% @doc 关闭连接
%%
%% @param State 传输状态
%% @returns ok | {error, Reason}
-callback close(State :: term()) ->
    ok | {error, Reason :: term()}.

%% 可选回调：检查连接状态
-callback is_connected(State :: term()) -> boolean().

%% Optional callback: HTTP transports carry the negotiated MCP protocol
%% version in every request after initialize.
-callback set_protocol_version(Version :: binary(), State :: term()) ->
    NewState :: term().

%% Optional callback: send with extra per-request headers (HTTP transports;
%% the client uses it for SEP-2243 Mcp-Param-* headers). Transports without
%% it are sent the message through send/2 and the headers are dropped.
-callback send_with_headers(Message :: binary(),
                            Headers :: [{binary(), binary()}],
                            State :: term()) ->
    {ok, NewState :: term()} | {error, Reason :: term()}.

-optional_callbacks([is_connected/1, set_protocol_version/2,
                     send_with_headers/3]).

%%====================================================================
%% API 导出
%%====================================================================

-export([
    create/1,
    connect/2,
    send/3,
    recv/3,
    close/2
]).

%%====================================================================
%% 类型定义
%%====================================================================

-type transport() :: {Module :: module(), State :: term()}.

-export_type([transport/0]).

%%====================================================================
%% API 函数
%%====================================================================

%% @doc 根据配置创建传输层
%%
%% @param Config 传输配置
%%   - transport: stdio | sse | http
%%   - 其他传输特定配置
%% @returns {ok, Transport} | {error, Reason}
%%
%% 注：HTTP/SSE 传输统一走 Gun 后端（支持 HTTP/2）。原先并存的 hackney 后端
%% （beamai_mcp_transport_http / _sse）与 Gun 版是两套重复实现，且从未成为默认，
%% 已删除。`backend' 配置键随之废弃。
-spec create(map()) -> {ok, transport()} | {error, term()}.
create(#{transport := stdio} = Config) ->
    case beamai_mcp_transport_stdio:connect(Config) of
        {ok, State} -> {ok, {beamai_mcp_transport_stdio, State}};
        Error -> Error
    end;
create(#{transport := sse} = Config) ->
    case beamai_mcp_transport_sse_gun:connect(Config) of
        {ok, State} -> {ok, {beamai_mcp_transport_sse_gun, State}};
        Error -> Error
    end;
create(#{transport := http} = Config) ->
    case beamai_mcp_transport_http_gun:connect(Config) of
        {ok, State} -> {ok, {beamai_mcp_transport_http_gun, State}};
        Error -> Error
    end;
create(#{transport := Transport}) ->
    {error, {unsupported_transport, Transport}};
create(_) ->
    {error, missing_transport}.

%% @doc 建立连接
%%
%% @param Module 传输模块
%% @param Config 传输配置
%% @returns {ok, State} | {error, Reason}
-spec connect(module(), map()) -> {ok, term()} | {error, term()}.
connect(Module, Config) ->
    Module:connect(Config).

%% @doc 发送消息
%%
%% @param Module 传输模块
%% @param Message 消息
%% @param State 传输状态
%% @returns {ok, NewState} | {error, Reason}
-spec send(module(), binary(), term()) -> {ok, term()} | {error, term()}.
send(Module, Message, State) ->
    Module:send(Message, State).

%% @doc 接收消息
%%
%% @param Module 传输模块
%% @param Timeout 超时
%% @param State 传输状态
%% @returns {ok, Message, NewState} | {wait, NewState} | {error, Reason}
-spec recv(module(), timeout(), term()) ->
    {ok, binary(), term()} | {wait, term()} | {error, term()}.
recv(Module, Timeout, State) ->
    Module:recv(Timeout, State).

%% @doc 关闭连接
%%
%% @param Module 传输模块
%% @param State 传输状态
%% @returns ok | {error, Reason}
-spec close(module(), term()) -> ok | {error, term()}.
close(Module, State) ->
    Module:close(State).
