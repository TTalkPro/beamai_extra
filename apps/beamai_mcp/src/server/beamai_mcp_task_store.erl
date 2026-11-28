%%%-------------------------------------------------------------------
%%% @doc Default in-memory backend for the MCP Tasks extension.
%%%
%%% The server only depends on these five callbacks. A host can replace this
%%% module later with an ETS or persistent implementation without changing the
%%% wire protocol.
%%% @end
%%%-------------------------------------------------------------------
-module(beamai_mcp_task_store).

-behaviour(gen_server).

-include("beamai_mcp.hrl").

-export([
    start_link/0,
    create/5,
    get/2,
    update/4,
    cancel/2
]).

-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2,
         code_change/3]).

-record(state, {tasks = #{} :: #{binary() => #mcp_task{}}}).

%%====================================================================
%% API
%%====================================================================

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link(?MODULE, [], []).

-spec create(pid(), binary(), binary(), pos_integer(), pos_integer()) ->
    ok | {error, exists}.
create(Store, Id, Status, PollMs, TtlMs)
  when is_binary(Id), is_binary(Status), is_integer(PollMs), PollMs > 0,
       is_integer(TtlMs), TtlMs > 0 ->
    gen_server:call(Store, {create, Id, Status, PollMs, TtlMs}).

-spec get(pid(), binary()) ->
    {ok, #mcp_task{}} | {error, not_found | expired}.
get(Store, Id) ->
    gen_server:call(Store, {get, Id}).

-spec update(pid(), binary(), binary(), term()) ->
    {ok, #mcp_task{}} | {error, not_found}.
update(Store, Id, Status, Result) when is_binary(Status) ->
    gen_server:call(Store, {update, Id, Status, Result}).

-spec cancel(pid(), binary()) -> {ok, #mcp_task{}} | {error, not_found}.
cancel(Store, Id) ->
    update(Store, Id, <<"cancelled">>, undefined).

%%====================================================================
%% gen_server callbacks
%%====================================================================

-spec init([]) -> {ok, #state{}}.
init([]) ->
    {ok, #state{}}.

-spec handle_call(term(), {pid(), term()}, #state{}) ->
    {reply, term(), #state{}}.
handle_call({create, Id, Status, PollMs, TtlMs}, _From,
            #state{tasks = Tasks} = State) ->
    case maps:is_key(Id, Tasks) of
        true ->
            {reply, {error, exists}, State};
        false ->
            Now = erlang:system_time(millisecond),
            Task = #mcp_task{id = Id, status = Status, poll_ms = PollMs,
                             ttl_ms = TtlMs, created_at = Now,
                             updated_at = Now},
            {reply, ok, State#state{tasks = Tasks#{Id => Task}}}
    end;
handle_call({get, Id}, _From, #state{tasks = Tasks} = State) ->
    case maps:get(Id, Tasks, undefined) of
        undefined ->
            {reply, {error, not_found}, State};
        Task ->
            case expired(Task) of
                true ->
                    State1 = State#state{tasks = maps:remove(Id, Tasks)},
                    {reply, {error, expired}, State1};
                false ->
                    {reply, {ok, Task}, State}
            end
    end;
handle_call({update, Id, Status, Result}, _From,
            #state{tasks = Tasks} = State) ->
    case maps:get(Id, Tasks, undefined) of
        undefined ->
            {reply, {error, not_found}, State};
        Task ->
            NewTask = Task#mcp_task{
                status = Status,
                result = Result,
                updated_at = erlang:system_time(millisecond)
            },
            {reply, {ok, NewTask},
             State#state{tasks = Tasks#{Id => NewTask}}}
    end;
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

-spec handle_cast(term(), #state{}) -> {noreply, #state{}}.
handle_cast(_Request, State) ->
    {noreply, State}.

-spec handle_info(term(), #state{}) -> {noreply, #state{}}.
handle_info(_Info, State) ->
    {noreply, State}.

-spec terminate(term(), #state{}) -> ok.
terminate(_Reason, _State) ->
    ok.

-spec code_change(term(), #state{}, term()) -> {ok, #state{}}.
code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

%%====================================================================
%% Internal functions
%%====================================================================

expired(#mcp_task{created_at = CreatedAt, ttl_ms = TtlMs}) ->
    erlang:system_time(millisecond) >= CreatedAt + TtlMs.
