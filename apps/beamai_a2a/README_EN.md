# beamai_a2a — A2A 1.0

English | [中文](README.md)

An Erlang implementation of the [Agent2Agent (A2A) protocol](https://a2a-protocol.org/latest/specification/)
**1.0**: server and client, with the JSON-RPC 2.0 and HTTP+JSON (REST) bindings.

## Features

- 1.0 data model: Task / Message / Part (text, raw, url, data) / Artifact,
  `TASK_STATE_*` and `ROLE_*` enums, ISO 8601 timestamps
- All 11 operations: `SendMessage`, `SendStreamingMessage`, `GetTask`, `ListTasks`,
  `CancelTask`, `SubscribeToTask`, push-config create/get/list/delete, `GetExtendedAgentCard`
- Blocking and non-blocking (`returnImmediately`) sends, SSE streaming and re-subscription
- Task state machine with interrupted states (`INPUT_REQUIRED` / `AUTH_REQUIRED`) and multi-turn continuation
- Push notifications: multiple configs per task, StreamResponse payloads, auth header + token,
  retries, SSRF guard
- Agent card: `/.well-known/agent-card.json`, `supportedInterfaces`, extended card, ETag / 304,
  JWS signatures (JCS canonicalization; ES256 / RS256 / EdDSA)
- `A2A-Version` negotiation, `A2A-Extensions` and required extensions, multi-tenant `tenant`
- Caller isolation: tasks are scoped to the authenticated principal + tenant
- Pluggable storage (`beamai_a2a_store`) for tasks and push configs; in-memory by default
- Executors may answer with a single Message (no task) or run a full task
- Error codes -32001…-32009 with `google.rpc.ErrorInfo`; REST errors use `google.rpc.Status`
- API key auth and rate limiting (`beamai_a2a_auth` / `beamai_a2a_rate_limit`)

1.0 only (a missing `A2A-Version` header means 1.0). Not included: gRPC binding, 0.3 wire compatibility.

## Server

```erlang
{ok, _} = beamai_a2a_server:start_link(#{
    name => echo_agent,
    card => #{
        name => <<"Echo">>,
        description => <<"Echoes your message">>,
        interfaces => [
            #{url => <<"https://agent.example.com/a2a">>, binding => jsonrpc},
            #{url => <<"https://agent.example.com/a2a/rest">>, binding => http_json}
        ]
    },
    executor => fun(#{message := Msg}) ->
        {ok, <<"echo: ", (beamai_a2a_convert:message_text(Msg))/binary>>}
    end
}),
Routes = beamai_a2a_cowboy_handler:routes(echo_agent, #{}),
%% GET /.well-known/agent-card.json, POST /a2a (JSON-RPC), /a2a/rest/... (HTTP+JSON)
Dispatch = cowboy_router:compile([{'_', Routes}]),
{ok, _} = cowboy:start_clear(a2a, [{port, 8080}], #{env => #{dispatch => Dispatch}}).
```

Without Cowboy, use the framework-neutral `beamai_a2a_http_handler:handle/2`, or call the
operation layer in-process with `beamai_a2a_handler:call/3`.

Server options: `card`, `extended_card`, `executor`, `agent_config`, `streaming`,
`push_notifications`, `store` (default `{beamai_a2a_store_memory, #{}}`),
`supported_versions` (default `[<<"1.0">>]`), `blocking_timeout` (60 s),
`task_retention` (60 s in memory after a terminal state; the record stays in the store),
`task_idle_timeout` (5 min for interrupted tasks nobody watches), `max_push_configs` (10),
`allow_private_webhooks` (`false`).

### Executors

`executor` is `fun(Ctx) -> Result` or `{Module, Arg}` (`Module:execute(Ctx, Arg)`).
`Ctx` carries `task` (the task pid, usable with `beamai_a2a_task:working/2`,
`add_artifact/2`, `append_artifact/4`, `complete/2`, …), `task_id`, `context_id`, `message`,
`history`, `extensions`, `tenant`, `owner`, `metadata`, `accepted_output_modes`.

| Result | Effect |
|---|---|
| `{ok, Content}` | Content becomes an artifact; task `COMPLETED` |
| `{message, Content}` | reply with a single Message; no task is kept (see below) |
| `{input_required, Q}` / `{auth_required, X}` | interrupted state with a status message |
| `{rejected, R}` / `{error, R}` | `REJECTED` / `FAILED` |
| `ok` | the executor manages the state itself |

Executors run in their own process: a crash fails the task; `CancelTask` kills it.

### The default executor's HITL: pauses go to a pause_store, the same task resumes

The default executor builds a fresh agent per message and runs `beamai_agent:run/2`; it keeps
no state. When the agent pauses (`interrupt_tools`, an `on_tool_call` interrupt, tool
confirmation via `requires_confirmation` / `confirmation`, or `on_env_error => pause`) the
pause snapshot is written to a `pause_store` under the key `a2a-task:<taskId>` (see
`beamai_a2a_pause`), the task becomes `INPUT_REQUIRED` and the status message lists the
pending calls. When the client replies with the same taskId (approve / reject, or a data Part
decision) the executor claims the snapshot and resumes — with a brand-new agent, so a
persistent store (`beamai_pause_store_dets`) keeps working across process or node restarts.

The pause_store is taken from: the executor option `pause_store`, then `agent_config`'s
`pause_store`, then the in-process ETS store started by the `beamai_a2a` application
(`beamai_a2a_pause_store`).

```erlang
%% Resuming across restarts (the DETS store process is started by the host's supervision tree)
{ok, _} = beamai_pause_store_dets:start_link(my_a2a_pauses, #{file => "pauses.dets"}),
Exec = beamai_a2a_executor:default_executor(
         AgentConfig, #{pause_store => beamai_pause_store_dets:handle(my_a2a_pauses)}),
{ok, _} = beamai_a2a_server:start_link(#{card => Card, executor => Exec}).
```

**Decisions in the reply** (`beamai_a2a_pause:decision/1`):

| Reply | Decision |
|---|---|
| data Part `{"approve": true \| false}` | approve / reject |
| data Part `{"decision": "approve" \| "reject" \| "reply"}` | the same action |
| data Part with `"reason"` / `"args"` / `"reply"` | rejection reason / new arguments on approve / reply text |
| data Part `{"decisions": {"<toolCallId>": true \| false \| {...}}}` | per-call decisions for a confirmation pause |
| text approve / approved / yes / y / ok / 同意 / 批准 / 可以 | approve |
| any other text | reject; when it is not a keyword like reject / no, the whole text is the reason |

How the three pause kinds land: **approval** — approve runs the interrupted tool (`args`
replaces its arguments), reject hands "rejected" to the model, `reply` makes the reply the tool
result; **confirmation** (the whole batch stopped) each pending call takes its own entry from
`decisions`, falling back to the overall decision, then goes through `beamai_agent:confirm/2`;
**environment** (`on_env_error => pause`) — approve re-runs the failed call, anything else
hands the original error to the model.

With `pause_store => none`, with no store at all (the application did not start one), or
without a taskId in the Ctx, the old stateless behaviour applies: the interrupt returns
`{error, {agent_interrupted, InterruptType}}` and the task becomes `FAILED` — it does **not**
pretend to be `INPUT_REQUIRED`, because a pause that cannot be resumed should not send the
client into a reply loop.

For a fully custom agent lifecycle, write a custom executor: give the agent a `pause_store`
and a `conversation_id` (e.g. the `context_id`), return `{input_required, Q}` on interrupt and
resume on the next message with `beamai_agent:resume/3` (`beamai_agent:confirm/3` for
confirmation pauses).

**Message-only replies.** For blocking and streaming sends a new task starts *provisional*:
not registered, not stored, no events. The first externally visible action (a status with a
message, an interrupted or terminal state, an artifact, a blocking timeout) commits it. If the
executor returns `{message, M}` before that, the client receives `{"message": M}` and nothing
is stored. With `returnImmediately`, a push config in the request, or when continuing an
existing task, the task is committed from the start and `{message, M}` completes it.

### Storage

Tasks and push configs go through the `beamai_a2a_store` behaviour (`init/1`, `put_task/2`,
`get_task/2`, `list_tasks/2`, `delete_task/2`, and four push-config callbacks). Task processes
write through on every change; idle or finished processes retire and are rebuilt from the
record when needed. A record stuck in SUBMITTED / WORKING without a process (e.g. after a
restart) is marked FAILED on rebuild. `beamai_a2a_store_memory` accepts `ttl` and `max_tasks`.
See [designs/a2a_v1_store_message.md](../../designs/a2a_v1_store_message.md).

### Card signing

```erlang
card => #{..., sign => #{key => PrivateKeyPem, kid => <<"2026-12">>}}
ok = beamai_a2a_card_sign:verify(Card, #{<<"2026-12">> => PublicKeyPem}).
```

## Client

```erlang
{ok, C} = beamai_a2a_client:connect(<<"https://agent.example.com">>, #{api_key => <<"sk-...">>}),
{ok, #{<<"task">> := T}} = beamai_a2a_client:send_message(C, beamai_a2a_client:text_message(<<"hi">>)),
{ok, #{<<"task">> := Final}} =
    beamai_a2a_client:send_streaming_message(C, Msg, fun(Ev) -> io:format("~p~n", [Ev]) end),
beamai_a2a_client:get_task(C, Id, #{history_length => 10}),
beamai_a2a_client:list_tasks(C, #{context_id => Ctx, page_size => 20}),
beamai_a2a_client:cancel_task(C, Id),
beamai_a2a_client:subscribe_to_task(C, Id, Callback),
beamai_a2a_client:create_push_config(C, Id, #{<<"url">> => Hook}),
beamai_a2a_client:get_extended_agent_card(C).
```

Explicit endpoint: `beamai_a2a_client:new(<<"https://host/a2a/rest">>, #{binding => http_json})`.
Errors are `{error, {a2a_error, Type, Message, Metadata}}` or `{error, {transport, Reason}}`.

See [designs/a2a_v1.md](../../designs/a2a_v1.md) for the design and the migration table in the
Chinese README for changes from the previous (pre-0.3) implementation.
