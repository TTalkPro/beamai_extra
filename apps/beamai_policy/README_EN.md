# BeamAI Policy

English | [中文](README.md)

Upper-layer runtime policies for agents: context compaction, tool-output truncation, admission
control, approval policies, failure protection and dead-loop reminders.

This application ships **policies**, not a runtime: every module is either a `beamai_filter`
constructor (mounted in a ChatClient's `filters`) or a gen_server that the **host** starts and owns
(the admission ticket pool). There is no supervisor — same deal as `beamai_privacy`: whoever uses it
starts it.

Design background: [designs/clj_agent_borrow.md](../../designs/clj_agent_borrow.md) §6.

## Modules

| Module | Purpose | Entry points |
|---|---|---|
| **beamai_policy_compaction** | Summarizing compaction: micro-compact → summarize at a safe cut → drop oldest → resend on overflow | `filter/1` |
| **beamai_policy_tool_output** | Head/tail truncation of tool results, full-text spill, `read_tool_output` | `filter/1`, `read_tool/1,2` |
| **beamai_policy_admission** | Per-key permits, FIFO queue with timeout, rate-limit snapshots | `filter/1,2` + `start_link/1` |
| **beamai_policy_approval** | Declarative rules, per-session cache, approver chains, approver timeout, denial breaker | `filter/1`, `confirmation/1`, `approve_fun/1` |
| **beamai_policy_tool_guard** | Two ledgers: system errors trip a ban, reported failures remind every N calls, repeated same-arg failures stop the turn | `filter/0,1` |
| **beamai_policy_dead_loop** | Detects the same call pattern over a window and reminds the model | `filter/0,1` |
| **beamai_policy_tokens** | Approximate token estimation (code-point aware) | pure functions |
| **beamai_policy_loop** | Internals: argument canonicalization, call fingerprints, per-round bookkeeping | internal |
| **beamai_policy_kv** | Pluggable KV contract (`get/2`, `put/3`, `delete/2`) | contract |
| **beamai_policy_kv_ets** | Default KV: in-process ETS with LRU eviction | implementation |

## Getting started

```erlang
%% 1) Tool output truncation (full text goes to the KV, the model can read it back by id)
Store = beamai_policy_kv_ets:new(#{max => 200}),
ToolFilter = beamai_policy_tool_output:filter(#{max_tokens => 10000, store => Store}),

%% 2) Context compaction (a summarizer needs an LLM config)
Summarizer = beamai_policy_compaction:chat_model_summarizer(LlmConfig),
CompactFilter = beamai_policy_compaction:filter(#{
    budget => #{context_window => 128000},
    summarizer => Summarizer,
    store => Store
}),

%% 3) Admission control (the host starts and owns the pool)
{ok, Pool} = beamai_policy_admission:start_link(#{permits => 8}),
AdmissionFilter = beamai_policy_admission:filter(Pool, #{timeout => 30000}),

%% 4) Approval + failure guard + dead-loop reminder
ApprovalFilter = beamai_policy_approval:filter(#{
    policy => beamai_policy_approval:sensitive_policy(),
    cache => Store
}),
GuardFilter = beamai_policy_tool_guard:filter(),
DeadLoopFilter = beamai_policy_dead_loop:filter(),

%% 5) Mount them (ordering matters: pure computation outside, permit-holding closest to the model)
CC = beamai_chat_client:new(#{}, [
    CompactFilter, ApprovalFilter, GuardFilter, DeadLoopFilter, ToolFilter, AdmissionFilter
]),
CC1 = beamai_chat_client:add_tool(CC, beamai_policy_tool_output:read_tool(Store)).
```

## Context compaction (beamai_policy_compaction)

Long conversations hit the context window eventually. This filter escalates in four steps:

1. **Micro-compact** — older tool results are replaced with a placeholder, kept ones are truncated
   (no model call);
2. **Still too large → summarize** — the prefix is replaced by a summary at a **safe cut** (never
   between an assistant tool call and its result);
3. **No summarizer / nothing to summarize / summarizer failed → drop oldest** (whole safe segments);
4. **Provider reports context overflow** → the threshold is lowered to
   `min(normal threshold, sent size × overflow_recovery_ratio)` and the request is **resent once**;
   if nothing changes, the original error is raised.

**Relation to memory (no write-back by default)**: the memory backend stays the single source of truth
for the full history (AG-UI snapshots and audits read it). Compaction only changes the **view** sent to
the model; a per-conversation summary cache (`#{prefix_n, prefix_hash, summary_msg, head}`) keeps the
model from re-summarizing every turn (zero LLM calls when the prefix is unchanged). Attach
`write_back` for bounded storage:

```erlang
WB = beamai_policy_compaction:store_write_back(MemoryStoreHandle),
F2 = beamai_policy_compaction:filter(#{summarizer => S, write_back => WB}).
```

⚠ Do not combine it with a sliding window (`memory => {window, N}`): the moving window breaks the
summary cache.

## Tool output truncation (beamai_policy_tool_output)

One `cat` of a large file puts tens of KB into the history, and **every later turn** pays for it.
This filter keeps the head and the tail (error messages usually live in the tail) and truncates the
middle, marking it with `…N chars truncated…`. The result plus the marker stays within budget, so
truncating again is a no-op (idempotent). Counting is by Unicode code point, so multi-byte characters
are never cut in half.

```erlang
Short  = beamai_policy_tool_output:truncate_middle(Long, 2000),
Short2 = beamai_policy_tool_output:truncate_middle_tokens(Long, 500),
Short3 = beamai_policy_tool_output:truncate_middle_bytes(Long, 4096),
Text   = beamai_policy_tool_output:format_truncated(Long, #{max_chars => 2000}).
```

With `store` the full text is kept (its id is appended to the result) and the model can read it back
in chunks with the `read_tool_output` tool (`id` / `offset` / `limit`).

**Relation to beamai's own `max_result_bytes`**: beamai's tool declaration may carry
`max_result_bytes`; exceeding it fails deep in the tool chain and the model only learns "too large".
This filter **takes over** that limit by default (`take_over_max_result_bytes => true`): the limit is
removed before the call and the result is truncated to whichever of the filter budget and the tool
byte limit is tighter. Set `false` to keep beamai's original semantics.

## Admission control (beamai_policy_admission)

- **Pools per key**: `permits` tickets per key (8 by default), the key is usually
  `<<"provider/model">>`;
- **The queue can time out**: without a ticket you queue up (FIFO); on timeout →
  `{error, timeout}` (the filter raises `{admission_timeout, Key}`);
- **Ticket hand-off**: returning a ticket hands it straight to the head of the queue (no barging);
- **A dead ticket holder returns its ticket automatically** (the pool monitors holders and waiters).

```erlang
{ok, Pool} = beamai_policy_admission:start_link(#{permits => 4}),
F = beamai_policy_admission:filter(Pool, #{timeout => 30000}),
{ok, Permit} = beamai_policy_admission:acquire(Pool, <<"anthropic/claude">>, 5000),
ok = beamai_policy_admission:release(Pool, Permit),
R = beamai_policy_admission:with_permit(Pool, <<"k">>, infinity, fun() -> work end),
Snap = beamai_policy_admission:rate_limit(Pool, <<"anthropic/claude">>),
#{requests_remaining := 99} =
    beamai_policy_admission:parse_rate_limit(#{<<"remaining-requests">> => <<"99">>}).
```

⚠ beamai retries inside the provider (below the filter stack), so one logical call — retries and
backoff included — holds one ticket.

## Approval policies (beamai_policy_approval)

A decision is `#{decision := allow | prompt | forbid, reason => binary(), allow_session => boolean()}`;
several decisions collapse to the strictest one (forbid > prompt > allow). A policy is
`fun(Req) -> Decision'`, with `Req = #{name, args, sensitive, hints, spec, context}` (hints come from
the tool's MCP annotations).

| Entry point | Consumer | Scenario |
|---|---|---|
| `filter/1` | ChatClient filters (tool chain) | Synchronous approval (CLI / approval service / model review) |
| `confirmation/1` | beamai_agent's `confirmation` option | HITL: pause and wait for a human |
| `approve_fun/1` | `beamai_filters:approval_filter/1` | Legacy interface compatibility |

Rules match a tool-name glob plus argument predicates (`equals` / `in` / `regex` / `exists` /
`prefix`); **multiple matches collapse to the strictest**. No match → `fallback` (by default
`sensitive_policy/1`). Rules are self-checked with their own examples at construction time;
invalid rules raise `error({invalid_rule, Why, Rule})`.

**Session cache**: when the approver answers `remember => session`, the decision is remembered and the
same session does not ask again for the same approval key (tool name + canonicalized arguments).
**Denial breaker**: `max_consecutive` (3) consecutive denials, or `max_recent` (10) denials within
`window` (50), trip the breaker once — the step is re-judged `final` and the turn stops
(`metadata.stopped_by => denial_breaker`).

## Failure guard and dead-loop reminders

```erlang
%% Tool guard: system errors count towards a ban, reported failures remind every 5th call,
%% the same failing argument reminds on the 3rd try and stops the turn on the 4th
Guard = beamai_policy_tool_guard:filter(#{repeat_limit => 3, disable_threshold => 3}),

%% Dead loop: window of 6 rounds, look at the last 4 rounds, at most 2 distinct rounds count as spinning
Dead = beamai_policy_dead_loop:filter(#{window => 6, recent => 4, distinct => 2}).
```

Structural constraints (beamai's filter model): a tool filter's returned context is discarded and
there is no clj-style `:loop/stop`, so counters are recorded in `around_step` (from the new entries of
`tool_calls_made`) in the filter's private state (across a turn, across a pause) and `around_tool`
only reads them; stopping a turn means turning the step's `continue` into `final` with an explanation;
reminders are injected in `around_chat` and **do not enter memory**.

## Known limitations

- beamai retries below the filter chain, so a call holds its admission permit during retries and
  backoff;
- the tool guard's reminder replaces the tool result sent to the model — memory still holds the
  original error;
- agent results carry no response metadata, so hosts can only tell "the turn was stopped" from a
  normal answer via `on_stop`.

## Dependencies

- beamai_core (filter contract / context / tools)
- beamai_llm (the summarizer calls a chat model; optional — not needed without a summarizer)

## License

Apache-2.0
