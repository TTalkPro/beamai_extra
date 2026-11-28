# MCP 2026-07-28: Request Runtime Metadata

## Goal

Expose the remaining request-scoped modern runtime metadata that belongs to a
request rather than a session: `_meta.io.modelcontextprotocol/logLevel`.
Also make subscription stream cleanup explicit when a Cowboy loop ends.

## Request Log Filter

Modern requests may carry:

```json
{
  "_meta": {
    "io.modelcontextprotocol/protocolVersion": "2026-07-28",
    "io.modelcontextprotocol/logLevel": "warning"
  }
}
```

The level is request-scoped and must not be stored on a session. Valid values
are the MCP levels `debug`, `info`, `notice`, `warning`, `error`, `critical`,
`alert`, and `emergency`.

Semantics follow the latest SDK:

- present and valid: only events at that severity or above may be emitted;
- absent: opt-out; the request must not emit `notifications/message`;
- invalid: request fails with JSON-RPC invalid params.

The parsed choice is part of the modern request context. Tool/MRTR contexts
receive a `log_filter` field as `opt_out` or `{opt_in, Level}`. A shared helper
compares emitted severity against the filter. Existing application tools can
consult it without a session.

## Subscription Cleanup

The subscriptions registry already monitors owner processes. The Cowboy
modern-subscription loop additionally unsubscribes deterministically in its
terminate callback. Cleanup is idempotent, so process-monitor cleanup and HTTP
teardown can race safely.

## Acceptance

- Valid modern log levels are retained in request context.
- Absent or malformed modern log metadata follows opt-out/invalid semantics.
- Legacy requests never gain a modern request log filter.
- Tool context exposes the request-scoped filter.
- An ended subscription loop removes its registry entry.
