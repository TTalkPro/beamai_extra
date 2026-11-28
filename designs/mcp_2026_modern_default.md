# MCP 2026-07-28: Modern-First Defaults

## Goal

Make the latest `2026-07-28` behavior the default for servers and clients that
do not express a protocol preference. Explicit `legacy` configuration remains a
supported migration path; `modern` stays explicit and unambiguous.

## Defaults

| Component | Current default | New default |
|---|---|---|
| Cowboy route | legacy | modern |
| Gun HTTP transport | legacy | modern |
| Client protocol state machine | legacy | modern |

All three components use the same mode choice at their configuration boundary.
The accepted values remain:

- `modern`: 2026 stateless behavior.
- `legacy`: 2025-11-25 initialize/session behavior.
- `auto`: existing transport-level explicit value; it is not the new default
  and retains its compatible transport behavior.

## Lifecycle Behavior

Modern clients connect with `server/discover` and never send
`initialize`, `notifications/initialized`, or `ping`. A modern client API
`ping/1` returns a structured local error without putting `ping` on the wire.

Modern HTTP routes continue to reject `DELETE` and `GET` because the stateless
era has no session or standalone request stream. `subscriptions/listen` remains
the only long-lived POST stream.

## Compatibility

Existing users can set `protocol_mode => legacy` at the route, transport, and
client configuration boundary. Their wire behavior must not change. Existing
tests that intentionally exercise legacy HTTP must now declare legacy mode.

## Acceptance

- An unconfigured HTTP route accepts a 2026 `server/discover` request.
- An unconfigured transport/client performs modern discovery.
- `legacy` remains reachable and preserves session semantics.
- A modern client `ping` never reaches the transport.
- Existing modern and legacy focused suites pass.
