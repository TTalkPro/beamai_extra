# MCP 2026-07-28: Stateless Streamable HTTP

## Goal

Implement the stateless Streamable HTTP binding without removing the existing
legacy adapter during migration.

## HTTP Contract

### Requests

- `POST /mcp` is the modern request endpoint.
- `MCP-Protocol-Version`, `Mcp-Method`, and `Mcp-Name` are required on modern
  request POSTs.
- `Mcp-Name` mirrors `params.name`, `params.uri`, or `params.taskId` according
  to the method.
- Headers and body must agree; disagreement is HTTP 400 with JSON-RPC
  `-32020 HeaderMismatch`.
- Notification posts have no response body and return `202`.

### Removed legacy surfaces

Modern HTTP has no `Mcp-Session-Id`, no GET endpoint, no DELETE session
termination, and no `Last-Event-ID` resumability. Existing legacy routes remain
separate and unchanged.

### Response

JSON and SSE response selection remains `Accept`-driven. A normal modern
request returns a single JSON-RPC response or a single-event SSE response. The
`subscriptions/listen` method is the only long-lived modern stream and is
specified separately.

## Module Boundary

`beamai_mcp_handler` validates modern headers and exposes a framework-neutral
entry point. `beamai_mcp_cowboy_handler` routes:

```text
legacy: initialize/session Streamable HTTP
modern: stateless POST /mcp, no per-session process registry
```

The default route preserves legacy behavior. Modern mode is explicit through
`protocol_mode => modern | auto | legacy`.

## Acceptance

- Modern POST requires no session.
- Standard header mismatches return `-32020`.
- Session headers are ignored by the modern path.
- Legacy session round trip continues to pass.
- A modern JSON response contains HTTP 200 and a valid JSON-RPC result.
