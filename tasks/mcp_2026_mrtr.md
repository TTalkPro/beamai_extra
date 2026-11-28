# Task: MCP 2026 Multi Round-Trip Requests

Design: [mcp_2026_mrtr.md](../designs/mcp_2026_mrtr.md)

- [x] Add signed request-state codec with TTL verification.
- [x] Lift `inputResponses`/`requestState` before handler dispatch.
- [x] Support optional handler context arity and `input_required` returns.
- [x] Encode `resultType => input_required`.
- [x] Add bounded client auto-fulfilment and retry.
- [x] Decline input by default and stop after the configured round limit.
- [x] Reject tampered/expired state before handlers run.
- [x] Add server, client, and end-to-end MRTR regression tests.
