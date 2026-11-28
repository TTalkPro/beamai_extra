# Task: MCP 2026 Stateless Streamable HTTP

Design: [mcp_2026_stateless_http.md](../designs/mcp_2026_stateless_http.md)

- [x] Add modern Streamable HTTP route mode without changing legacy defaults.
- [x] Enforce required modern headers and body/header agreement.
- [x] Return `-32020` for header mismatch and missing required headers.
- [x] Ensure modern POST has no session registry dependency.
- [x] Return 202 for modern notifications.
- [x] Keep GET/DELETE unavailable on the modern route.
- [x] Preserve legacy session Streamable HTTP tests.
- [x] Add Cowboy end-to-end tests for discovery, tools, and notifications.
