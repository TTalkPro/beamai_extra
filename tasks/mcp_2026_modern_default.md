# Task: MCP 2026 Modern-First Defaults

Design: [mcp_2026_modern_default.md](../designs/mcp_2026_modern_default.md)

- [x] Add a shared modern-mode choice at Cowboy, HTTP transport, and client
  configuration boundaries.
- [x] Default Cowboy and Gun transport to modern behavior.
- [x] Default client protocol state machine to modern discovery.
- [x] Prevent modern client `ping` from emitting a wire request.
- [x] Update legacy HTTP tests to explicitly opt into legacy mode.
- [x] Add modern-first route, transport, client, and ping regression tests.
- [x] Run focused modern and legacy MCP suites.
