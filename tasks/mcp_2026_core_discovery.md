# Task: MCP 2026 Core Envelope and Discovery

Design: [mcp_2026_core_discovery.md](../designs/mcp_2026_core_discovery.md)

- [x] Add 2026 protocol constants, error codes, reserved metadata keys, and methods.
- [x] Parse and lift the modern request envelope without changing handler arguments.
- [x] Add modern request context to server dispatch.
- [x] Add `server/discover`.
- [x] Add complete/serverInfo result envelope at the wire boundary.
- [x] Reject malformed/modern-unsupported envelopes with protocol errors.
- [x] Keep 2025 initialize/session behavior compatible.
- [x] Add protocol-level and end-to-end regression tests.
