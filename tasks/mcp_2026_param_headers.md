# Task: MCP 2026 SEP-2243 Parameter Headers

Design: [mcp_2026_param_headers.md](../designs/mcp_2026_param_headers.md)

- [x] Add a reusable `Mcp-Param-*` schema scanner and value codec.
- [x] Build request headers from annotated primitive arguments.
- [x] Validate `tools/call` parameter headers before modern dispatch.
- [x] Return HTTP 400 / JSON-RPC -32020 for missing, mismatched, and invalid
  encoded headers.
- [x] Add scanner, codec, transport, and Cowboy integration regression tests.
