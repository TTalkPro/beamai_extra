# Task: MCP 2026 Cacheable Results and Deterministic Lists

Design: [mcp_2026_cache_and_lists.md](../designs/mcp_2026_cache_and_lists.md)

- [x] Add cache policy configuration for discover/list/read results.
- [x] Attach required `ttlMs` and `cacheScope` to cacheable methods.
- [x] Sort list results by stable identifiers.
- [x] Use `-32602` for modern resource-not-found.
- [x] Preserve legacy resource error behavior.
- [x] Add wire-shape and ordering regression tests.
