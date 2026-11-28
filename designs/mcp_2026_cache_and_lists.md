# MCP 2026-07-28: Cacheable Results and Deterministic Lists

## Goal

Make list/read responses cacheable and stable enough for prompt-cache friendly
clients.

## Cacheable Results

The following modern results implement the cacheable envelope:

- `server/discover`
- `tools/list`
- `prompts/list`
- `resources/list`
- `resources/templates/list`
- `resources/read`

Required fields:

```json
{"ttlMs": 0, "cacheScope": "private"}
```

`ttlMs => 0` and `cacheScope => private` are the safe defaults. Server config
may override them per family. Public cache scope is opt-in.

## Deterministic Lists

List results are ordered by identifier byte order, not by Erlang map iteration
order. Repeated registrations and restarts therefore produce stable output.

## Error Renumbering

Modern resource-not-found uses JSON-RPC invalid params:

```text
resources/read -> -32602
```

The old `-32002` value remains only on the legacy path. Modern reserved errors
are:

```text
HeaderMismatch                  -32020
MissingClientCapability          -32021
UnsupportedProtocolVersion       -32022
```

## Acceptance

- Required cache fields appear exactly on the listed methods.
- Default policy is conservative.
- Tool/resource/prompt lists are deterministic.
- Modern resource-not-found uses `-32602`.
