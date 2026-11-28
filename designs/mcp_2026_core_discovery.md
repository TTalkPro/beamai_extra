# MCP 2026-07-28: Core Envelope and Discovery

## Goal

Upgrade `beamai_mcp` from the session/initialize protocol family to the
`2026-07-28` stateless core while retaining the ability to serve `2025-11-25`
clients during migration.

## Protocol Model

### Modern request envelope

Every modern request carries protocol identity in `_meta`:

```json
{
  "_meta": {
    "io.modelcontextprotocol/protocolVersion": "2026-07-28",
    "io.modelcontextprotocol/clientCapabilities": {},
    "io.modelcontextprotocol/clientInfo": {"name": "client", "version": "1"}
  }
}
```

`clientInfo` is a SHOULD, not a MUST. The envelope is parsed once and exposed
to handlers as request context; reserved keys are not passed to application
arguments.

### Discovery

`server/discover` must answer without initialize:

```json
{
  "resultType": "complete",
  "supportedVersions": ["2026-07-28"],
  "capabilities": {"tools": {}},
  "ttlMs": 0,
  "cacheScope": "private",
  "_meta": {
    "io.modelcontextprotocol/serverInfo": {
      "name": "beamai-mcp",
      "version": "1.0.0"
    }
  }
}
```

### Result envelope

Every modern result receives `resultType => <<"complete">>` at the wire
boundary and every modern response receives `serverInfo` metadata. Application
handlers continue to return domain results and do not manage envelope fields.

### Compatibility

Legacy requests continue through `initialize`. Modern requests are detected by
the protocol version envelope and bypass initialized-state checks. A malformed
modern envelope is invalid params. A recognized modern version outside the
server's supported set returns `-32022`.

## Acceptance

- Modern request works without initialize/session.
- Discovery advertises only supported versions.
- Legacy 2025 behavior remains green.
- Missing modern envelope is rejected before primitive dispatch.
- Modern responses always carry complete/serverInfo metadata.
