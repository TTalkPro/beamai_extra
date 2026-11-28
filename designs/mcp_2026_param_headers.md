# MCP 2026-07-28: SEP-2243 `Mcp-Param-*` Headers

## Goal

Support tool arguments that are transported as HTTP headers while the same
value remains in the JSON-RPC body. This is SEP-2243: schema annotations under
`x-mcp-header` select primitive properties to be copied into `Mcp-Param-*`.

## Schema Contract

An annotation is valid only on a primitive property reachable through a chain
of `properties`. The declared schema type must be `string`, `integer`, or
`boolean`; `number`, objects, arrays, and combinators are invalid. Header names
must be non-empty RFC 9110 tokens and unique case-insensitively.

Example:

```json
{
  "type": "object",
  "properties": {
    "tenant": {
      "type": "string",
      "x-mcp-header": "Tenant"
    }
  }
}
```

## Codec Rules

- Header prefix: `Mcp-Param-`.
- Strings pass through when they are safe ASCII HTTP field values.
- An empty, non-ASCII, leading/trailing whitespace, or ambiguous value is
  encoded as `=?base64?<canonical-base64>?=`.
- Integers and booleans are converted to lowercase decimal / `true` / `false`.
- Null and absent values emit no header.
- HTTP header lookup is case-insensitive.

## Server Validation

For `tools/call`, after standard modern headers pass and before a request server
is started, the handler resolves the configured tool and validates its schema.
For each declared primitive argument:

1. absent/null body argument -> no header expected;
2. present body argument -> matching decoded header required;
3. unequal values -> mismatch;
4. malformed base64 sentinel -> invalid encoding.

Failures are HTTP `400` with JSON-RPC code `-32020` (`HeaderMismatch`). Error
data identifies the header and failure kind. Requests with a valid declaration
but no annotated values are unaffected.

The Erlang codec is a reusable pure module so a custom transport can build
headers and the Cowboy adapter uses the same validator.

## Acceptance

- Schema scan accepts nested primitive declarations and rejects invalid types,
  names, duplicates, and unreachable annotations.
- Codec handles plain and base64 values and emits no null header.
- Valid plain and base64 tool calls dispatch successfully.
- Missing, mismatched, and malformed headers return `-32020`.
- Tools without annotations remain compatible.
