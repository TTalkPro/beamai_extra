# MCP 2026-07-28: Multi Round-Trip Requests

## Goal

Replace server-to-client JSON-RPC requests in the modern era with an in-band
`input_required` result and retry of the original request.

## Handler Contract

Existing tool handlers keep the one-argument contract. A handler may opt into
MRTR by accepting a second context argument:

```erlang
fun(Args, Ctx) ->
    case needs_more_input(Args) of
        true ->
            {input_required,
                #{<<"approval">> => #{type => <<"elicitation">>}},
                RequestState};
        false ->
            {ok, Result}
    end
end.
```

`Ctx` contains lifted protocol fields only:

```erlang
#{client_info => ..., client_capabilities => ..., request_state => ...}
```

## Wire Result

```json
{
  "resultType": "input_required",
  "inputRequests": {"approval": {"type": "elicitation"}},
  "requestState": "opaque-signed-state"
}
```

The client retries the original method with the same method and parameters plus
`inputResponses` and the exact `requestState`. Request IDs are fresh.

## State Safety

`requestState` is untrusted client input. The server signs JSON state with an
HMAC key, binds an expiry, and verifies it before handler invocation. The
default configuration intentionally has no key and therefore refuses MRTR
stateful handlers rather than silently using insecure state.

## Client Driver

`beamai_mcp_client` accepts `input_required_handler`. The callback receives
`inputRequests` and returns `{ok, InputResponses}` or `{error, Reason}`. The
default driver declines all requests. Retry is bounded by `max_input_rounds`
(default 8).

## Acceptance

- A two-round tool call completes with fresh request IDs.
- `requestState` round-trips byte-for-byte.
- Tampered or expired state fails with invalid params.
- Declined input surfaces a structured final result instead of retrying forever.
