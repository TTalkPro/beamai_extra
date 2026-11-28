# MCP 2026-07-28: subscriptions/listen

## Goal

Replace unsolicited list-change and resource-update notifications with one
opt-in server-to-client stream.

## Capability and Filter

Clients declare supported filters:

```json
{
  "toolsListChanged": true,
  "promptsListChanged": true,
  "resourcesListChanged": true,
  "resourceSubscriptions": true
}
```

Servers advertise only supported flags. `subscriptions/listen` params contain
the requested filter. The server replies once with:

```json
{
  "resultType": "complete",
  "subscriptionId": "..."
}
```

The HTTP response remains open and subsequent notifications are encoded as SSE
events on that response stream.

## Registry

`beamai_mcp_subscriptions` owns process-monitored subscribers. Publication APIs:

```erlang
beamai_mcp_subscriptions:publish_tool_changed(Pid).
beamai_mcp_subscriptions:publish_resource_updated(Pid, Uri).
```

The publisher filters subscribers by capability and by resource URI. A
subscriber process exit removes the subscription and closes its stream owner.

## Modern Era Rules

- No unsolicited change notification is written outside the listen stream.
- Request-scoped progress/log notifications still belong to the originating
  request and are not routed to `subscriptions/listen`.
- Resource subscriptions are expressed through the listen filter; the old
  `resources/subscribe` methods remain legacy-only.

## Acceptance

- Opening listen returns a subscription ID and keeps the stream open.
- A matching publication arrives as an SSE event.
- Non-matching filters receive nothing.
- Listener disconnect removes registration.
