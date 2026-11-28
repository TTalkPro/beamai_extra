# MCP 2026-07-28: Extensions, Tasks, and Skills

## Goal

Introduce a minimal extension negotiation point and define the implementation
path for official Tasks and Skills extensions.

## Capability Negotiation

Capabilities records gain an extension map:

```erlang
#mcp_server_capabilities{
    extensions = #{
        <<"io.modelcontextprotocol/tasks">> => #{},
        <<"io.modelcontextprotocol/skills">> => #{}}
}
```

Modern clients advertise extensions in the request envelope; servers advertise
them in discovery. A request using an extension method without both sides
declaring it returns `-32021`.

## Tasks Extension

Tasks are not part of the core result model. A tool handler may return:

```erlang
{task, TaskId, InitialStatus, PollMs, TtlMs}
```

The server creates a durable process-local task and returns `resultType =>
task`. Supported methods are `tasks/get`, `tasks/update`, and `tasks/cancel`.
The extension keeps task state behind one behaviour so an ETS or persistent
backend can replace the default in-memory implementation.

## Skills Extension

Skills are read-only resources rooted at `skill://`. A catalog is loaded from
one configured directory:

```erlang
#{skills_dir => <<"./skills">>, skills_page_size => 100}
```

The extension serves `skills/list` and verifies every `resources/read` against
the published SHA-256 digest and size. Skills must contain `SKILL.md`; symlink
and hidden files are rejected.

## Non-Goals

MCP Apps, Events, Server Card, and third-party extensions are outside this
upgrade. The generic capability map is enough to negotiate them externally.

## Acceptance

- Undeclared extension methods return `-32021`.
- Task tool calls return a pollable task handle.
- Task status, update, and cancel transitions are observable.
- Skills list and read round-trip with digest verification.
