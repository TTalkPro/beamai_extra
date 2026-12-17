# BeamAI Framework Dependencies

English | [中文](DEPENDENCIES.md)

This document describes the runtime and application dependencies for the current beamai_extra release.

## Upstream BeamAI

Upstream applications are fetched with `git_subdir`. `rebar.config` declares `{tag, "v3.4.1"}`;
the committed `rebar.lock` is authoritative for builds. All three upstream applications currently resolve to:

```text
19d00bf165dc8158b63da3c5d52e447306be5bdb
```

BeamAI v3.4.0 adds explicit multimodal `content` to agent resume payloads and the optional
`beamai_filters:image_retention_filter` for controlling historical screenshot cost. `beamai_agui`
exposes this over AG-UI `resume[].payload.content` and tool-result modality capability metadata.

BeamAI v3.3.0 adds the built-in compaction memory provider
(`beamai_memory_provider_compaction`) and renames the read-only seed provider to
`beamai_memory_provider_seed` (the legacy `beamai_agent_seed_memory` name remains as a
deprecated alias).

Since v3.2.1, tool argument coercion parses numeric strings as exact decimals:
integer values do not pass through floating point or get truncated, and numbers
outside the safe range are rejected. Coercion and validation do not create atoms
from input. Note that this repository's MCP adapter approximates MCP JSON Schema
as a parameter DSL with fixed atom keys; remote property names and enum values
remain binaries. The original `input_schema` is still passed through and takes
precedence for lenient validation, while unsupported schema keywords are omitted.

Read-only verification:

```bash
escript scripts/check_dependency_lock.escript rebar.lock
```

When upgrading upstream, refresh `rebar.lock` and run compile, xref, Dialyzer, and tests for both the root project and examples.

## Runtime Dependencies

| Dependency | Version | Purpose |
|------------|---------|---------|
| [gun](https://github.com/ninenines/gun) | 2.7.0 | HTTP/SSE transport (HTTP/2) |
| [cowboy](https://github.com/ninenines/cowboy) | 2.12.0 | Optional HTTP server adapter |
| [uuid_erl](https://github.com/okeuday/uuid) | 2.0.6 | UUID generation |

Transitive dependencies are pinned by `rebar.lock`; they currently include cowlib, quickrand, and ranch.

## Test Dependencies and Plugins

| Dependency/plugin | Version | Purpose |
|-------------------|---------|---------|
| [meck](https://github.com/eproxus/meck) | 1.2.0 | Test mocks |
| rebar3_proper | 0.12.1 | Property testing |
| rebar3_ex_doc | 0.3.0 | Documentation generation |

Examples tests also use Meck 1.2.0.

## Upstream Applications

| Application | Responsibility |
|-------------|----------------|
| `beamai_core` | ChatClient, tools, filters, memory, Gun HTTP, protocol utilities |
| `beamai_llm` | LLM configuration, provider adapters, output parsers |
| `beamai_agent` | SimpleAgent, tool loop, interrupt/resume, SubAgents |

Dependency direction: `beamai_agent` and `beamai_llm` build and run on top of `beamai_core`.

## Local Applications

| Application | Required dependencies | Optional dependencies |
|-------------|-----------------------|-----------------------|
| `beamai_tools` | `beamai_core`, `beamai_llm` | — |
| `beamai_rag` | `beamai_core` | `beamai_llm` (provider embedding/rerank/generation) |
| `beamai_a2a` | `beamai_core`, `beamai_agent` | `cowboy` (Cowboy HTTP adapter) |
| `beamai_mcp` | `beamai_core` | `cowboy` (server HTTP), `gun` (HTTP/SSE transport) |
| `beamai_agui` | `beamai_core`, `beamai_agent` | `cowboy` (Cowboy HTTP adapter) |
| `beamai_privacy` | `beamai_core` | — (the masking kernel also works without beamai) |
| `beamai_sandbox` | — (kernel / stdlib only) | — |
| `beamai_policy` | `beamai_core` | `beamai_llm` (the summarizer calls a chat model) |

`optional_applications` marks optional runtime features. Include the optional application in a release when its modules are needed.
