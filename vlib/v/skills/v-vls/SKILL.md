---
name: v-vls
description: Use VLS, the V language server, for hover, definition, references, completion, rename.
license: MIT
---

# VLS — the V Language Server

VLS is a separate binary (`vls`) that provides LSP features for V code. It runs
the compiler in persistent processes and maintains an incremental symbol index,
so completion, hover, definition, references, rename, and diagnostics are fast
and project-aware.

## When to use VLS vs V MCP

- **V MCP (`v mcp serve`)**: compiler facts without an editor — `v_check`, `v_format`,
  `v_symbols`, `v_references`, `v_rename_symbol`. Works without VLS; ideal for
  agents that edit code and need ground truth.
- **VLS**: IDE-grade features — ranking completion candidates, hover docs across
  modules, workspace symbols, refactor code actions, fast/slow diagnostics tiers.
  Use when the user is in an editor, or when you need ranked completion or
  refactor suggestions.

Prefer V MCP for "does it compile / what does this declare"; prefer VLS for
"what can I complete here / rename safely / which symbols match".

## Install and run

```sh
# Build from source (VLS repo)
cd /path/to/vls && v .

# Or update an existing install
v ls --update

# Run as a language server (stdio by default)
vls

# Single-file compile check (agent-friendly)
vls check path/to/file.v

# Hover at a position
vls hover path/to/file.v 10 5

# Go to definition at a position
vls definition path/to/file.v 10 5

# Find references at a position
vls references path/to/file.v 10 5

# List document symbols
vls symbols path/to/file.v

# Completion candidates at a position
vls completion path/to/file.v 10 5

# MCP mode (experimental): speaks MCP over stdio
vls --mcp

# Print MCP client config snippet
vls mcp install
```

MCP tools exposed:
- `vls_check`: compile-check a file, returns diagnostics.
- `vls_hover`: hover information at a position.
- `vls_definition`: go to definition at a position.
- `vls_references`: find references at a position.
- `vls_rename`: print a rename WorkspaceEdit (does not apply it).
- `vls_symbols`: list document symbols in a file.
- `vls_completion`: completion candidates at a position.

## V MCP delegation

When a `vls` executable is found (`VLS_PATH`, or else `vls` on PATH; a directory
named `vls` does not count), V MCP registers one extra read-only tool, `v_vls`.
Its `args` array mirrors the `vls` command line:

- `["check", FILE]` and `["symbols", FILE]`.
- `["hover"|"definition"|"references"|"completion", FILE, LINE, COL]`, with a
  zero-based LINE and COL.
- `["rename", FILE, LINE, COL, NEW_NAME]` returns a rename plan (WorkspaceEdit
  JSON). No file is modified; review the edits, then apply them with the
  editing tools.

FILE must be inside the workspace root. Successful calls return `vls` stdout
unchanged; a failing call reports stdout and stderr together.

VLS is usually launched by the editor (VS Code, etc.), not by hand. For agent
use, invoke `vls` over stdio with LSP framing, or use the editor's LSP client.

## Configuration

Project-level config lives in `vls.json` at the project root. Editor settings
override it; `VLS_DEFINES` (env) provides defines. Defines are salted into the
diagnostics fingerprint.

Key settings:
- `vls.inlayHints.variableTypes` / `.parameterNames` (default on)
- compiler path: `VLS_V_COMMAND`, else `v` on PATH

The maintenance CLI covers the rest: `vls doctor [directory]`, `vls init
[directory]`, `vls clear-cache` and `vls check-updates`, each accepting
`--json`; `vls doctor` reports the resolved compiler, config source, defines
and cache state.

V MCP passes its workspace compiler as `VLS_V_COMMAND` to every `vls`
subprocess unless `VLS_V_COMMAND` is already set, so a checkout launch
without a global `v` still analyzes with the right compiler.

## Performance and troubleshooting

- Set `VLS_PERF_LOG=1` to get per-request and per-diagnostics timing; for large
  projects, check it for compiler-dominated time.
- `v ls --install -p PATH` installs a local server. Use `v ls --check` to see its path.
- `v ls --update` downloads the latest VLS release. It compiles from source only
  when that release has no executable for this system; any other download failure
  is an error. Use `v ls --update --source` to clone and compile from source, which
  needs a working V compiler.

## Related skills

- **The language rules**: see [v-lang](../v-lang/SKILL.md).
- **The build loop**: see [v-workflow](../v-workflow/SKILL.md).
- **The V MCP server**: see [v-mcp](../v-mcp/SKILL.md) for compiler-level tools.
- **Tests**: see [v-testing](../v-testing/SKILL.md).