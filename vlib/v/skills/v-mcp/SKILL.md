---
name: v-mcp
description: Inspect, check, test, verify and edit V projects with the V MCP server.
license: MIT
---

# The V MCP server

`v mcp serve` speaks MCP over stdio, or over HTTP with `--http <addr>`. It is the V
compiler exposed as tools: it calls the parser and the formatter **in process**, so
it answers correctly about code that does not compile yet. `v_check` runs the
compiler itself, so its answer is the one a build would give.

```json
{
  "mcpServers": {
    "v": { "command": "v", "args": ["mcp", "serve"] }
  }
}
```

For just `v_check` and `v_stdlib_doc`, use `v mcp serve --compact`.

Resources are selected at startup: `--resource SPEC` (a URI glob, repeatable)
changes the published set, whose default is `v://version`, `v://help/*` and
`v://docs/language`, and `--docs SPEC` exposes workspace files under
`v://project/`. See `references/TOOLS.md` for the URIs and rules.

Use `skills/list` to discover the compiler's bundled skills. Read their files
through the resource URIs described in `references/TOOLS.md`.

## Resource Routing

- `references/TOOLS.md` - Read for the arguments of a specific tool, or when you
  need the tool that answers a particular question.
- `references/EDITING.md` - Read before changing anything through the server. It
  covers the guards and why each one exists.

## Quick Reference

| Question | Tool |
| --- | --- |
| What project is this? | `v_project_info` |
| What modules can I import? | `v_modules` |
| What files are here? | `v_files` |
| What does the repo look like in one call? | `v_repo_brief` |
| Which bundled skills are installed or stale? | `v_skills` |
| What does this file declare? | `v_symbols` |
| What is at the cursor? | `v_symbol_at` |
| Where is this used? | `v_references` |
| Where is a language rule documented? | `v_doc` with `query`, then `line` |
| What does this stdlib call take? | `v_stdlib_doc` |
| Does it compile? | `v_check` |
| Does it build and link? | `v_build` |
| Is it formatted? | `v_fmt_check` |
| What does vet say? | `v_vet` |
| Which tests can this break? | `v_affected` |
| Are its contracts provable? | `v_verify` |
| Do the tests pass? | `v_test_run` |
| What are this app's routes? | `v_veb_routes` |
| What is a struct's C-ABI layout? | `v_abi_layout` |
| How does a layout change across targets? | `v_abi_diff` |
| Rename a symbol | `v_rename_symbol` |
| Change a known range | `v_edit_replace` |
| Format a file | `v_format` |

## A working order

1. **`v_project_info` once per session.** It names the module, the compiler, the
   root every path is relative to, and whether this is the V checkout itself.
2. **`v_symbols`** to learn what a file declares. It carries the doc comments, so
   it usually answers "what is this file for" without reading the body.
3. **`v_check` after every change.** It is the only authoritative answer to "does
   it compile", and it returns records with file, line and column.
4. **`v_test_run`** for behaviour. `v_check` cannot catch a wrong result.
   Run **`v_affected`** first to narrow the suite to the tests a change can reach.
5. **`v_verify`** when the code carries `requires`/`ensures` contracts or
   arithmetic whose boundary matters. It proves obligations over every allowed
   input; `v_check` only type-checks them.

## Prefer asking over reading

The whole point of the server is that it knows more than a file read does. Reach
for it before guessing:

- a signature you are unsure of: `v_stdlib_doc`, not an invented one
- whether an edit is safe: `v_references`, then `v_rename_symbol`
- what a file contains: `v_symbols`, not a full read
- what broke: `v_check`, not a re-read

An invented stdlib signature costs a compile cycle at best. A hand-written rename
misses the comment that mentions the name and the call in a file you never opened.

## Editing is guarded by default

Three tools write. Two of them only report a plan unless told to write:

- `v_rename_symbol` defaults to `dry_run: true` and lists every position it would
  change.
- `v_format` defaults to `write: false` and reports `before` and `after`.

The third writes at once:

- `v_edit_replace` requires `expected_old` for a file that exists: you read the
  range and pass it back verbatim, and it refuses to write when that range no
  longer holds that text. It does not check the rest of the file, and an insert,
  with an empty `expected_old`, checks nothing.

Read the plan, then pass the flag that applies it. See `references/EDITING.md`.

`--read-only` does not register these three at all, so a session started that way
cannot write by accident.

## Before guessing, ask

- **A language rule**: the `v-lang` skill covers the parts agents get wrong, most
  of all `?T` versus `!T` and comptime code.
- **A build or module question**: the `v-workflow` skill, and `v_modules` for what
  is importable right now.
- **The code's shape**: `v_ast`, in the same JSON `v ast -p` prints.
- **A C-ABI layout**: `v_abi_layout`, then `v_abi_diff` to compare targets.

## ABI and read-only audit prompts

`v_abi_layout` computes deterministic struct sizes, alignments, field offsets and
`@[export]` functions from the flat AST for a target such as `linux-amd64` or
`generic-32`. `v_abi_diff` compares two targets and reports changed aggregates and
fields. Both are static source-level models, not cross-compiled binary checks.

`prompts/list` advertises three read-only checklists, which `prompts/get` returns
as step-by-step instructions with an optional `path` argument:
`audit_noalloc_safety`, `verify_c_abi_layout` and `check_freestanding_compat`.
They name existing tools and flags such as `v_check`, `-gc none` and
`-d freestanding`; they never edit files. See `references/TOOLS.md`.

## When the tools cannot answer

`v_check`, `v_run`, `v_test_run`, `v_doctor`, `v_verify`, `v_build`, `v_fmt_check`
and `v_vet` start the compiler. They are
slower than the in-process tools and unavailable when the compiler cannot be
started. A tool that could not start the compiler says so explicitly — it reports
`started: false` with an error rather than an exit code, so a sandbox that cannot
spawn processes is never mistaken for a failed check.

If you see that, the answer is about the environment, not about the code. Do not
start changing the code to satisfy a tool that never ran.

## Validation

The server is the checker. Do not finish a change without it:

```json
{"name": "v_check", "arguments": {"path": "src/main.v"}}
```

Then format what you touched with `v_format`, narrow with `v_affected`, and run
the tests with `v_test_run`. Use `v_verify` to check contract obligations.
See [v-workflow](../v-workflow/SKILL.md) for the equivalent shell
commands.

## Related Skills

- **The language rules**: see [v-lang](../v-lang/SKILL.md) for `?T` versus `!T`,
  sum types, `mut` and comptime code.
- **The build loop**: see [v-workflow](../v-workflow/SKILL.md) for `v.mod`,
  dependencies, flags and when `./v self` is required.
- **Tests**: see [v-testing](../v-testing/SKILL.md) for what to assert.
- **Proofs**: see [v-verify](../v-verify/SKILL.md) for contracts, solver setup
  and what `v_verify`'s exit codes mean.
- **Web apps**: see [v-veb](../v-veb/SKILL.md) for veb, and use `v_veb_routes` to
  read the routes of an app you have not opened.