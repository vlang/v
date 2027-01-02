---
name: v-workflow
description: Build, check, test, verify, debug and profile V programs with the compiler CLI.
license: MIT
---

# The V build loop

V's compiler is fast and its checker is the authority. A V change is not finished
until the checker, the formatter and the tests have all said so.

## Resource Routing

- `references/FLAGS.md` - Read when a flag is ignored or has to be moved, or when
  choosing between `-prod`, `-g`, `-cflags` and `-ldflags`.
- `references/V-MOD.md` - Read when a dependency will not resolve, when
  deciding between `v install`, `v link` and `v unlink`, or when `v.mod.lock` is
  involved.
- `references/COMPILER-WORKFLOW.md` - Read only when the change is inside the V
  compiler's own tree, where the rules above are not enough.

## Flags go before the subcommand

This is the first thing that goes wrong. Every compiler option comes **before**
the command; anything after it is passed to the command, not the compiler.

```bash
v -prod run main.v      # correct: -prod is a compiler option
v run main.v -prod      # wrong: main.v receives -prod as an argument
```

CI uses `VFLAGS` to pin a C compiler for builds.

```bash
export VFLAGS='-cc gcc'
```

## The loop

Run these in order. Each one is cheaper than the one after it.

```bash
v -check path/to/file.v        # type-check only, no binary produced
v fmt -verify path/to/file.v   # would the formatter change it?
v -stats test path/to/file_test.v
v vet -W path/to/file.v        # suspicious constructs, failures as errors
v verify path/to/file.v       # prove contracts and arithmetic (needs a solver)
```

Use the same formatting commands for LF and CRLF files. Checks ignore that line-ending
difference, and `v fmt -w` preserves consistent CRLF line endings. The regression in
`../fmt_line_endings_test.v` exercises both check and write modes.

For **library** code rather than a `main` module, `-check` needs `-shared`, or it
fails with *"project must include a `main` module or be a shared library"*:

```bash
v -check -shared vlib/v/skills/
```

For stdin, `v fmt -verify` exits 1 and `v fmt -c` exits 2 when formatting would change the input.
`v fmt -l` lists stdin when it needs formatting and exits successfully.

**Validation**: `v fmt -verify` and `v -check` are the two that gate everything
else. Run them on every file you touched before reporting the change done. A
green test run does not imply a formatted file, and a formatted file does not
imply it compiles.

`v verify` is the static prover for `requires`/`ensures` contracts, assertions
and scalar arithmetic safety. It needs Z3 or cvc5 installed, so it is not part of
every loop; run it when the change touches a contract or an arithmetic boundary.
Exit 3 means partial coverage, so read the skip list rather than treating a
non-zero code as a plain failure. See [v-verify](../v-verify/SKILL.md).

## Quick Reference

| Question | Command |
| --- | --- |
| Does it type-check? | `v -check file.v` |
| Is it formatted? | `v fmt -verify file.v` |
| Format it | `v fmt -w file.v` |
| Does it pass? | `v -stats test dir/` |
| Are the contracts proved? | `v verify file.v` |
| Only some tests | `VTEST_ONLY='pattern' v test file_test.v` |
| Only affected tests | `v test --changed[=base] dir/` |
| Affected by explicit path | `v test --changed-path src/lib.v dir/` |
| Preview selected tests | `v test --dry-run dir/` |
| Batch cone computation | `v test --fast-cones --changed dir/` |
| Reuse passed tests | `v test --cache[=dir] dir/` |
| Only changed, cached | `v test --changed --cache dir/` |
| Re-run cached tests | `v test --cache-refresh dir/` |
| Does the V repo pass its fmt and vet gate? | `v -silent test-cleancode` |
| Anything suspicious? | `v vet -W file.v` |
| What does this symbol resolve to? | `v where Symbol` |
| Does this still work? | `v doctor` |
| Add a dependency | declare it in `v.mod`, then `v install` |
| Is the lockfile current? | `v install --locked` |

## Errors worth reading properly

V's diagnostics carry a file, a line and a column, and the column is usually
exact:

```
main.v:12:5: error: unknown function: nope
   12 |     nope()
      |     ~~~~
```

The caret span is the whole expression. Read the message first, then look at the
span — the span is frequently wider than you expect, because it covers the call
rather than the name.

Do not fix a V error by reading the file again. Fix it from the span.

When the only C compiler errors are missing headers with the suffix `.h`, `.hh`, `.hpp` or
`.hxx`, V prints a dependency hint.
Install the corresponding development files or correct the C compiler's include path.
The build still fails. `missing_c_header_test.v` exercises this diagnostic.

## The V compiler's own tree

The rules change when the change is inside the compiler itself. A compiler change
means a rebuild before anything else, or you test a stale binary:

```bash
./v -g -keepc -o ./vnew cmd/v # build ./vnew from the current sources, never overwrite ./v
./vnew -silent test vlib/v/   # the compiler's own tests
./vnew -silent vlib/v/compiler_errors_test.v
```

On Windows the binary is `vnew.exe`. Use `./v` only to build `./vnew`; use `./vnew`
for all other builds, runs, tests and tools. Rebuild `./vnew` whenever `vlib/v/`,
`cmd/v/` or core modules (`builtin`, `strings`, `os`, `strconv`, `time`) change.

`vlib/v/` and `cmd/v/` changes additionally mean the test runner, the formatter
and the language server should be tested too. See `references/COMPILER-WORKFLOW.md`
for the full list and what each one catches.

## Related Skills

- **The language rules**: see [v-lang](../v-lang/SKILL.md) when the compiler
  rejects an option, a result, a match or an assignment.
- **Writing tests**: see [v-testing](../v-testing/SKILL.md) for assertion forms,
  fixtures and running a subset.
- **Reading the project**: see [v-mcp](../v-mcp/SKILL.md) to get declarations,
  references and diagnostics without reading files, and to edit through an
  AST-aware rename.
- **Dependencies and modules**: `references/V-MOD.md` here covers the module
  system; [vpm](https://vlang.io/vpm.html) documents what is on the registry.
