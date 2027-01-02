# V Repo Guide

Repository rules for work on the V compiler, standard library, and tools. See
[CONTRIBUTING.md](CONTRIBUTING.md) for architecture and contribution details,
[TESTS.md](TESTS.md) for test infrastructure, and [doc/docs.md](doc/docs.md) for language reference.
The local `./vnew` workflow and test requirements below take precedence over examples in those docs.

## Scope and safety

- Change only what the request requires. Keep refactors small and within files already being edited.
- Preserve and report unrelated work; do not modify or stash it without explicit instruction.
- Ask before large refactors or large changes to parser rules, resolution, codegen, diagnostics,
  or CLI behavior. Ask if the scope is unclear.
- Ask before editing `ci/`, `Dockerfile*`, or `thirdparty/` unless explicitly requested. For CI,
  clarify whether local validation or CI-only coverage is expected.
- Reading, building, targeted testing, and formatting need no approval.
  Ask before `./vnew test-all`;
  broad refactors require that suite.
- Never change tests to hide failures. Update `.out` expectations only for intended behavior changes
  and explain why. Treat `.vv` files as fixtures; avoid formatting them unless changing their
  behavior and expectations.
- Update relevant README, module docs, `doc/`, or `tutorials/` for public API or behavior changes,
  including compiler flags, diagnostics, CLI output, and output ordering. Internal refactors need no
  doc changes. Ask if unsure whether behavior is public.
- Update the agent-facing surfaces in the same PR when the change affects behavior they describe:
  bundled skills under `vlib/v/skills/` (including `v-mcp/SKILL.md` and
  `v-mcp/references/TOOLS.md`), the `v mcp` tool catalog, argument schemas, and instructions under
  `cmd/tools/vmcp/`, and `v mcp` / `v skills` help, READMEs, or `doc/docs.md` when their CLI
  behavior changes. Search those surfaces for the affected flag, command, diagnostic, API, or
  construct before deciding what needs an update. Internal refactors with no described behavior
  change need no update.
- Edit `CHANGELOG.md` and `ROADMAP.md` only when explicitly requested.

## Build and format

1. Work from the repo root. Check `git status` and whether `./v` and `./vnew` exist before starting.
2. If `./v` is missing, run `make` (`makev.bat` on Windows). Requires Git, make, and clang or gcc.
3. Use `./v` only to build `./vnew` with `./v -g -keepc -o ./vnew cmd/v`. Never run `./v self`
   or overwrite the working `./v` (`v.exe` on Windows). Build `./vnew` if missing or stale.
4. Use `./vnew` for all builds, runs, tests, and tools. Put compiler flags before the subcommand
   or file, e.g. `./vnew -g run file.v`. Flags after a subcommand are passed to that subcommand.
   Rebuild `./vnew` as in step 3 before testing changes to `vlib/v/`, `cmd/v/`, or core modules
   (`builtin`, `strings`, `os`, `strconv`, `time`). Rebuild if unsure whether `./vnew` is current.
5. Format touched and new `.v`/`.vsh` files with `./vnew fmt -w file.v`. Check touched Markdown with
   `./vnew check-md file.md` before committing; keep lines at most 100 characters. Preserve existing
   formatting in other files.

Back every factual claim added to a skill or `v mcp` tool catalog/instructions with a `v` example
that `check-md` compiles, a `v failcompile` example for a rejected form, or a test under
`vlib/v/skills/` or `cmd/tools/vmcp/` (including its catalog byte-budget checks).

If `./vnew` breaks, rebuild it as in step 3.
If `./v` becomes unusable, check `git status` before recovery. Only stash for recovery when
the compiler is bricked or the user authorizes it; the recovery sequence is `git stash`, `make`,
`git stash apply`. Keep unrelated work safe.

## Required checks

Start with the smallest relevant tests and run all applicable checks. For compiler changes in
`vlib/v/` or `cmd/v/`, run both:

```sh
./vnew -silent vlib/v/compiler_errors_test.v
./vnew -silent test vlib/v/
```

Additional checks by scope:

| Change | Check |
| --- | --- |
| Docs only | `./vnew check-md file.md`; no rebuild or other tests unless they read those docs |
| Core or other standard library module | Nearest `*_test.v` or `./vnew -silent test vlib/path/` |
| Parser | `./vnew -silent test vlib/v/parser/` |
| Checker | `./vnew -silent test vlib/v/types/` |
| Comptime in `types/` or `transform/` | `./vnew -silent test vlib/v/tests/` and comptime tests |
| Diagnostics, error reporting, output | `./vnew -silent vlib/v/slow_tests/inout/compiler_test.v` |
| C code generation | `./vnew -silent test vlib/v/gen/c/` |
| REPL | `./vnew -silent vlib/v/slow_tests/repl/repl_test.v` |
| Tools in `cmd/tools/` | Tool tests, or the smallest test exercising the tool |

- For vfmt, run `cmd/tools/vfmt_test.v` and `vlib/v/gen/v/gen_test.v`; for vdoc, run
  `cmd/tools/vdoc/vdoc_test.v` with `./vnew`.
- For JS/native/WASM changes, use focused tests with `./vnew -b js|native|wasm ...`; avoid broad
  backend test runs.
  Consider `./vnew -cstrict -cc clang -silent test vlib/v/` for C codegen changes.
- Add regression tests for option/result changes in `vlib/v/tests/` and for new public APIs.
- Run `./vnew -silent test-fmt` only when asked or validating the whole tree.
  Run `./vnew vet vlib/v` only when asked or changing more than three checker files
  in `vlib/v/types/`.
  `test-fmt` checks that formatting eligible `.v` files under the current directory succeeds; use
  `./vnew fmt -verify <files>` to check that files are already formatted.
- For `v mcp`, `v skills`, or bundled skill changes, run `./vnew -silent test vlib/v/skills/`,
  `./vnew -silent test cmd/tools/vmcp/`, and `./vnew -silent test cmd/tools/vskills/`.
- Ask if test selection is unclear. When time-constrained, prioritize compiler error tests and
  focused regressions; report skipped coverage. Docs-only work still requires `check-md`.
- Output tests normalize line endings and trailing spaces before comparing `.vv` + `.out` or
  `.run.out`; other whitespace changes still fail. `compiler_errors_test.v` checks the
  `vlib/v/tests/skip_unused/` `.run.out` files on Linux; `./vnew test vlib/v/tests` does not. Use
  `VAUTOFIX=1` only for intended output changes; run the affected test twice when updating outputs.
- `VTEST_ONLY=fragment[,fragment]` selects test file paths containing any fragment, not a glob.
  `VTEST_HIDE_OK=1` hides successful results.

## Code conventions

- Add doc comments immediately before new or modified public functions and methods, starting with
  the function name: `// the_name does ...`. Keep other comments concise; preserve correct comments.
- Keep `unsafe` blocks limited to necessary low-level operations, with a comment explaining why.
  Do not wrap ordinary V logic in `unsafe`.
- Avoid hidden or bidirectional Unicode in source and Markdown.
- Module names match the directory name; imports follow the directory hierarchy (`import abc.def`).
  A mismatch fails the import with "bad module definition", naming the imported and declared names.
- Prefer platform/backend file suffixes when an entire file is specific to one environment:
  `.c.v`, `.js.v`, `.native.v`, `.wasm.v`, `_windows.c.v`, `_linux.c.v`, `_nix.c.v`, `_default.c.v`.
  Custom flags use `_d_flag.v` or `_notd_flag.v`. Do not combine flag and OS suffixes; use `$if`
  inside the flag-specific file.

## C and JS interop

- The V compiler must never parse, scan, expand, or infer declarations from C headers, including
  bundled headers. Leave preprocessing and include cycles to the C toolchain.
- Track native dependencies through compiler-produced manifests or opaque cache inputs. Bypass
  reuse when the manifest cannot establish safety. Header inspection must not be reintroduced for
  caches, native bridges, backend selection, or portable C output.
- Put `C.` and `JS.` uses in `.c.v` and `.js.v` files. `-Wimpure-v` detects accidental impurity.
  Leave existing interop alone unless needed for the task; prefer moving touched interop to the
  appropriate file. Use correct `const_` prefixes in C function redeclarations.

## V pitfalls

- Use `$if` for platform/compiler conditions; runtime `if` cannot exclude unavailable symbols.
  Use `$if myflag ? { ... }` with `-d myflag` for custom defines. Without `?`, the branch works with
  `-d myflag`, but a build without it fails with `undefined ident: myflag`.
- Reflection uses `$for` over type metadata and is unrolled at compile time. Use `$if` for metadata
  type checks. Reflected method calls belong inside a compile-time method iteration.
- `$embed_file` returns `EmbedFileData`; use `.to_string()` or `.to_bytes()`. `$env` reads at
  compile time; `os.getenv` reads at runtime.
- Prefer unprefixed `typeof`, `sizeof`, `isreftype`, `__offsetof`, and `dump` over their aliases.
- `?Type` is optional; `!Type` is a result. Check option handling in guards, struct initialization,
  ternaries, SQL, and fixed arrays when changing related codegen.
- If a tool behaves unexpectedly, check whether it shells out to system `v` instead of `./vnew`.

## Debugging and performance

- Put temporary benchmark checkouts, binaries, generated C, toolchains, and caches in a
  per-job directory under `${TMPDIR:-/tmp}` outside the Git directory. Reuse one checkout and
  output path across trials when the protocol permits. On completion, preserve the raw samples,
  input hashes, and reproduction commands with the result, then remove the job's generated scratch
  and clean, merged worktrees through Git. Keep worktrees with local changes.
- Keep generated C with `./vnew -keepc -cg run file.v`; use `-g` for V lines, `-showcc` for the C
  command, and `-show-c-output` for C diagnostics. Use `-printfn main__main -o file.c` to isolate
  a function.
- `-v` prints verbose stage profiling; `-show-timings` prints stage timings alone, and
  `-show-instructions` adds retired CPU instructions per stage on macOS.
  Remove temporary debug tags before committing.
- `VFLAGS` and `VEXE` can override invocations. `VTMP` sets V's temporary directory for `.tmp.c`
  files; it defaults to `<system temp dir>/v_<uid>`. The system temp directory uses `TMPDIR` when
  set, except on macOS, where it is always `/tmp`.
  `SOURCE_DATE_EPOCH` fixes build timestamps for reproducibility.
- Every compiler fix must preserve or improve efficiency. Read
  [vself_speed.md](vself_speed.md#measurement-instructions-for-agents) before compiler work.
  Follow its fixed-fixture benchmark protocol; investigate instruction-count regressions before
  merging.
- Compare retired instructions and instructions per parsed source line, retaining elapsed time,
  cycles, and peak memory. Use matched production compilers, verify generated C, and preserve logs.
  Require one warmup per role and ten alternating measured pairs with positive hardware counters.
  An idle host is unnecessary for instruction counts; latency claims need controlled measurements.

## Repository map

- Compiler entry: `cmd/v/v.v`; pipeline: `v.driver` orchestrates `scanner` -> `parser`/`flat` ->
  `types` -> `markused` -> `transform` -> monomorphization -> `gen/c`, with interactions between
  these passes, under `vlib/v/`.
- Other backends: `vlib/v/gen/fastc/`, `gen/arm64/`, and `gen/wasm/`, with SSA/MIR lowerings.
- Diagnostics: the parser converts scanner byte offsets into `v.token.Pos` spans. Type checking
  collects `v.types.TypeError` values in `v.types.TypeChecker`; shared formatting and JSON output
  live in `vlib/v/errors/`.
- Compiler feature tests: `vlib/v/tests/`; output and slow tests: `vlib/v/slow_tests/`.
- Standard library: `vlib/`; tools: `cmd/tools/`; examples: `examples/`.

## Commits and reporting

- Keep commits focused on one logical change; follow [CONTRIBUTING.md](CONTRIBUTING.md).
- Ask before force-pushing or dropping hunks. If branch divergence requires a rebase or merge,
  explain the conflict and ask when the strategy is ambiguous; prefer rebase for linear history.
- Confirm touched files with `git status` before reporting. Be concise and include behavior changes
  (or none), tests run and skipped with reasons, touched paths, doc updates, and unrelated changes.
  Explain `.out` updates. If blocked, state what was attempted, why it failed, and what remains.
