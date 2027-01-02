---
name: v-testing
description: Write, run, filter, and troubleshoot V tests, assertions, and fixtures.
license: MIT
---

# Writing and running V tests

A V test is a `test_` prefixed function in a `_test.v` file. There is no test
framework and no test object: the function takes no parameters, and `assert` is a
builtin.

## Resource Routing

- `references/PATTERNS.md` - Read when writing a fixture, a table-driven test, or
  anything that needs a temporary file and cleanup.
- `references/TROUBLESHOOTING.md` - Read when a test does not compile, does not
  run, or does not fail the way it should.
- `references/COVERAGE.md` - Read when measuring which lines and functions a run
  reached, or generating the tests that are missing.
- [TESTS.md](../../../../TESTS.md) - See module batching and batch size settings.

## Quick Reference

| Need | Do |
| --- | --- |
| A test | `fn test_the_thing() { ... }` in `foo_test.v` |
| Compare | `assert got == want, 'message'` |
| Test an option | `assert f() == none` |
| Test a result | `assert f() == none` passes only when `f()` errored |
| A temporary file | `os.join_path(os.vtmp_dir(), 'name_${stamp}')` |
| Cleanup | `defer { os.rm(path) or {} }` |
| Random inputs for a property | `quick.check` with a generator |
| Shrink and replay a failure | `quick.check_report`, `Failure.token()`, `quick.replay` |
| Only some files | `VTEST_ONLY='http' v test dir/` |
| Only some functions | `VTEST_ONLY_FN='test_login' v test dir/` |
| Only affected tests | `v test --changed[=base] dir/` |
| Affected by explicit path | `v test --changed-path src/lib.v dir/` |
| Preview selected tests | `v test --dry-run dir/` |
| Batch cone computation | `v test --fast-cones --changed dir/` |
| Reuse passed tests | `v test --cache[=dir] dir/` |
| Changed, cached only | `v test --changed --cache dir/` |
| Re-run cached tests | `v test --cache-refresh dir/` |
| Fix random seed | `v test -seed 42 dir/` |
| Hide passing tests | `v -silent test dir/` |
| Timings | `v -stats test dir/` |
| Line coverage | `v -no-skip-unused -coverage vcov/ test dir/` then `v cover vcov/` |
| Untested functions | `v cover vcov/ --uncovered` |
| Missing test bodies | `v cover vcov/ --write-tests --filter myapp/` |

To assert on the error itself, unwrap the result: `f() or { assert err.msg() == '...' }`.

## Layout

`foo.v` is tested by `foo_test.v` beside it. A test file holds only `test_`
functions, imports, and helpers.

```v ignore
// foo_test.v, beside foo.v, which declares `module foo`
import foo

fn test_it_adds() {
	assert foo.add(2, 3) == 5
}

fn test_it_does_not_mutate_its_argument() {
	mut n := 3
	increment(n)
	assert n == 3, 'increment changed its argument to ${n}'
}
```

**A test function takes no parameters.** Not `*testing.T`, not a context. If you
are porting a Go or Rust test, this is the first thing to change.

A test file beside a library can take either side. Without a `module` line, or
with `module main`, it is an outside user: it imports the library and calls
`foo.add`, and sees only what is `pub`. With `module foo`, it is part of the
module: it calls `add` directly, private functions included, and imports nothing
for it.

## Assertions say what they compared

A failed comparison prints the expression with its left and right values, so a
bare `assert got == want` already shows both sides. What it cannot show is the
input that produced them. Add a message when the context matters:

```v ignore
// The runner prints `got` and `expected`, but not which `id` failed.
assert lookup(users, id) == expected

// The message names the input too.
got := lookup(users, id)
assert got == expected, 'lookup(${id})'
```

Put **got before want**. It reads in the order the mind works, and it makes a
failing suite scannable.

Assert on values, never on message text, which is free to change:

```v ignore
// Brittle.
assert read_config(x) == none

// Correct: absence is the contract.
if cfg := read_config(x) {
    assert false, 'expected no config, got ${cfg}'
}
```

`-prod` removes an `assert` together with its condition, so the condition must not
do the work. Asserts in `_test.v` files are kept: `v -prod test` still checks them.
The compiler prints a notice for a channel receive, an assignment, an
increment or a `wait()` inside an assert in every build, and under `-prod` also for
a call that modifies its receiver or takes a `mut` argument:

```v ignore
// Dropped by -prod: the receive never happens there.
assert <-ch == 1

// Correct: the receive is a statement of its own.
got := <-ch
assert got == 1
```

An operand read only for its type (`typeof(x)`, `sizeof(x)`) is never evaluated and
gets no notice; do not bind it first, since that would run it.

## Property tests with `quick`

An example test names its inputs. `quick` generates them instead, from a seeded
generator, and reports the first value that breaks the property:

```v
import quick

fn abs(n int) int {
	return if n < 0 { -n } else { n }
}

fn main() {
	mut gen := quick.IntGenerator{
		lo: -1000
		hi: 1000
	}
	quick.check(mut gen, fn (n int) bool {
		return abs(n) >= 0
	}, max_count: 100) or {
		assert false, err.msg()
		return
	}
}
```

`check` returns how many cases passed and fails with the counterexample. A
failing case is shrunk: the draws it consumed are minimized while the property
keeps failing, so the reported value is the smallest one the shrinker found,
together with a replay token. `check_report` returns the same information as
`Failure`/`Report` data (`value`, `cases`, `token()`), and `quick.replay`
reproduces a token. Generators exist for `bool`, `int`, `f64` and `string`;
`new_rng(seed)` makes a run reproducible, and
`Config{ seed: ..., max_count: ..., shrink: ..., max_shrinks: ... }` pins them.
Shrinking is a bounded greedy search, not a proof of global minimality.

## Running a subset

The full suite is slow. Filter it rather than paying for all of it:

```bash
VTEST_ONLY='http' v test dir/          # only files whose path contains http
VTEST_ONLY_FN='test_login' v test dir/ # only functions matching
v -silent test dir/                    # hide passing tests
v -stats test dir/                     # add timings
```

Both filters accept a comma-separated list. File filters use path fragments;
function filters use glob patterns. If a filter matches nothing, the raw runner
reports zero tests and exits successfully. The wrapper uses the normal reporter
for its child runs and preserves other `VFLAGS` options. It reports an empty
selection as a failure, including when no filter is set:

```bash
v run scripts/run-tests.vsh dir/ --file http --fn 'test_login*'
```

To run only the tests a change can reach, use `--changed`:

```bash
v test --changed                     # changed since HEAD
v test --changed=origin/master dir/   # changed since the merge base with a ref
```

The changed set comes from Git: the committed range, the index, the working tree
and untracked files. A test file is kept when it changed itself or when the
compiler parses a changed file for it (`v -print-v-files`), so the filter follows
real imports. A test whose dependency cone cannot be computed is kept rather
than skipped, and with nothing changed, nothing runs.

It runs the compiler named by `VEXE` when that is set, and `v` from `PATH` otherwise.

Outside a Git checkout, pass `--changed-path PATH` (repeatable) to name the
files or directories that changed; `--changed-path` can also be combined with
`--changed`. Both follow only the V sources that the compiler parses: a change to
a template, an embedded file or a C header selects no test, so name the tests
that use it yourself.

Add `--dry-run` to print the test files that would run, one path per line,
without compiling or running them. It respects `--changed`, `--changed-path`,
`--cache`, `VTEST_ONLY` and `VTEST_RESUME_DIR`, and leaves out the files that the
run would skip for their OS suffix or `// vtest build:` line. Notes go to stderr.

To skip tests that already passed, add `--cache` (or `--cache[=dir]` to pick a
verdict directory). Only passing runs are stored; a failure always re-runs. The
key holds the compiler path and `v version`, the flags with `VFLAGS`,
`VTEST_ONLY_FN`, the seed, `VTEST_CACHE_SALT`, the V sources the test file
compiles and the names of the `.v` files beside them. It also holds how the test
runs: the timeout (`-timeout`, `VTEST_TIMEOUT`, `VTEST_RUN_TIMEOUT`), the retry of
timed out tests (`-retry-timeouts`, `VTEST_RETRY_TIMEOUT`), batching
(`VTEST_NO_BATCH`, `VTEST_BATCH_SIZE`, `VTEST_MODULE_BATCH_SIZE`), `VTEST_NOCACHE`
and `VTEST_NO_SHARED_V3`. The pass is still reused with `VTEST_NO_BATCH=0` or
the default timeout spelled out. No other environment variable is part of the key. Combine it with
`--changed` to rebuild and re-run only what a change can reach:

```bash
v test --changed --cache dir/      # affected tests, skipping unchanged passes
v test --cache-refresh dir/        # discard matching verdicts before running
v test -seed 42 dir/               # pin random inputs (VTEST_SEED is the fallback)
```

Change `VTEST_CACHE_SALT` whenever an input outside the V sources changes, such
as a data file or an environment variable the test reads: the cached pass is
reused otherwise. A compiler rebuilt from the same commit keeps its version, so
use `--cache-refresh` after a rebuild.

The test builds also share a V3 module cache in `VTMP`, so unchanged modules are
compiled once per session.

On large trees, add `--fast-cones` to `--changed`, `--changed-path` or `--cache`. All
dependency cones then come from one `-print-v-files-manifest` compiler process instead
of one `-print-v-files` process per test file. Each is a superset of the exact cone: it
follows the imports of every `$if` branch, and always holds modules that the compiler
can import by itself, such as `sync`, `time` and `os`. A change can select more tests,
never fewer. Files without such a cone are asked for with `-print-v-files`.

See `references/TROUBLESHOOTING.md` for other causes of tests not running.

## Nested builds

`v test` clears `VFLAGS` before running a test. To reuse the session's compiler flags
in a nested build, add `os.split_args(os.getenv('VTEST_VFLAGS'))!` to the arguments
after `@VEXE` and before the source path.

## Measuring coverage

```bash
v -no-skip-unused -coverage vcov/ test ./   # record what the run entered
v cover vcov/                                # one percentage per file
```

`-no-skip-unused` is not optional. Without it a function nothing calls is
dropped from the build, and the report cannot tell "not tested" from "not
built".

Line coverage cannot name a function no test calls when that function's body
holds no statement a line point would record. Two flags answer it:

```bash
v cover vcov/ --uncovered    # one `path:line function` per untested function
v cover vcov/ --write-tests --filter myapp/   # the test bodies it is missing
```

The generator writes a starting point, not a test — a call with zero values and
a `// TODO:` line, because it cannot know what the function should return. It
appends to an existing `_test.v` and never touches a test function that is
already there. `--dry-run` shows the plan.

See [references/COVERAGE.md](references/COVERAGE.md) for the whole surface,
including `--functions`, `--json` and what `--write-tests` refuses to do.

## Fixtures


There is no test object to hang a fixture on, so a test writes to `os.vtmp_dir()`
and registers the removal with `defer`. A unique name per test keeps parallel runs
from colliding.

```v ignore
fn test_it_reads_a_config() {
	stamp := os.getpid()
	path := os.join_path(os.vtmp_dir(), 'cfg_${stamp}.json')
	os.write_file(path, '{"port": 8080}') or {
		assert false, 'could not write ${path}: ${err.msg()}'
	}
	defer {
		os.rm(path) or {}
	}
	...
}
```

See `references/PATTERNS.md` for table-driven tests, sub-suites and helpers.

## Validation

A test that has never failed is not known to test anything. Break it on purpose
once, watch it fail for the right reason, then put it back.

```bash
VTEST_ONLY_FN='test_the_new_thing' v test path/to/file_test.v
v -silent test path/to/dir/
```

Then `v fmt -verify path/to/file_test.v`. See [v-workflow](../v-workflow/SKILL.md).

## Related Skills

- **The build loop**: see [v-workflow](../v-workflow/SKILL.md) for `-check`,
  `fmt -verify`, `vet` and the flags that gate a change.
- **Option and Result semantics**: see [v-lang](../v-lang/SKILL.md) for what to
  assert when a function returns `?T` or `!T`.
- **Through the MCP server**: see [v-mcp](../v-mcp/SKILL.md) when `v_test_run` can
  report what passed and what the failures said, without parsing runner output.
