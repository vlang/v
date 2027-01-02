# Automated tests

TLDR: do run `v test-all` locally, after making your changes,
and before submitting PRs.

Tip: use `v -cc tcc` when compiling tests, because TCC is much faster,
compared to most other C compilers like clang/gcc/msvc. Most test commands
will use the V compiler and the V tools many times, potentially
hundreds/thousands of times.

## `v test-all`

Test and build *everything*. Useful to verify *locally*, that the CI will
most likely pass. Slowest, but most comprehensive.

It works, by running these in succession:

* `v test-cleancode`
* `v test-self`
* `v test-fmt`
* `v build-tools`
* `v build-examples`
* `v check-md -hide-warnings .`
* `v install nedpals.args`

The self-build checks include serial transformation and C generation with `-no-parallel`.
Transformation always runs in the current compiler; the historical `-new-transformer` switch
is no longer needed.

# Details:

In the `v` repo there are many tests. The main types are:

## `_test.v` tests - these are the normal V test files.

All `test_` functions in these files, will be ran automatically by
V's test framework.

NB 1: You can run test files one by one, with:
`v file_test.v` - this will run the test_ functions in file_test.v,
and will exit with a 0 exit code, if they all had 0 failing assertions.

`v -stats file_test.v` - this will run the test_ functions, and show a
report about how much time it took to run each of them too.

Test executables and their macOS debug symbols are removed after the test process exits,
including failed assertions, panics, and nonzero exits. This also applies with `-stats`, `-keepc`,
and `v run file_test.v`; `-keepc` still retains generated C. Explicit `-o` outputs are also removed
after execution. To keep an executable for later execution or debugging, compile without running
it using `v -skip-running -o test_binary file_test.v`.
`-skip-running` takes precedence over `-stats` and `VTEST_SHOW_ASSERTS`.

NB 2: You can also run many test files at once (in parallel, depending on
how many cores you have), with:
`v test folder` - this will run *all* `_test.v` files in `folder`,
recursively.

`v -stats test folder` - same, but will also produce timing reports
about how fast each test_ function in each _test.v file ran.

`v test --changed folder` - same, but only the test files whose dependency cone,
or the test file itself, intersects the files changed since `HEAD`; use
`--changed=base` to compare against another Git ref. The changed set covers the
committed range, the index, the working tree and untracked files. A test file
whose cone cannot be computed is kept, never silently skipped.

`v test --changed-path PATH folder` selects the tests affected by an explicit
file or directory instead of a Git diff, so it works outside Git checkouts. The
flag is repeatable and can be combined with `--changed`. A path that does not
exist counts as a deleted file.

`--changed` and `--changed-path` follow only the V sources that the compiler
parses. A change to another input, such as a template, an embedded file or a C
header, selects no test. Neither does a source that only the `// vtest vflags:` of a test
file select.

`v test --dry-run` prints the test files that would run, one path per line,
without compiling or running them. It respects `--changed`, `--changed-path`,
`--cache`, `VTEST_ONLY` and `VTEST_RESUME_DIR`, and leaves out the files that
the run would skip for their OS suffix or `// vtest build:` line. Only the paths
go to stdout; notes go to stderr. Stored verdicts and the `VTEST_FAILED_LIST`
file are not changed.

`v test --fast-cones --changed folder` - same selection, but the dependency cones of all
test files come from one `-print-v-files-manifest` compiler process instead of one
`-print-v-files` process per file. It serves `--changed-path` and `--cache` too, and does
nothing without one of the three. The compiler resolves the imports as in a build with the
same flags, but it only scans the sources for imports. So a cone is a superset of the exact
one: it follows the imports of every `$if` branch, and always holds the modules that the
compiler can import by itself, such as `sync`, `time` and `os`. A change there selects more
tests than without the option, never fewer. A test file that gets no cone this way, for
example because an import in some `$if` branch resolves to no module, is asked for with
`-print-v-files`. That also happens for all files when the flags are not supported: another
backend than C, profiling, call tracing, live reloading, or a target manifest with preludes.

`v test --cache[=dir] folder` reuses a passing verdict for the same compiler,
flags, seed, test, imported V sources and execution mode: the timeout of a test,
whether a timed out test is retried, batching and its sizes, `VTEST_NOCACHE` and
`VTEST_NO_SHARED_V3`. The timeout counts as the runner resolves it, so
`-timeout 60` and `VTEST_TIMEOUT=60` share a verdict. `--cache-refresh` discards the
matching entries before running the tests. Only successful runs with unchanged
inputs are stored. Change `VTEST_CACHE_SALT` when a test depends on other inputs,
such as environment variables that it reads.

Each run has its own session folder, `tsession_*` in `VTMP`, and the tests get it as their `VTMP`.
This applies to `v file_test.v` too. The folder is removed after the run, except that a failed
`v test` keeps the files that its tests left there, without executables, objects and libraries.
`VTEST_KEEP_SESSION=1` keeps the session folder for inspection, also without its binaries. An
interrupted run removes its folder as well, and that of a killed run is removed by a later one.
Programs that a test writes outside of `VTMP`, for example in `os.temp_dir()`, are its own to
remove.

The `v test` runner is built for the host using the C backend. Backend and target options such
as `-b arm64` apply to the test programs it compiles. Architecture-suffixed test discovery
uses the requested `-arch`, including when it differs from the runner's host architecture.
The runner is built with the host tool flags: `-gc`, `-cflags`, `-ldflags`, `-race` and the
allocator-tracking defines (`-prealloc`, `-d track_heap`, `-d vrace` and the `prealloc_*`
defines) apply only to the test programs, so a sanitizer in `-cflags`, `CFLAGS` or `LDFLAGS` does
not instrument the runner itself. If the runner cannot be built that way, for example because the
toolchain needs a sysroot from `-cflags`, or libgc is missing, it is built with your own flags.

By default, `v test` uses one parallel worker per CPU and budgets one worker per 2 GiB of
memory, whichever is lower. The memory budget is read once at startup. On Linux it is the
lowest of `MemAvailable`, physical memory, and the active cgroup memory limit. On Windows
it is the lower of available physical memory and physical memory. macOS and the BSDs keep
the physical-memory budget. On Linux, the CPU count is also capped by the cgroup CPU quota.
Set `VJOBS` to a positive value to explicitly choose a different worker count when your test
workload and machine capacity are known.

The test builds of a session share one V3 module cache, `vtest_module_cache` in `VTMP`. It is
kept apart from the default cache of your own builds, and it persists across sessions, so a
module is compiled again only when its sources or its dependencies change. One build at a time
populates it; the builds that start beside it wait and then read what it published. Set
`V3CACHE` to use another directory, or `V3_TEST_ISOLATE_CACHE=1` for a cache per compiler.
Tests of the cache itself stay out of the shared cache: the files in `vlib/v/modulecache/`,
`*cache*_test.v`, `unchanged_build_*` and `program_executable_*` files, and tests that pass
their own `-nocache` or `V3CACHE`. They are compiled with `-nocache` and run with a `V3CACHE`
of their own.

Set `VTEST_NOCACHE=1` to compile every test file from scratch, with `-nocache`. A cached test
run of the compiler's own modules reads most of them from the cache, so it does not cover their
complete uncached compilation; `./v self` and a test run with `VTEST_NOCACHE=1` do.

When at least two of the selected test files build the compiler from `vlib/v/v.v` themselves,
`v test` builds it once at the start, and the `v` launcher serves their plain `-gc none`
compiler builds with copies of it, as `vlib/v/test_all.vsh` does. It does the same for the
`-gc none -d ownership` compiler of the ownership tests. Builds with other options still build
their own. Set `VTEST_NO_SHARED_V3=1` to let every test build its own compiler.
Each session also shares the cached C objects of thirdparty code (`v3_thirdparty_objs`) with
the module cache root, unless `V3_TEST_ISOLATE_CACHE=1`. The session links its folder to the
shared one; where links cannot be made (Windows without the symbolic link privilege), a
`v3_thirdparty_objs.shared` file in the session names the shared folder instead.

A module's internal tests (`_test.v` files that declare the module of their directory) spend most
of their time compiling that module, and small `main` tests the fixed cost of a whole program.
By default, `v test` compiles up to 32 compatible internal test files of one module in one
directory into each binary. Test programs with no module clause or an explicit `module main`
use separate batches of up to 16 files each. The compiler accepts several distinct `_test.v` and
`_test.c.v` files of one directory in a command such as `v -skip-running -o bin a_test.v b_test.v`
and adds the module's other sources once.
Files whose top-level names collide go to different batches; text in string literals does not
count. Test functions may share a name, and so may types with their methods, functions, globals
and top-level constants: in a batch the compiler renames those of later files, and the program
still prints their names as they are spelled.

Files in a batch use the same `// vtest vflags:`, `-enable-globals` setting (`global` in the
path), and retry policy. A `testsuite_begin` that only sets or unsets environment variables
can share a batch with files that use the same setup.
`// vtest build:` constraints that hold, `// vtest ownership` and suite hooks do not keep a file
out: the `testsuite_begin` and `testsuite_end` of each file of a batch run before the first and
after the last test of that file, as when it runs alone. Files with `before_each`, `after_each`,
calls to suite hooks, changes to the environment or working directory, references to process
arguments or `exit`, and `$if threads` run on their own. Files with native directives or exported
symbols also run on their own because those settings affect the whole binary.

The line `// vtest batch: allowed` lets a `module main` test share a binary although it changes the
environment or the working directory, reads `os.args`, or names flags like `-nocache`. Such a test
must put what it changes back after each of its test functions, and may not expect certain process
arguments. It is for tests of a program that is slow to compile: those of `cmd/v` each took the
time to compile the whole compiler. Files that use `exit`, `os.executable()`, `before_each` or
`after_each` still run on their own.

When a batch fails to compile or to run, its files run again one by one, so failures are reported
for each file. Set `VTEST_MODULE_BATCH_SIZE` to limit the number of internal tests in a binary.
An explicit `VTEST_BATCH_SIZE` sets the limit for test programs and also for internal
tests when `VTEST_MODULE_BATCH_SIZE` is unset. `VTEST_NO_BATCH=1` runs every file on its own.
A batch compiles with a memory limit of 4096 MiB (`VTEST_BATCH_MEMORY_LIMIT`). An explicit
compiler memory limit takes precedence, including one set by `// vtest vflags:`. When a larger
batch hits that limit, the runner retries in groups of up to 32 files before falling back to
individual files. Set `VTEST_SHOW_CMD=1` to see why a batch failed.
Batching applies to plain `v test` runs. Backend overrides, profiling, `-stats` and
`VTEST_RESUME_DIR` run files on their own.
A batch compiles the modules that any of its files imports. Test programs that import the
compiler's modules (`v.types`, `v.gen.c`, ...), which make a program several times larger, are
batched with each other, and so are those that import `net`, `veb` and the like. A batch runs its
files one after the other, so it has at most one file that builds the compiler, builds an
optimized freestanding program, runs several compiler-cache tests, or has 20 or more tests that
start programs.

A test program that exceeds the wall limit is killed and fails. The default is 300 seconds.
Set `VTEST_TIMEOUT` or pass `-timeout <seconds>` to change it, or use `0` to disable the limit.
`VTEST_RUN_TIMEOUT` sets the limit when `VTEST_TIMEOUT` is unset. A batch with several files that
start programs gets up to three times the limit, at most 900 seconds unless the limit itself is
longer. For a timed-out batch, the runner names its files, shows its last output, and runs the
files one by one.

`vlib/v/test_all.vsh` passes neighbouring test files of one directory to one `v test`. With
`VTEST_FAILED_LIST=path`, `v test` writes the files that failed to `path`, one per line; the script
records those, and runs the files of a failing group again one by one only when the list is empty.
With `VTEST_LIST_UNITS=path`, `v test` runs nothing, and writes to `path` the files that it would
build into each binary, an empty line between those of two; the script deals these out to its
shards.

`cmd/tools/test_if_v_test_system_works.v` checks direct and nested test invocations,
including expected failures. It streams child output to stderr while retaining that output
for its assertions, so a watchdog failure leaves the nested command's progress in the log.
Set `VTOOLS_CACHE_VERBOSE=1`, `VTEST_SHOW_CMD=1`, and `VTEST_SHOW_START=1` to include
tool-cache decisions and test compilation/execution commands in that progress.

Skipped test paths are resolved before comparison, so selecting a file through a symlink
does not bypass its platform or architecture exclusion.

On Linux, `-race` test builds use `_setjmp` and `_longjmp` to continue after failed assertions,
avoiding ThreadSanitizer's incompatible `longjmp` interceptor on glibc 2.44. Later tests and
race detection still run. A later race report can retain frames from the failed test because
the sanitizer does not observe that jump.

Tests ending in `_windows_test.v` or `_windows_test.c.v` run only on Windows.
The compound `_android_outside_termux_test.v` and `_android_outside_termux_test.c.v`
suffixes select Android outside Termux; `_termux_test.v` and `_termux_test.c.v`
select Termux.

## `v test vlib/v/tests`:

This folder contains _test.v files, testing the different features of the V
compiler. Each of them will be compiled, and all the features in them have
to work (verified by assertions).

## `v vlib/v/slow_tests/inout/compiler_test.v`

This is a *test runner*, that checks whether the output of running a V program,
matches an expected .out file. You can also check for code that does panic
using this test runner - just paste the start of the `panic()` output in the
corresponding .out file.

> [!NOTE]
> These tests, expect to find a pair of `.vv` and `.out` files, in the folder:
> vlib/v/slow_tests/inout

The test runner will run each `.vv` file, and will check that its output, matches
the contents of the `.out` file with the same base name. This is particularly useful
for checking that errors and panics are printed.

## `v test vlib/v/gen/c/`

The C backend has focused unit and integration tests beside its implementation.
Many tests compile a small V source to C and assert on the generated declarations,
expressions, ABI, linker inputs, or runtime behavior.

## `v test cmd/v/`

The compiler process regressions workflow runs every launcher test in `cmd/v/` on Linux,
macOS, and Windows with the default compiler. This covers argument routing, diagnostics,
executable discovery, and tool-cache behavior, including platform-specific code.

## Line coverage

Collect coverage with `v -coverage coverage_dir path/to/file_test.v`, then inspect it with
`v cover coverage_dir`. Add `-no-skip-unused` when compiling to include uncalled functions
in the report as well as executed code.

On Windows, test statistics and coverage use a 64-bit monotonic clock resolved at runtime,
so they also work with bundled TCC versions whose import libraries omit `GetTickCount64`.

## REPL tests

The test runner for these is `vlib/v/slow_tests/repl/repl_test.v`.

The test cases for the V REPL, are stored in .repl files, in the folder
`vlib/v/slow_tests/repl/`. Each .repl file in this folder, contains several
lines of input to the V repl, followed by a single line of `===output===`,
and then the output lines, that the repl would normally show for the input
lines.

If you change the compiler or the REPL source, and you have breaks in those
.repl files, you can replace the current output in them, by running several
times `VAUTOFIX=1 ./vlib/v/slow_tests/repl/repl_test.v`, until all the
files are fixed and the test pass.

## `v vlib/v/slow_tests/run_project_folders_test.v`

This *test runner*, checks whether whole project folders, can be compiled, and run.

> [!NOTE]
> Each project in these folders, should finish with an exit code of 0,
> and it should output `OK` as its last stdout line.

## `v vlib/v/tests/known_errors/known_errors_test.v`

This *test runner*, checks whether a known program, that was expected to compile,
but did NOT, due to a buggy checker, parser or cgen, continues to fail.
The negative programs are collected in the `vlib/v/tests/known_errors/testdata/` folder.
Each of them should FAIL to compile, due to a known/confirmed compiler bug/limitation.

The intended use of this, is for providing samples, that currently do NOT compile,
but that a future compiler improvement WILL be able to compile, and to
track, whether they were not fixed incidentally, due to an unrelated
change/improvement. For example, code that triggers generating invalid C code can go here,
and later when a bug is fixed, can be moved to a proper _test.v or .vv/.out pair, outside of
the `vlib/v/tests/known_errors/testdata/` folder.

## Test building of actual V programs (examples, tools, V itself)

* `v build-tools`
* `v build-examples`
* `v build-vbinaries`

`v build-examples` discovers files with a `main`, `no_main`, or implicit main module,
and builds configured projects as folders. Leading comments, attributes, and directives do not
affect module discovery. Library modules are checked when the programs that import them compile.
The macOS tray example is built as a project on macOS and excluded on other hosts.

When `VFLAGS` selects TinyCC, `v build-vbinaries` uses an installed GCC or Clang for its
production variants. Debug variants retain TinyCC. Other compiler selections are preserved.
The four builds run side by side, up to `VJOBS`, while their estimated memory stays within three
quarters of the physical memory. A production build is expected to use 3 GB with GCC. With other
compilers it is 5 GB, or 9 GB with debug information. A debug build is expected to use 2 GB. So on
a 16 GB machine all the builds overlap with GCC, but only one production build runs at a time with
Clang or MSVC.

## Formatting tests

`cmd/tools/vfmt_test.v` checks the formatter command, while
`vlib/v/gen/v/gen_test.v` and the other tests in `vlib/v/gen/v/` check
flat-AST-to-V formatting and round trips.

* `v test-cleancode`

Check that most .v files, are invariant of `v fmt` runs.

It runs `v vet` and `v fmt -verify` over up to 64 files per command, since both check every file
they are given and name the ones they reject. A command that fails runs again file by file, so
the report is the same as without batching; `VTEST_NO_BATCH=1` runs one command per file.

* `v test-fmt`

This tests that `v fmt` can format all .v files in the current folder, and lists the ones that
need formatting. It runs `v fmt -inprocess -l` over up to 64 files per command, like
`v test-cleancode`.

## Markdown/documentation checks:

* `v check-md -hide-warnings .`

Ensure that all .md files in the project are formatted properly,
and that the V code block examples in them can be compiled/formatted too.
An example that contains an `assert` is also run, and has to exit with code 0,
so a statement that the documentation makes with an `assert` stays true.
Mark an example that cannot be run by the check with `v norun`;
`v check-md -compile-only` runs none of them.

Note: if that command finds formatting errors, they can be fixed with:
`VAUTOFIX=1 ./v check-md file.md` or with `v check-md -fix file.md`.

## `v test-self`

Run `vlib` module tests, *including* the compiler tests.
Test discovery includes architecture-suffixed files such as `_test.amd64.v` when
the suffix matches the host architecture; files for other architectures are excluded.

To run the same suite across separate machines, set `VTEST_SELF_SHARD_COUNT` to the number of
machines and set `VTEST_SELF_SHARD_INDEX` to a different zero-based index on each one. For example,
`VTEST_SELF_SHARD_COUNT=5 VTEST_SELF_SHARD_INDEX=0 ./v test-self vlib` runs the first shard.
Every test file belongs to exactly one shard. Leave both variables unset for the full suite.
A shard gets the test files of one module in one folder in chunks of the batch size (see
above), so that they still share their test binaries; the split
depends only on the files of the checkout, so every machine computes the same one.

## `v vlib/v/compiler_errors_test.v`

This runs tests for:

* `vlib/v/scanner/tests/*.vv`
* `vlib/v/checker/tests/*.vv`
* `vlib/v/parser/tests/*.vv`

The suite runs each fixture with the current compiler.

> [!NOTE]
> There are special folders, that compiler_errors_test.v will try to
> run/compile with specific options:

vlib/v/checker/tests/globals_run/ - `-enable-globals run`;
results stored in `.run.out` files, matching the .vv ones.

NB 2: in case you need to modify many .out files, run *twice* in a row:
`VAUTOFIX=1 ./v vlib/v/compiler_errors_test.v`
This will fail the first time, but it will record the new output for each
.vv file, and store it into the corresponding .out file. The second run
should be now successful, and so you can inspect the difference, and
commit the new .out files with minimum manual effort.

NB 3: To run only some of the tests, use:
`VTEST_ONLY=mismatch ./v vlib/v/compiler_errors_test.v`
This will check only the .vv files, whose paths match the given filter.

NB 4: To run tests, but without printing status lines for all the successful
ones, use:
`VTEST_HIDE_OK=1 ./v test vlib/math/`
This will print only the total stats, and the failing tests, but otherwise
it will be silent. It is useful, when you have hundreds or thousands of
individual `_test.v` files, and you want to avoid scrolling.

NB 5: To show only *the currently running test*, use:
`./v -progress test vlib/math/`
In this mode, the output lines will be limited, no matter how many `_test.v`
files there are. The output will contain the total stats and the output of
the failing tests too.

NB 6: Set `VTEST_SKIP_OWNERSHIP=1` to omit ownership and autofree tests from
`v test`, `v test-self`, and `vlib/v/test_all.vsh`. GitHub Actions enables this
behavior automatically while ownership/autofree coverage is disabled there.
A `_test.v` file is an ownership/autofree test when it is in an `ownership`
folder, its name contains `ownership` or `autofree`, its `// vtest vflags:` line
has `-ownership`, `-autofree` or `-d ownership`, or it has this line:
```v ignore
// vtest ownership
```
Add that line to a test that builds the ownership compiler, or compiles with one
of those flags (for example with `os.exec([vexe, '-ownership', ...])`). Flags
elsewhere in a test's source are not enough, since many tests pass them only to
check how they are parsed or rejected.

## `.github/workflows/ci.yml`

This is a Github Actions configuration file, that runs various CI
tests in the main V repository, for example:

* `v vet vlib/v` - run a style checker.
* `v test-self` (run self tests) in various compilation modes.

> [!NOTE]
The VDOC test vdoc_file_test.v now also supports VAUTOFIX, which is
useful, if you change anything inside cmd/tools/vdoc,
or inside the modules that it depends on (like markdown).
After such changes, just run this command *2 times*, and commit the
resulting changes in `cmd/tools/vdoc/testdata` as well:
`VAUTOFIX=1 ./v cmd/tools/vdoc/vdoc_file_test.v`
