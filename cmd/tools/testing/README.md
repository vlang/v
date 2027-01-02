The `has_modern_openssl` test build constraint requires OpenSSL 3.5.0 or newer.
The runner reads the version number from the second word of `openssl version` output.
Prerelease suffixes use the same numeric version threshold as direct compiler test runs.

The runner discovers `// vtest build:` directives and probes runtime dependencies for
compiler sessions. Vet and format sessions check source files regardless of those directives.

Tool subprocess helpers accept literal argument arrays through `TestSession.exec`,
`TestSession.system_args`, and `build_v_args_failed`. Pass each path and option as
a separate element. The command string versions are deprecated with migration hints.

Each selected test gets its own temporary folder. If the runner cannot create that folder,
it reports a failed test with the path and filesystem error, and skips compilation for that file.

By default, `v test` keeps the V3 module cache under the incoming `VTMP` folder and exports
that location as `V3CACHE` before creating the session's nested temporary folder. Nested and
later sessions reuse that cache. Successful session cleanup removes the session folder while
leaving the shared cache available for subsequent runs.

An existing nonempty `V3CACHE` takes precedence, even with `V3_TEST_ISOLATE_CACHE=1`.
To isolate a session's cache, leave `V3CACHE` unset and set `V3_TEST_ISOLATE_CACHE=1`.
The compiler then uses an isolated cache inside the session's temporary folder.

In strict V3 mode, `v test` and `v test-self` apply `VFLAGS` to test compilation and clear
it from the test program's environment. Nested compiler calls can select their own backend
and C compiler without inheriting the outer test runner's options.

When MemorySanitizer instruments the compiler or the test programs, `v test-self`
balances whole test chunks across shards using the same source-based cost estimates
that order tests within a shard. Tests that launch other programs or build with
`-prod` count for more than small tests. In the instrumented compiler suite, each unit also
counts the cost of compiling large network or compiler imports once. Tests that invoke V
with `-autofree`, `-ownership`, `--ownership` or `-downership` share one shard.
Before the tests start, `v test-self -msan-compiler` builds
the ownership compiler that those tests delegate to, so that no test spends its own time limit
on that build, and the scheduler still starts a short probe early.

Parallel vet and format sessions start batches with more source bytes first.
The runner reads file sizes from filesystem metadata for this ordering.

Concurrent test compilations share the available CPUs, including Linux cgroup CPU quotas.
Each compiler receives a process-local `VJOBS` limit: available CPUs divided by test workers,
rounded down to at least one and capped by the original `VJOBS` setting. For example, three
tests running together on a three-CPU runner each get one compiler worker. Fewer selected
tests or a memory-limited worker count leave more CPUs available per compilation.
Test programs keep the original environment and runtime parallelism. Formatting and vetting
keep their existing settings. So do `-stats` sessions, where the compiler launches the test program.
`--changed`, `--changed-path` and `--cache` compute the dependency cones of the tests side by side,
with as many compilers at once as there are test workers.

Resume records replace the previous record only after the new contents are complete.
On Windows, saving retries temporary sharing errors for about half a second. A refused
replacement preserves the previous record and reports a failed test.

`-seed <u64|random>` fixes the seed of a session; `VTEST_SEED` is the fallback, and the
option wins when both are given. `random` or `0` draws one seed for the whole session.
The runner exports `VTEST_SEED` to every test process, so a fuzz test repeats its input,
and keeps a drawn seed in `VTEST_RESUME_DIR`, so retries and resumed runs reuse it. A
failure and a `-stats` session print `seed: <n> (rerun with -seed <n>)`. Without a seed,
nothing is exported and nothing is drawn.
