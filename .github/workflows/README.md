# GitHub Actions CI policy

This directory contains the GitHub Actions workflows for the V repository.

V is tested on several operating systems, CPU architectures, containers, and C
compilers. Runner selection should therefore be intentional: use stable runner
images where reproducibility matters, and use newer runner images where the goal is
early compatibility feedback.


## Master push gate

`ci_master.yml` runs Linux-only suites. After Linux bootstrap, preflight checks the CI
helpers while selecting suites, and publishes the selection after the checks pass.
Preflight keeps full Git history and checks out only the directories its helpers read.
`gen_vc_ci.yml` then generates and checks `v.c` and `v_win.c`, even for documentation-only
changes and empty diffs. It also owns VC publishing while the Actions publisher is enabled.

`ci_master_portability.yml` calls the same gate for the macOS, Windows, Termux and
mixed-platform suites. Its preflight runs on Ubuntu ARM64. The validation job
prepares bundled TCC when it uses the shared compiler, then generates and checks
both C snapshots for the lane's commit.
Platform bootstraps and Windows bootstrap contracts run in parallel. Dedicated
platform suites require the corresponding bootstrap, and Windows suites also
require the contracts. Mixed suites wait for the bootstraps of their platforms; their
jobs never build V. The `cleancode` job runs `test-cleancode` and `test-fmt` once per lane, on
Linux and macOS. No job waits for it, so that a file that is not formatted fails the run without
skipping the suites. On Windows, `sanitize-address-msvc` and the TinyCC job check all files.

Linux, portability, and the MemorySanitizer compiler suite each keep one active
run and the latest pending push. A new push replaces an older pending push while
the active run finishes. The MemorySanitizer compiler suite runs within the
portability workflow and has its own queue, so a queued macOS or Windows worker
can delay portability while Linux and MemorySanitizer continue on later commits.
Within the portability run, a failed bootstrap group fails the run and the suites
that depend on that group. Other groups can finish their tests.

The MemorySanitizer compiler suite runs one test shard per job across two jobs.
Each job keeps a single queue of test batches and continues testing if a batch fails.
All example builds share a third runner.

`ci_master_status.yml` creates a commit check on each master push while the
suite lanes wait in their queues. Its reporting job runs on `ubuntu-slim`, publishes the
`Master CI suites` commit status and refreshes it when either lane completes.
The status stays pending until both lanes finish and succeeds when both pass.
The tested-commit marker and the Linux lane's no-op compiler prerequisite also use `ubuntu-slim`.

Existing suites are called as reusable workflows via `workflow_call`, with
eight small, formerly standalone checks inlined in the caller to respect
GitHub Actions' 50-unique-reusable-workflow limit. Original ordered path
filters and lane assignments live in `ci_gate_filters/*.json`. Each lane selects
changes since its last finished ancestor run that passed its bootstrap and VC
gates, including changes from intervening pushes whose gates did not succeed.
If the newest completed runs lack a usable baseline, the gate can look past a
full page of cancellations by fetching successful and failed runs directly.
An unavailable diff runs every suite in the lane.
The gate validator rejects newly added direct-push suites that would bypass
this dependency. The independent status reporter only reads workflow results
and publishes the commit status.

When adding or changing a master-push suite, update the caller and path
manifest together. Scheduled, manually dispatched and pull-request workflows
retain their independent existing triggers; their non-push invocations are
not part of this master-push gate.

## Optimized test compilers

Ordinary test jobs use `.github/actions/setup-v` to install a compiler built with
`v self -prod`. This optimizes the compiler itself. Each job's `VFLAGS`, C compiler,
sanitizer flags and debug/release test variants still control the programs under test.

The bootstrap workflow produces and checks compilers for Linux x64, macOS ARM64,
Windows x64, Termux ARM64 and Termux x64. It also checks one for macOS x64, next to the other
bootstrap steps, but does not share it, since no job runs tests there. Linux is built
on Ubuntu 22.04 so the binary also runs on the newer glibc runners. Termux uses Clang inside the
official `termux/termux-docker` images on matching native ARM64 and x64 runners. Each Termux
producer runs a sample program and rebuilds the compiler before uploading its binary.
Every suite waits for the producers of its platforms. A CI master job that finds no compiler
of its commit and platform fails in its setup: it does not build one.

The Windows producer creates a private tool cache before building V: hosted Windows runners
can reject the ownership of the default cache. The cache helper also sets a short `VTMP` path
for nested compiler objects.

`CI master` gets its Linux compiler from `bootstrap-linux`. The portability lane does not run
that job; `vprod-linux` builds the compiler there, without the bootstrap tests, for the Linux jobs
of the tools, sanitizer and other suites. Clang compiles the external VC snapshot. The second
bootstrap compiler builds the optimized compiler with up to three parallel C workers. The job
warms the module cache with the optimized compiler and verifies that it can rebuild V.
If the parallel build fails, the producer exports a C project and compiles it after V exits to
reduce peak memory. If the producer fails, those jobs fail.

The Linux bootstrap producer uses the same three-worker parallel production build and
`-O2` shared test drivers. Its bootstrap chains, update checks, production self-check and
formatting checks still run before it publishes the compiler.

Each producer uploads a seven-day artifact named `vprod-<platform>-<full-commit-sha>`.
It contains `<full-commit-sha>-<platform>` and its `.sha256` checksum. The setup action
uses these artifacts within the same workflow run and verifies their checksum,
checkout commit and platform before installing them as `v` or `v.exe`. Rerunning a
producer replaces its workflow artifact. The binaries are available from the `vlang/v`
Actions run page, outside GitHub Releases, and require no additional token or secret.

Shared compilers resolve their standard library from the checkout containing the installed
executable. This supports nested `working-directory` checkouts and compilation from external
project directories. A standalone compiler outside a checkout retains its build-time source
root as a fallback.

After its bootstrap gates and VC generation succeed, each lane removes older
compiler artifacts from completed runs of that lane. Cleanup runs on `ubuntu-slim` and checks
that the current run has a complete replacement set and that each deletion matches the owning run's
exact commit and a platform produced by the lane. Other artifacts, newer runs and
runs still in progress are preserved.
Cleanup reads artifact pages and owning runs in groups of up to four requests. It completes those
reads and rechecks the replacements before pruning.
An older commit's rerun cannot remove newer binaries. Cleanup uses the automatic
`GITHUB_TOKEN` with `actions: write` only in that job; test jobs keep their existing
permissions. Cleanup failure does not block tests, and seven-day expiry bounds retention
when no later successful master gate performs cleanup.

Outside CI master, as in pull request workflows, jobs build an optimized compiler locally. In
CI master, a rerun of a job whose artifact was removed fails: rerun its producer too. Only the
jobs that build a compiler pass `use-prebuilt: false`. A job that checks out another commit than
the run's, as the VC deploy job does with master's tip, builds the compiler of that commit.
Shell-only jobs can call `prepare_v.sh`; set `V_CI_SOURCE_BUILD=1` to ignore a supplied prebuilt
compiler and optionally `V_CI_CC` to choose the optimizing C compiler.
`prepare_v.ps1` provides the corresponding Windows build/install step.
During Unix setup, GitHub Actions registers the repository's JSON problem matchers from the shell.
`V_CI_VPROD_STAGE=generate` (with `V_CI_SOURCE_BUILD=1`) stops after writing the optimized
compiler's C project to `vprod.project`; after `make -C vprod.project` has built `vprod.project/v`,
`V_CI_VPROD_STAGE=install` installs it like a source build.

Termux artifacts use the platform names `termux-arm64` and `termux-x64`. Install their binary
as `v` in a checkout of the matching commit after verifying its `.sha256` checksum, and restore
its executable permission with `chmod +x v`. The normal Termux dependencies (`clang`,
`libexecinfo`, `libgc` and `libgc-static`) are still required. These binaries target Android's
Bionic libc and are separate from the glibc Linux compiler. The setup helper detects Termux
before considering Linux artifacts and only reuses them for a verified 64-bit userland.
The dedicated Termux test workflow still builds from source.

In the tools suites, `tools-freebsd-compiler` and `tools-openbsd-compiler` build the optimized
compiler in a VM like those of the tests, and share it as the artifact `v-tools-<system>-<sha>`:
a VM needs 4 to 6 minutes for the build, more than for most of the test shards.
`tools-docker-ubuntu-musl-compiler` does the same in the Ubuntu musl container, whose glibc is
older than that of the Linux compiler. The test jobs wait for their compiler and never build V.
In Docker CI, `docker-ubuntu-musl-compiler` builds the optimized compiler for the three
`docker-ubuntu-musl` shards, as `v-ubuntu-musl-<sha>`. The first shard also runs the checks that
are not split: formatting, WebAssembly, C++17 and the native SQLite and OpenSSL probes.

In the sanitizer suites, `build-sanitizer-compilers` builds the instrumented compilers of
`undefined-clang`, `undefined-gcc`, `address-gcc` and `address-clang` once for all the jobs of
each, as the artifacts `v-<suite>-linux-x64-<sha>`, and `build-memory-compiler` that of
MemorySanitizer. The jobs that use those compilers wait for their artifacts and verify their
checksums. The four Clang AddressSanitizer shards without GC use the regular shared compiler
to instrument the full `test-self vlib` suite. They can start alongside the instrumented
compiler builds and refresh the APT lists while setting up the compiler and bundled TCC.

The `gcc-linux` and `clang-linux` jobs run Memcheck, which uses a single core, next to their
other steps: `background_task.sh start` launches it, and the last step of the job waits for it,
prints its output and fails if it failed.

Alpine/musl, non-Termux Android and BSD build natively. The QEMU riscv64 and s390x jobs
cross-compile the VC snapshot on the x86 host, then execute it in the target container to
export the bootstrap compiler's C project. The host builds that project with Ubuntu's cross
GCC (for riscv64 with `-mno-relax`, as relaxing the calls of the single C file takes its linker
minutes); the resulting compiler runs in the target container and exports the optimized compiler's
C project for the same host compiler. The host and container use matching Ubuntu releases.
V source processing, compiler version checks and all tests still execute on the target, and
tests still invoke its native C compiler. This avoids running the bootstrap C compilers under
QEMU as well as the final optimized C build. `bootstrap_emulated.sh` rejects the wrong target
architecture or cross compiler, and RISC-V retains its atomic link flags and bundled collector.
Bootstrap, update, prebuilt-release and compiler-under-test checks retain their specific build
recipes; ordinary tests use the optimized
driver. Instrumented compiler builds retain their sanitizer flags and add `-prod`, with `-O2` and
without link-time optimization, which only repeats the work for their single C file. Compiler
self-build checks use separate executables or restore the optimized driver afterward. Setup still
provisions TCC, libgc and bootstrap sources. Source builds on x64 Linux compile the first
stage from `vc` with the bundled TCC, since GCC needs longer to compile it than it runs. If that
bootstrap fails or takes more than 10 minutes, or if `CC` is set, the usual C compiler does.

Compiler CI also sets `V3_TEST_PROD_COMPILER=1` so `test_all.vsh` optimizes the separate
V3 drivers it creates for unit tests and examples. Plain nested compiler builds share that
optimized driver; requests with custom build options still build their own compiler. The Linux
and macOS producers of the compilers build it too, as `<sha>-<platform>-shared-v3`, and one with
`-d ownership` as `<sha>-<platform>-shared-v3-ownership`, in the artifact of the compiler
(`build_test_compilers.sh`). The setup action installs both and names them in
`V3_TEST_UNIT_SHARED_V3`, `V3_TEST_UNIT_SHARED_V3_OWNERSHIP` and `V3_TEST_UNIT_V3_SRC`, so that
`v test` sessions and the unit job use them instead of building V; each unit shard receives a
private copy. Windows sessions still build their own. Compiler unit tests use four runner
groups, each with four workers, for sixteen disjoint shards. The counts are fixed across
runners, and whole test-binary batches stay together. A failed group does not cancel the others.
Each job compiles the harness once and runs it directly so its compiler does not remain resident
during testing. It builds the modules that nearly every unit test compiles, builtin first, with
`test_all.vsh --prepare-unit-cache`; `V3_TEST_UNIT_CACHE` hands that module cache to the shards,
and every batch starts from a copy of it. These jobs use static `--shard i/16` selection;
`--claims` requires a shared filesystem and would ignore that selection. A standalone
Compiler CI dispatch builds and installs its own shared test drivers before running the shards.
Local runs can select another optimizing C compiler with `V3_TEST_PROD_COMPILER_CC`.
The portability producer builds both shared test compilers at Clang `-O2` in V production mode.

Changes to shared compiler setup or the bootstrap workflow select all suites in both lanes, even
when a suite's normal path filter would skip them. Local setup regression checks are
`python3 .github/workflows/prepare_v_test.py` and `python3 cmd/tools/windows_ci_test.py`;
artifact cleanup checks are `python3 .github/workflows/cleanup_vprod_test.py`.

## CI lanes

The main push gate covers `master` and uses path filters to select suites. The
POSIX capture C int ABI and Compiler test suite workflows also run on every `dev` push.
Each new `dev` push cancels their previous runs on the branch.

`compiler_suite_ci.yml` is the only pull request workflow that runs all of `vlib/v/`; for a change
of only `*_d_ownership.v` sources, `select_compiler_tests.py` picks the tests that use that mode.
It first builds the compiler that `-autofree` uses, and stops if that fails.
Workflows for a regression run only its own tests; add the sources that they cover to the paths of
`compiler_suite_ci.yml`. `autofree_ci.yml` is the one job for autofree and ownership regressions:
test discovery leaves them out, so add new ones there. Its steps run three checks at once, so give
the checks of a step separate output files. Set `bootstrap-fallback: 'true'` for the
setup action in pull request jobs that run `./v self` next, which replaces the compiler, or only a
few tests: optimizing the compiler takes 5 to 16 minutes. The input works on Unix and Windows, and
a prebuilt compiler still wins.

The main CI lanes use `github.ref == 'refs/heads/master'` for manual and scheduled
jobs and filter workflow completion triggers to `master`. The POSIX capture workflow
supports direct dispatch from `dev` and path-filtered pull request runs.

Use these lanes when adding, moving, or splitting checks:

| Lane | Trigger | Blocking? | Purpose |
| --- | --- | --- | --- |
| Master push | push to `master` | monitoring | Compiler, formatting, docs, and portability. |
| Dev push | push to `dev` | monitoring | Linux and s390x capture, bootstrap, and compiler tests. |
| Specialized | relevant paths on `master` | monitoring | Domain checks for db, graphics, wasm, or VPM. |
| Scheduled | cron on `master` | no | Periodic portability, ecosystem, and performance sweeps. |
| Manual | dispatch from `master` | no | Focused reruns, release publishing, and recovery. |

When classifying a workflow:

- Route `master` pushes through the main gate. Standalone push workflows list literal
  non-`master` branches.
- Guard manual or scheduled jobs in the main CI lanes with the `master` ref condition,
  including jobs using `always()`.
- Prefer `paths` for workflows that only validate a subsystem, and include the workflow
  file itself in the path list so CI changes are self-tested.
- Keep `workflow_dispatch` on slow or rare-platform workflows so maintainers can rerun
  them directly from `master`.
- Keep broad coverage on `master`, including slow portability and ecosystem checks.

The issue voting information workflow is administrative automation and retains its
`issues` trigger.

Current slow-lane candidates include FreeBSD, OpenBSD, Termux, `riscv64`, `s390x`,
the full sanitizer matrix, and full ecosystem compilation workflows. These checks are
valuable; the policy is to run them where they provide useful signal, not to remove them.

## Runner policy

### General guidance

- Prefer explicit runner versions for important CI lanes.
- Use `ubuntu-latest`, `windows-latest`, or `macos-latest` only when image drift is
  acceptable for that workflow.
- Prefer conservative, reproducible runner choices for release and artifact workflows.
  When a release or artifact workflow intentionally uses `*-latest`, document why.
- Keep platform-specific workflows on the runner version that best matches the
  platform risk being tested.
- Mention the reason in the workflow when a runner version is intentionally older,
  newer, or different from similar workflows.
- When changing a runner image, check whether the workflow depends on bundled tools,
  SDKs, compiler versions, package repositories, or architecture-specific behavior.

### Linux runners

Use a pinned Ubuntu version when the workflow depends on packages, compiler versions,
or distro behavior. This makes failures easier to reproduce and avoids unexpected
changes when GitHub updates `ubuntu-latest`.

Use `ubuntu-latest` for small utility workflows where image drift is low risk, or when
the workflow is intended to track GitHub's current default Linux image.

Examples of reasons to pin Linux runners:

- the workflow installs distro packages with `apt`;
- the workflow validates a specific distro or compiler version;
- the workflow runs release or artifact generation;
- the workflow uses architecture emulation or containers that are sensitive to host
  image changes.

### Windows runners

Windows runner images include different SDKs, toolchains, and bundled compiler
versions. Use an explicit Windows version when a workflow depends on a known MSVC,
MinGW, Windows SDK, or bundled tool layout.

Use different Windows versions only when the coverage difference is intentional. If two
similar workflows use different Windows runner images, document why in the workflow or
in this README.

The Win32 W3, W4, and W5 runners pin exact test inputs and runner hashes. When changing
those inputs, update the ordered manifests, composite hashes, and all three Windows
workflow callers together. Keep backend-state assertions in V so test helpers use
the compiler's current symbol names and integer types. Test C headers must include
fallback definitions for Windows messages missing from TinyCC's bundled headers.
The bootstrap contract checks W5 source hashes, ordered surfaces, test selection,
and all three compiler callers so formatting or type migrations cannot leave stale pins.

Windows compiler jobs create a private tool cache with the runner user as its owner.
The cache uses a short path on the runner's temporary drive so MSVC's nested helper
object paths stay below `MAX_PATH`. `VTMP` uses the same short root so test sessions
and their isolated module caches also fit within the native tools' path limits.
The main jobs verify that a second `v vet` invocation reuses its compiled tool. The TinyCC and
`sanitize-address-msvc` jobs do so before starting `test-cleancode`; the GCC and MSVC jobs only
check that the tools work with their compiler. A cache rejected
because of directory ownership or permissions
would otherwise rebuild the tool for every input until the job times out.

Pkg-config steps run the current compiler's argument-query and compile-time detection
tests. The bootstrap contract also checks that explicit source and test paths in the
Windows workflows exist; archived V1 tests under `vlib/v/legacy_tests` are fixtures.
Direct C compilation checks link V3's native runtime helpers, disable GC and FastC
dependencies, and run the resulting compiler's version command.
Cross-platform C-generation probes select a compiler for their target explicitly;
the Windows job's `VFLAGS` must not select MSVC for macOS output.
Compatibility-compiler installation gives checksum tools a valid null stdin, including
when the parent compiler launches the installer without an input handle. The bootstrap
contract exercises that closed-stdin case.
D3D11 shader fixtures own their SM4 bytecode rather than depending on definitions
from the retired `sokol_gl` renderer. The bootstrap contract validates their DXBC
containers without including that renderer.
The TCC tools step also runs `oldv` shell-command regressions, including native
Windows quoting, variable expansion, loop syntax, and nonzero exit propagation.
Pure V math steps use the `pure_v_math` define and a glob with Windows path
separators. The glob excludes C overrides; the define selects the portable math
test expectations and keeps that build separate from normal C math caches.

### macOS runners

macOS runner names can imply both OS version and CPU architecture. For example, some
workflows intentionally use Apple Silicon runners while others need Intel runners.

Use explicit macOS runner names when architecture matters, especially for release
artifacts, prebuilt binaries, GUI checks, cross-compilation checks, or platform-specific
toolchain behavior.

Avoid switching macOS runners in broad CI changes unless the PR explains the expected
architecture and toolchain impact.

The main macOS CI matrix uses `macos-15` and `macos-26` Apple Silicon runners.
CI lanes previously pinned to `macos-14` now use `macos-15` to retain Apple Silicon
coverage on a supported image. Prebuilt smoke tests select `macos-15` for ARM64 and
`macos-15-intel` for x86_64 so each release archive runs on its native architecture.
GitHub retired macOS 14 images on November 2, 2026; see the
[retirement announcement](https://github.com/actions/runner-images/issues/13518).

### Rare platform and architecture lanes

Workflows for FreeBSD, OpenBSD, Termux, `riscv64`, `s390x`, and similar lanes often
depend on hosted runner behavior plus containers, VMs, or emulation layers. Treat their
runner image as part of the tested environment.

FreeBSD CI example builds run two at a time. They had one worker while two builds
could exhaust the memory of the 8 GiB VM; two of the largest examples, with their C compilers and
the CI script's compiler processes, now need under 4 GiB.

OpenBSD keeps one test worker. Its Clang VM has 12 GiB of memory and an 8 GiB process data
limit; the smaller guest exhausted swap during example and compiler builds. Both OpenBSD
lanes compile their task script once and execute it directly, including its child tasks,
so the V compilers that launch scripts do not retain their arenas during the workloads.
All tasks still run after a failure, and the final status lists every failed task.

Portable compiler snapshots keep signal masks in aligned opaque storage, so the
OpenBSD bootstrap does not need the native SDK's `sigset_t` typedef.

When changing these workflows, keep `workflow_dispatch` available so maintainers can rerun
the lane directly. OpenBSD, s390x, RISC-V, Compiler CI and the Linux/macOS/Windows bootstrap
jobs also allow explicit dispatches on feature branches for validation before merging.

### Updating runner images

Before updating a runner image:

1. Check whether the workflow has comments explaining the current runner.
2. Check related workflows for intentionally different runner versions.
3. Review GitHub's runner image changelog for toolchain, SDK, and package changes.
4. Keep the PR focused on the runner update when possible.
5. Explain the expected impact in the PR body.

If a runner update is needed because GitHub deprecated an image, mention the deprecation
notice or upstream issue in the PR body.

### Current examples

These examples document observed runner choices. They are not a complete workflow
inventory.

| Runner choice | Example use |
| --- | --- |
| `ubuntu-24.04` | Main Linux and container-oriented CI lanes. |
| `ubuntu-22.04` | Some sanitizer, release, and architecture lanes. |
| `windows-2025` | GCC Windows lane and selected Windows checks. |
| `windows-2022` | MSVC and TCC Windows lanes. |
| `windows-11-arm` | Native ARM64 Windows release artifact lane. |
| `macos-15`, `macos-26` | Apple Silicon macOS CI lanes. |
| `macos-15-intel` | Intel macOS bootstrap and release artifact lanes. |
| `*-latest` | Small utility, smoke, or intentionally floating lanes. |

Current release and artifact exceptions that intentionally use floating runners:

- `release_ci.yml` uses `windows-latest` for `v_windows.zip` so the published
  Windows artifact tracks GitHub's current hosted Windows toolchain.
- Its `windows-11-arm` lane builds `v_windows_arm64.zip` with native MSVC tools using
  `cmd/tools/builders/windows_arm64_release.ps1`. The script checks PE architecture
  for the x64 bootstrap and the native ARM64 compiler stages, application smoke test,
  and release tools. The transient x64 bootstrap runs under Windows 11's emulation;
  all shipped binaries are ARM64.
  The ARM64 package uses `-cc msvc` and does not contain the x64 TCC bundle.
  Tags that predate the ARM64 bootstrap script skip this lane and its archive.
- `release_ci.yml` uses `ubuntu-latest` only for the release publishing job; the
  job assembles already-built artifacts and does not compile platform binaries.
- `prebuilt.yml` uses `windows-latest` to smoke-test the published Windows release
  ZIP against GitHub's current hosted Windows image. Its macOS jobs pin the runner
  architecture to match each release ZIP.

## Ecosystem module cache

`make` warms separate core module cache entries for native programs and tests, using
the same compiler and GC flags for both. Keep its C compiler configuration aligned
with the later builds: the macOS GUI jobs select `-cc clang`
before `make`, matching the GUI script. The other app and VPM jobs retain their
default compiler selection. Explicit compiler, debug, and production options use
their own cache configurations, as do different C flags and interface implementations.

`should-compile-all` uses the default C backend for ordinary native examples so they
can link the cached modules. It still selects JS and Wasm for their filename suffixes
and overrides an inherited backend when selecting C examples. An explicit `-b c`
requests a complete C translation unit and bypasses the module cache.

## Apt package cache profiles

Use `.github/actions/cache-apt-packages-action` with the smallest profile that covers
the packages a job installs. Smaller profiles reduce cache restore time, cache size,
and accidental coupling between unrelated workflows.

Available profiles:

| Profile | Use for |
| --- | --- |
| `common` | General compiler/tooling jobs that need common command-line packages. |
| `docs` | Markdown checks that compile examples using docs, db, SSL, X11, or graphics deps. |
| `db` | Jobs that need PostgreSQL, SQLite, or database development headers. |
| `graphics` | Jobs that compile or run graphical, X11, OpenGL, or font-related examples. |
| `sdl` | SDL-based workflows such as games or multimedia examples. |
| `sanitizers` | Sanitizer jobs that need compiler, valgrind, db, and graphics deps. |
| `full` | Compatibility default for jobs not migrated to a narrower profile yet. |

When migrating a workflow, keep the job's explicit install step until CI proves the
profile is sufficient. The cache action speeds up installs; it should not hide which
packages the workflow actually needs.

The action refreshes the APT package lists and keys the cache on the archive names
and hashes APT selects. It verifies the restored `.deb` files against those lists,
then installs the profile with APT on every run. APT fetches any missing archives and
runs package configuration on the current runner.

## MemorySanitizer dependencies

MemorySanitizer jobs use `ubuntu-24.04` and its default Clang 18 toolchain for
instrumented V compilers, instrumented tests, and the private database libraries.
Ubuntu 22.04's Clang 14 runtime
lacks the `stat64`/`lstat64` interceptors needed by SQLite's large-file pathname
checks. Even an instrumented SQLite library then sees stale shadow memory after
a successful `lstat64` call when opening a database on disk. Clang 18 supplies
these interceptors, preserving the normal disk-path and symbolic-link checks.
The AddressSanitizer and UndefinedBehaviorSanitizer jobs stay on `ubuntu-22.04`.
MemorySanitizer refreshes its APT package lists with the shared mirror fallback and skips translated
package descriptions and the hosted runner's dedicated Microsoft product feed. Its dependencies
come from Ubuntu. The shards start the refresh after checkout, alongside compiler setup. Package
resolution waits for the refresh to finish. The archive and security DNS checks run in parallel.
If a regional mirror reports an index connection failure or an HTTP error for a missing index,
timeout, rate limit, or unavailable server, the refresh retries with that mirror last when an
alternate is available. The first regional refresh uses a 15-second idle timeout for HTTP and
HTTPS and leaves retries to the refresh helper. The same errors from the canonical Ubuntu
archives trigger the signed fallback mirror.
The mirror check samples up to 512 KiB of a package index, including when a mirror ignores the
range request. Each probe allows three seconds to connect and stops after three seconds below one
byte per second. An active probe gets up to eight seconds. A regional mirror that already comes
last needs no speed check.
MemorySanitizer cache restores have a one-minute step timeout covering lookup, download, and
extraction. The job can download or rebuild any missing inputs.
MemorySanitizer caches downloads by architecture, the requested packages, and the SHA-256 hashes
from the APT lists. When the plan changes, the cache prefers an earlier plan with the same
requested packages before trying other plans for the Ubuntu release and architecture. The job
verifies the checksums of the archives in the current plan, discards other restored packages, and
uses up to three APT workers to prefetch missing archives by URI and SHA-256 hash. The largest
archives start first. A worker that hits an error stops taking new archives while the other
workers continue. APT gives idle HTTP and HTTPS connections 12 seconds, including when only one
archive is missing. A single active transfer gets up to one minute. Several transfers share a
25-second deadline, after which the normal APT download handles any remaining packages. APT can
resume partial files from interrupted prefetches and verifies the complete archive.
When the regional mirror is preferred and an alternate is available, APT gets one minute for the
first index refresh and one minute total for parallel and serial package prefetch. The serial
prefetch leaves retries to the normal install.
When an alternate is configured, the job moves the regional mirror last if two workers hit a
deadline or report a mirror error, if one does and no archive completes, or if the last archive
reports a mirror error. Mirror errors include connection failures and HTTP errors for missing
archives, timeouts, rate limits, and unavailable mirrors. If one regional download remains,
the job checks its average transfer rate after 12 seconds and every three seconds after that.
It can switch mirrors when the rate is below 128 KiB/s and more than 10 seconds of download
remains at that rate. A failed serial prefetch or an expired regional budget also triggers
this fallback.
Serial prefetch and final installation give idle HTTP and HTTPS connections 15 seconds before APT
retries or tries another mirror. Active connections can keep downloading.
The compiler and example shards skip the post-install `needrestart` service scan. Their tests
launch fresh processes after APT installs the packages.
After APT installs the packages, compiler shard 0 and example shard 0 upload their respective
shared package caches. Library shards save their own package plans because Valgrind selection
can vary by shard. All shards can restore APT caches. Package and instrumented library uploads
run alongside test setup or execution and have a two-minute timeout.
The package plan skips APT recommendations such as GDB and documentation. Clang's MSan runtime
is requested explicitly, and Valgrind still depends on the libc debug symbols. The library-test
shards also install the native library build tools.

The MemorySanitizer compiler suite in CI master portability selects paths using its last successful
ancestor, even while the rest of that portability run is pending. The path check runs on
`ubuntu-slim` and lists candidate compiler artifacts during checkout. If that lookup is unavailable,
the selector queries GitHub again. It checks the run metadata and the required job results in
parallel. If the newest candidate fails validation, it checks up to three older runs at a time
and considers the results in their original order. The selector stops retrying or fetching job
pages when either the metadata or the job results rule out a candidate. If GitHub reports that a
candidate's run or jobs cannot be found, the selector continues to older candidates. Once it
verifies a baseline, older lookups stop as well.
API requests have a five-second connection and read timeout. The selector checks out 128 commits
and fetches up to 1,001 if a passing candidate or its comparison needs older history. It runs the
suite when no tested range can be verified within 45 seconds or the range exceeds 1,000 commits.
Path selection reads Git trees without fetching file contents for rename detection. A move
reports both the old and new paths.
The producer prepares a shallow partial VC checkout and looks up the VC revision in parallel
while checking out V. It keeps the Git metadata for a later cache miss when the partial checkout
succeeds and uses the direct lookup as a fallback.
The Clang bootstrap cache key covers the source available in the sparse checkout, the VC revision,
the build options, and the installed toolchain. Edits to excluded tests can reuse the build.
The producer verifies the cached binary before use and saves a new entry only when the fetched VC
matches the cache key. On a cache miss or failed validation it fetches `vc/v.c` and bootstraps V
with Clang.
The snapshot checkout reuses the prepared Git metadata when available. It tries the raw endpoint
for the Linux snapshot first and verifies the downloaded file against the Git blob ID. The verified
file stays in the worktree for the bootstrap build. The raw download and the single-file Git
fallback each have a 30-second deadline. The raw download gives way to Git after 15 seconds
below 16 KiB/s. The full shallow checkout and normal checkout are available if neither
single-file transfer succeeds.
Retrying the metadata checkout has a 10-second deadline. The full shallow checkout and the
normal checkout each have a 60-second deadline and install their results only after success.
Git aborts a VC transfer that stays below one byte per second for 15 seconds. Clang builds the C
snapshot, and the second bootstrap compiler builds V with MemorySanitizer.
The TCC download and compatibility probe run alongside the bootstrap and instrumented compiler
build. The producer waits for TCC before packaging the bundle for the tests.
Standalone Sanitized CI uses the same bootstrap. The other Linux sanitizers and VC validation start
when the shared Linux compiler is ready. The Windows sanitizer checks wait for VC validation and
their compiler.
The producer uses four Clang workers to compile V at `-O2` with V's production mode enabled.
It includes the AMD64 backend so the freestanding probes can use the instrumented compiler
directly. LLD 18 links the compiler. The producer publishes it with bundled TCC and a
checksum for two compiler test shards and one example build job.
After the instrumented compiler builds, the optional bootstrap cache upload runs alongside
artifact staging and publication, with a one-minute limit.
The producer streams the compiler and TCC into one Zstandard archive using four compression
workers and a 16 MiB window for long-distance matches. The shards download it into the runner's
temporary directory while checking out the source. APT refreshes its indexes and resolves
dependencies while the download finishes. The shards verify and unpack the archive alongside
the APT cache restore, then start preparing `vtest-self` or `vbuild-examples`. Package prefetch
starts once the compiler is installed and the cache restore finishes. APT waits for tool
preparation before installing packages. The test commands then select their files with the
installed dependencies available.
The compiler test shards use three workers each. The examples job uses four workers and
one queue for the ordinary builds, followed by the live hot-reload builds. If an ordinary
build fails, the job finishes the ordinary queue, then checks the hot-reload examples separately
and returns the original failure. The examples job restores native C objects from earlier runs
for the same toolchain. Library and example jobs discard incomplete native object
restores and compile the objects they need. V checks the current inputs before using a restored
object and keeps dependency manifests on the current runner. Optional native object uploads
after library tests and example builds have a two-minute timeout.
The compiler test shards install the SQLite CLI for ORM tests. Both sets of shards install the
OpenGL and X11 development packages. The example shards also install FreeType, ALSA and the
PostgreSQL client headers. The broader sanitizer suites also install the PostgreSQL server.

The `memory-clang` self tests split the full `vlib` suite across five runners, with three workers
per runner. The shards add the checkout to the runner's PATH, report Clang directly, and can
start while the instrumented compilers are building. With a shared compiler, they prepare bundled
TCC and skip the bootstrap sources and plain module warmup. The portability shards download the
shared compiler and TCC in parallel, and retry with the named compiler artifact if the combined
download fails. Each shard checks the TCC checksum and runs a small program
with TCC and Boehm before using it. If the bundle is missing or unusable, the shard fetches TCC
directly. The shards compile the library tests with
MemorySanitizer and link the test executables with the runner's LLD 18. The producer runs the module
cache check. The library shards refresh the APT lists while the test runner checks which shard
contains the Valgrind test. They install Valgrind on that shard and when the test listing fails.
The other sanitizer suites install it with the runtime packages.
Each shard restores native C objects while preparing its instrumented libraries. It prefers its
own cache and falls back to another shard's cache for the same toolchain. It waits for the restore
before testing. V recomputes object keys from the current inputs before reuse. Dependency manifests
stay local. A successful test run that changes the object list saves a new cache entry.
The shards reuse cached libpq, SQLite and FreeType builds when the architecture, runner image,
Clang version, library package fingerprint and absolute install paths match. The native test
object cache also includes Valgrind and its detached glibc debug symbols. Both caches include
the glibc runtime and development package versions.
The job discards partial files left by an unsuccessful cache restore and checks each restored
library's build recipe and instrumentation. GNU Make rebuilds missing or changed libraries with
one shared four-worker limit. A libpq-only rebuild tries the grouped source cache after a clean
miss on its individual cache. If that first restore fails or times out, the builder downloads
the pinned archive directly. SQLite and FreeType restore their individual source caches in parallel
when their archives are missing from the grouped restore or fail checksum verification.
Builders verify the pinned checksums before unpacking. Library shard 0 saves the source caches
it uses for a rebuild, with a two-minute upload timeout alongside its tests. Every shard can
restore these caches or download the pinned sources directly.
On a source cache miss, FreeType's first Savannah attempt stops if the rate stays below
16 KiB/s for 15 seconds. It then tries the project's SourceForge mirror. Other attempts stop
after 15 seconds below one byte per second. Interrupted downloads resume when the server
supports it. The full archive must match the pinned checksum, and all attempts share a
three-minute deadline.
Clang emits source line tables for sanitizer stack traces. The SQLite and FreeType builds disable
optimization passes. The libpq build limits inlining and keeps PostgreSQL's per-target flags,
including ARM CRC support. It prefers the runner's LLD 18 for configure probes and the shared
library link when no linker flags were supplied. It generates the catalog, error-code, and
configuration path headers before compiling. It skips the duplicate object
compilation that PostgreSQL uses to track dependencies in incremental builds. The support archives
build alongside libpq's own objects under the shared worker limit. Their instrumentation tracks
writes by `PQconnectdb`. The cache stores the shared library, its headers, and its pkg-config file.
Each shard selects the private libraries through `PKG_CONFIG_PATH` and the libpq
`LD_LIBRARY_PATH`.
The other sanitizer jobs continue using the distribution library. OpenSSL remains a system
dependency, so this does not claim that every external library has MemorySanitizer coverage.

## Release upgrade checks

The upgrade checks in `vup_works.yml` extract release ZIPs with `ditto` on macOS and
`unzip` on Linux. The macOS archives contain symbolic links for their bundled libraries.
All four upgrade scenarios start with a fresh extraction and stop if extraction fails
or the released compiler is missing or not executable.

## Rebuilding release binaries

`Release CI` builds without publishing when its workflow file changes on `master`.
To publish ZIPs for an existing `weekly.*` or `0.*` tag, dispatch the workflow from `master`
and set `release_tag`, for example `weekly.2026.41`. It checks out and verifies that tag,
builds the five original platform archives and, when supported by the tag, Windows ARM64,
and attaches them to the corresponding release. Existing
assets with the same filenames are replaced; release descriptions, names, and prerelease status
are kept. The publishing job runs only after every platform build succeeds, and upload errors
fail it. Tag pushes do not start workflows.

Leaving `release_tag` empty keeps manual runs in build-only mode. A branch named like a
release cannot substitute for the requested tag.

```sh
gh workflow run release_ci.yml --ref master -f release_tag=weekly.2026.41
```

Docker release publishing and prebuilt binary smoke tests are also manual workflows
dispatched from `master`:

```sh
gh workflow run hub_docker_ci.yml --ref master -f tag=weekly.2026.41
gh workflow run prebuilt.yml --ref master
```
