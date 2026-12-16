# Native backend benchmarks

This directory holds the portable workload suite used to compare V's backends:
the C backend with pinned gcc/clang/tcc, and the native `amd64`/`arm64`
backends. The harness is `cmd/tools/vnativebench.v`.

The suite answers two questions:

1. **Cross-backend quality** - how close is native codegen to a mature C
   compiler on the same V source?
2. **Longitudinal regression** - did a change make generated code worse than a
   stored baseline?

Instruction counts alone are a weak proxy. Reports carry wall time, retired
instructions, cache and branch misses, IPC, code size and register allocation
statistics together, and say explicitly which numbers are simulated.

## Layout

```
bench/native/
  README.md          this protocol
  manifest.json      workload list, file paths and size arguments
  workloads/*.v      one standalone V program per workload
```

Every workload:

- is `module main` with stdlib imports only;
- is deterministic (fixed seed and inputs);
- reads an integer size from `os.args[1]`, defaulting to a small size;
- prints exactly one `checksum=<u64>` line, computed from the results, so that
  dead-code elimination cannot hide work;
- does not time itself; the harness measures from outside.

## Running

```sh
# default backends for the host, small size, 5 runs
v run cmd/tools/vnativebench.v

# compare the C backend at -O2 against the native amd64 backend
v run cmd/tools/vnativebench.v \
  --backends c:gcc:o2,amd64:prod --baseline c:gcc:o2 \
  --metrics time,size,instructions,cache,branch \
  --json results.json --md report.md

# list the workloads
v run cmd/tools/vnativebench.v --list
```

`--size` accepts `small`, `large` or a literal integer passed to every
workload. `--runs` and `--warmup` control the timing protocol.

## Backend specs

| Spec | Meaning |
| --- | --- |
| `c` | C backend with V's default C compiler |
| `c:gcc` | C backend with gcc |
| `c:gcc:prod` | gcc with V's `-prod` flags |
| `c:gcc:o2` | gcc with `-cflags -O2` |
| `amd64` / `arm64` | native backend, with an optional `:prod` profile |

Unsupported backends are reported as skipped with a reason instead of failing
the run. The `amd64` backend targets Linux amd64; the `arm64` backend targets
arm64 Linux and macOS.

## Metrics

| Metric | Source |
| --- | --- |
| `time` | monotonic clock around the workload |
| `size` | `size`, `objdump -h` code sections, or the file size as a fallback |
| `instructions` | valgrind callgrind, `perf`, or the platform rusage counter |
| `cache`, `branch` | valgrind cachegrind (simulated) or `perf` |
| `ipc` | derived from `perf` cycles and instructions |
| `regalloc` | compiler-emitted statistics (follow-up work) |

Valgrind numbers are simulations and are labelled as such in every report.
GitHub-hosted runners generally expose no performance counters, so `perf` is a
local or self-hosted option; the deterministic CI lane uses valgrind, code size
and register allocation statistics.

## Statistical protocol

- One warmup per role before any measured series.
- Alternating round-robin execution of all variants, so thermal drift and
  background load hit every variant equally.
- Report the median, the interquartile range and a bootstrap 95% confidence
  interval of the median.
- Aggregate per-workload speedups with the **geometric mean** and its bootstrap
  confidence interval. Never use the arithmetic mean of ratios.
- Preserve raw samples, input hashes, commands and the CPU/kernel/toolchain
  versions with every report.
- Deterministic metrics (instructions, code size) are reported exactly. Timing
  claims include a minimum detectable effect and are advisory in CI.

## Adding a workload

1. Add `workloads/<name>.v` following the contract above.
2. Add an entry to `manifest.json` with `name`, `file`, `small` and `large`.
3. Run `v run cmd/tools/vnativebench.v --list` and one timing run.
