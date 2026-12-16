# Native backend benchmarks

Use `cmd/tools/vnativebench.v` to compare the same V programs across C and native backends.
The harness records elapsed time, checksums and available metrics for each backend.
Save the JSON reports to compare results across revisions.

## Layout

```
bench/native/
  README.md          this protocol
  manifest.json      workload list, file paths and size arguments
  workloads/*.v      one standalone V program per workload
```

Every workload follows these rules.

- is `module main` with stdlib imports only.
- is deterministic (fixed seed and inputs).
- reads an integer size from `os.args[1]`, defaulting to a small size.
- prints exactly one `checksum=<u64>` line, computed from the results, so that
  dead-code elimination cannot hide work.
- leaves timing to the harness.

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
| `instructions` | Valgrind Cachegrind (simulated) or `perf` |
| `cache`, `branch` | valgrind cachegrind (simulated) or `perf` |
| `ipc` | derived from `perf` cycles and instructions |
| `regalloc` | reserved for future compiler statistics |

The report marks simulated measurements. With both tools installed, Cachegrind collects
instructions and misses, and `perf` supplies IPC when requested. Hardware counters may be
unavailable on hosted runners. A missing measurement does not imply a zero count.

## Statistical protocol

- The default is one warmup followed by five measured runs per backend.
- Each round starts with the next backend in the list to spread the effects of thermal drift.
- Timings include process startup. Reports include the median and its bootstrap 95% interval.
- A checksum mismatch with the baseline stops the run. An incomplete baseline contributes no
  speedup ratios. The summary uses a geometric mean of per-workload speedups and a bootstrap
  confidence interval.
- JSON includes raw timing samples, the host, platform, CPU and V version. Record compiler
  flags, input hashes and tool versions separately when publishing a comparison.

## Adding a workload

1. Add `workloads/<name>.v` following the contract above.
2. Add an entry to `manifest.json` with `name`, `file`, `small` and `large`.
3. Run `v run cmd/tools/vnativebench.v --list` and one timing run.
