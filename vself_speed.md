# V self-compilation speed

Every compiler fix must preserve or improve self-compilation efficiency. Agents must compare
retired instructions before and after compiler changes and resolve regressions before merging.
Keep correctness tests and generated-output checks alongside performance measurements.

## Reference benchmark for new comparisons

For the next compiler comparison, use the
[measurement instructions](#measurement-instructions-for-agents) and the
[fixed reference fixture](#current-self-compilation-fixture) below. The reference remains the
`cmd/v`-to-C workload at fixture commit `2d1367e589ed30c03325e586a8ddfd3bc96c8c3d`, run with
`VJOBS=1`. It stops after C generation, before the external C compiler and linker.

The dated result sections are historical records of their stated inputs and commands. The newer
self-host results do not replace that reference:

| Workload | Parsed `.v` lines | Input and output | Use |
| --- | ---: | --- | --- |
| Fixed reference | 559,990 | `cmd/v` to C | New fixed-fixture comparisons |
| 2026-11-03 self-host | 492,696 | `vlib/v/v.v` to an executable | Historical results |
| 2026-11-21 self-host | 505,109 | `vlib/v/v.v` to an executable | Historical results |
| 2027-01-02 self-host | 603,112 | `vlib/v/v.v` to an executable | Historical results |

The self-host command, `./v3 -nocache -building-v -o v4 -v v.v`, runs from `vlib/v` and includes
the external C compilation; those reports also use their own worker settings. Their instruction
totals and normalized scores must not be compared with the fixed reference's
**50,399,100,000-instruction target**. That target is 90,000 instructions/line multiplied by the
reference's 559,990 parsed lines, and applies only to that fixture and workload.

To adopt a different reference, record its commit, content manifest, command, parsed-file list,
and line count, and establish a new matched baseline. Do not infer a replacement fixture from
the date of a result or copy a historical denominator into a new run.

## Stages outside tcc, retired instructions, 2027-01-02

The request was for the self-host command, the second line of

```sh
cd vlib/v && ../../v -gc none -prealloc -prod -o v3 v.v
./v3 -nocache -building-v -o v4 -v v.v
```

with every stage other than `tcc` 15% faster, measured in retired instructions because the host
was under heavy load (load average 60 to 150 on 18 cores). **The stages outside `tcc` together
retire 17.55% fewer instructions. Parse, markused and finalize pass 15% on their own; check,
transform and cgen do not.** Against master `aad8456a89d009165b2eb2b8b42d568c7eb46f3b`, ten
alternating pairs, the candidate lower in 10 of 10:

| Stage, median G instructions | Before | After | Change | Pairs worse |
| --- | ---: | ---: | ---: | ---: |
| parse setup, parse .v, resolve imports | 8.168 | 4.925 | -39.71% | 0/10 |
| check | 11.988 | 10.852 | -9.48% | 0/10 |
| markused | 3.923 | 2.982 | -24.00% | 0/10 |
| transform | 10.938 | 9.720 | -11.14% | 0/10 |
| finalize | 0.728 | 0.004 | -99.45% | 0/10 |
| cgen | 10.536 | 9.734 | -7.61% | 0/10 |
| All stages except tcc | 46.314 | 38.188 | -17.55% | 0/10 |
| tcc | 0.281 | 0.268 | -4.46% | 0/10 |

| Median metric, whole process | Before | After |
| --- | ---: | ---: |
| Retired instructions | 46,629,120,670.5 | 38,490,954,611.5 |
| Parsed physical source lines | 603,112 | 603,112 |
| Retired instructions/parsed line | 77,314.20 | 63,820.57 |
| Peak memory footprint, MB | 1,290 | 1,018 |
| Page reclaims | 166,700 | 138,090 |
| Elapsed time on the loaded host, s | 2.40 | 1.96 |

The stage numbers are the `-show-instructions` column of `-v`, which counts every thread of the
process over the wall window of the stage. The median paired difference outside `tcc` is
`-8.047 G`; the minima are 46.094 G and 38.062 G.

What changed, largest first:

- **Parse.** The wave parsed ahead of the import graph was dropped and parsed again for 442 of 758
  files, because the predicted import list lacked `v.embed_file`, which the driver adds for files
  using `$embed_file`. The prediction now includes it. Declarations are walked for type
  associations only when one can apply.
- **Finalize and check.** The FFI lifetime scan over every call site ran twice per build, once in
  the check and once in finalize. It now runs only when a declaration carries `@[nonnull]`, which
  also removes most of the peak memory difference. The lanes that follow pass 2 sleep on a
  semaphore instead of polling. The body check keeps per-callee facts in a memo, reads the source
  text of the checked file once, and settles a declared type spelling once per file.
- **Markused.** Two root lookups no longer visit every declaration, the runtime-helper scan asks
  each type spelling once, bodies are collected in eight pieces per checker fork, and the
  preparation of the transformer that runs in this window skips per-call probes that cannot apply.
- **Transform.** The self-host escape walk runs for 1,959 of 19,202 function bodies instead of
  10,117: a body that can only mark caller storage is skipped, and the prescreen follows the
  position a value flows to. The 161 heap promotions are the same. Heap-storage marks are saved as
  lists, and the static method names are listed once for the stage.
- **Cgen.** The parent index is built before the body workers start, a run of bodies keeps the
  name memo of each file, and a body job holds four chunks instead of sixteen, which cuts the
  worker setups per compile from 327 to 111.

Generated C is byte-identical to master's for the self-host build at the default worker count
(five runs) and with `VJOBS=1`, `2` and `4`. For 3,039 other programs (every `_test.v` under
`vlib/v/tests` and `examples/*.v`) the C is identical for 3,015 after normalizing the embedded
compiler hash, path and build time; the other 24 need flags and are rejected with the same output
by both compilers. The self-hosted compiler builds and runs `hello_world`.

Both compilers were built with the first command above from matched trees (Apple clang 21.0.0,
profile-guided with LTO, Apple M5 Max). The input of every run is the `vlib/v` directory of the
master commit: **603,112 physical lines in 758 parsed `.v` files**, no `.vh` files. One warmup per
role, alternating AB/BA order, `SOURCE_DATE_EPOCH=0`, a private `VTMP` per role. The raw
`base-*.log`, `cand-*.log` and `.time` samples are in
`/Users/alex/code/v-self15-tools/ab/pgo-final/`.

Three build tiers were used, and they do not agree. A TinyCC-built compiler (369 G per compile)
overstates helper-level changes: five helper-level cgen commits measured -10.6% of the stage
there, -2% with `clang -O3` and -0.5% with the profile-guided LTO build, which already inlines and
orders those paths. Removed scans, passes and repeated derivations carried over at their full
size. Decide with the recipe of the request; use the faster builds only to reject a change.

Left for a next round, in the profile-guided build, per compile:

- `infer_unannotated_expr_type` is reached 804k times from the check, 250k from transform and 142k
  from cgen, with 262k and 158k repeats in the first two; transform never arms the per-body
  resolve memo.
- Cgen derives callee facts per call node: about 1.2 G over 221k calls (`declared_call_return_type`,
  `direct_call_name_for_call_node`, `fn_value_call_param_types`, `mut_receiver_arg_wants_addr`).
  A table of declaration-only facts per resolved callee, built before the pool, would replace them.
- `Node.name_id()` interns the name text on every call; storing the id at parse time needs a free
  `u32` in the 56-byte node.
- The remaining escape walks start from `&` in a flow position (733 bodies), fixed-array reference
  arguments (687) and method calls on a frame value (458); going further means fusing the walk
  into the transform walk or keeping "returns fresh storage" facts per callee.
- The parallel path costs 6 to 9% more instructions than `VJOBS=1` in check, transform and cgen.

## Stages outside tcc and peak memory, 2026-11-21

The request was for the self-host command, the second line of

```sh
cd vlib/v && ../../v -gc none -prealloc -prod -o v3 v.v
./v3 -nocache -building-v -o v4 -v v.v
```

the stages other than `tcc` in at most 600 ms where a busy host measured 848 ms (about -30%), and
20% less peak memory. **The memory limit is met. The time limit is not met on a host as busy as
that one**: the stages are 18 to 20% faster at every load measured, which is about 690 ms there.
Against master `ee5b0d6407`, ten alternating pairs each, the candidate faster in 10 of 10:

| Stage wall time, median ms | Before | After | Before, 4 busy processes | After, 4 busy processes |
| --- | ---: | ---: | ---: | ---: |
| parse setup/cache | 11.8 | 3.5 | 14.0 | 4.5 |
| parse .v | 46.7 | 42.0 | 59.3 | 55.3 |
| resolve imports | 17.6 | 8.2 | 22.2 | 10.5 |
| check | 146.8 | 116.9 | 194.9 | 155.2 |
| markused | 80.7 | 31.1 | 101.5 | 37.5 |
| transform | 91.3 | 97.2 | 122.9 | 130.8 |
| cgen | 122.9 | 122.8 | 156.4 | 161.4 |
| C object cache | 3.6 | 1.0 | 4.3 | 1.2 |
| All stages except tcc | 524.9 | 425.5 | 680.7 | 556.9 |
| tcc, for the state of the host | 355.4 | 363.2 | 495.3 | 507.5 |

A third run of an earlier state of the branch, on a host that gave the baseline 819 ms outside tcc
and 598 ms in it (the state of the request), measured 668 ms (-18.5%).

| Median metric, quiet host, 10 pairs | Before | After |
| --- | ---: | ---: |
| Retired instructions | 44,332,709,333 | 42,963,030,204 |
| Parsed physical source lines | 505,109 | 505,109 |
| Retired instructions/parsed line | 87,768.60 | 85,056.95 |
| Peak memory, `peak` column, MB | 1,068 | 852 |
| Peak memory footprint, MiB | 1,046 | 842 |
| Page faults | 100,168 | 109,897 |
| Elapsed time, s | 0.90 | 0.80 |

The median paired instruction difference is `-1.312 G` (-3.09%); no pair regresses. As in the two
sections below the gain is in the critical path, not in the instruction count (sampled, six
alternating pairs; the last commit of the branch, which moves 2.3 ms of unmapping off the main
thread, came after this table):

| Stage | Critical path before, G | After, G | Low-parallel before, G | After, G |
| --- | ---: | ---: | ---: | ---: |
| parse | 0.623 | 0.621 | 0.33 | 0.32 |
| resolve imports | 0.272 | 0.116 | 0.27 | 0.13 |
| check | 1.672 | 1.253 | 1.22 | 0.77 |
| markused | 0.598 | 0.275 | 0.51 | 0.10 |
| transform | 0.960 | 0.993 | 0.33 | 0.32 |
| cgen | 0.889 | 0.874 | 0.39 | 0.25 |

What changed, by stage:

- Parse and imports. Module directories are listed once; the import resolution of a wave, the
  implicit-import scan and the C directive scans run in the worker pool; the kept source texts
  have one copy and the merge leaves no probe caches behind; the merge target is mapped while the
  parse pool runs.
- Check. Pass 2 of collection records its registrations and lanes replay them meanwhile; the
  declaration indexes, the interface receivers and the indexes of the parallel check are built in
  pool phases beside serial work; workers promote their node caches and mark the calls that the
  scan for unhandled Results reads; the cheapest bodies are handed out last in small chunks.
- Markused. The reachability walk keeps its state by declaration number instead of by name; body
  collection runs in queued pieces, largest first, while the main thread seeds the roots; it no
  longer interns the 34 thousand spellings it only probes.
- Transform. The preparation that runs beside markused keeps every prescanned borrow summary,
  builds its indexes on helper threads and no longer makes markused wait.
- C generation. One scan of the tree in `collect_gen_info`; tables, interface implementer queries
  and literal numbering move beside the signature registration; scratch work runs in disposable
  arenas. The stage's instructions and wall time are unchanged: what it saved in preparation it
  spends on copying results out of those arenas.

### Memory

The peak was reached in C generation (1,068 MB) and is now reached in the transform pool phase:

- Arenas that only the transform reads (its preparation and pre-scan arenas, 100 MB) are released
  when C generation starts instead of after it, once a scan has shown that no node names them.
- Parse, check and C generation helpers work in disposable arenas and copy out their results;
  tables are sized once, kept sparse, or kept as ranges (generic parameter letters, the
  visible-mutation index, the merge tables of the transform).
- From the transform stage on the allocator keeps at most 24 MiB of freed arena blocks for reuse
  instead of 256 MiB (`prealloc_block_pool_set_limit`). At the peak 80 to 95 MB of the pool sat
  unused. This is the one change that costs time, because unmapping and mapping in a pool phase
  contends for the address space far beyond its instruction count:

| Kept blocks from transform on, one binary | Peak MB | Page faults | Transform, fastest of 10, ms |
| --- | ---: | ---: | ---: |
| 256 MiB (as before) | 924 | 90.9 k | 91.3 |
| 64 MiB | 886 | 101.9 k | 96.7 |
| 24 MiB (chosen) | 848 | 111.4 k | 96.9 |

  It is why the transform line is 6% slower than before while its critical path is not. Without
  it the peak is 13% lower instead of 20%, and the stages about 1.5% faster.

Generated C is identical to master's for the self-host build at 18, 4, 2 and 1 jobs (five runs at
18) and for 114 example programs; `compiler_errors_test.v` (1882 cases) and the tests of
`vlib/v/types`, `transform`, `gen/c`, `markused`, `parser`, `flat` and `workers` pass.
Two checks found defects that identical C did not:

- ThreadSanitizer reported the first version of the merge-target mapping (an atomic add of zero
  racing with the caller's appends). It now asks the kernel to wire the pages and writes nothing.
  The instrumented compiler reports nothing for the self-host build, `examples/2048` and
  `examples/news_fetcher.v`. `cmd/tools/vdoc` shows, in 1 of 10 runs, the race master already
  has: two transform workers transform one shared struct field default
  (`add_missing_struct_defaults`).
- A build without block recycling (`-d prealloc_no_recycle`: a released arena is unmapped at once)
  crashed in `unused_import_nodes_by_file`: a header made in an arena that was released while the
  checker still pointed to it. Recycling had hidden it. That build now passes for the self-host
  (with identical C) and for `cmd/v`, `vdoc`, `vfmt` and four examples. Run it after any change
  to arena lifetimes.

### What is left after this round

The pool phases of check, markused, transform and C generation are about 60% of the wall time
outside tcc and run at 15 to 18 runnable threads: only fewer instructions shorten them. The rest,
sampled low-parallel work on the main thread:

- Check, 0.77 G: collection's lanes still run with fewer than four threads for 15 ms; constant
  values, struct defaults and top-level statements are checked serially before the pool (0.10 G,
  12 ms); the called-function closure (0.09 G); pool tails (0.16 G).
- Transform, 0.32 G: constants are lowered serially before the pool (0.06 G, moving it changes
  node numbering), the merge and compaction after it (9 ms) and the late bodies (10 ms).
- Parse, 0.32 G: each wave waits for its largest file (14 ms); the serial part of the merge (14 ms).
- C generation, 0.25 G: writing and closing the 37 MB file (7 to 12 ms on a busy host), pool
  tails, the serial part of `collect_gen_info`.
- Memory at the new peak: the transform's per-piece forks (51 MB, of which the fixed tables of
  175 type interners are 23 MB), 47 MB of per-node checker arrays that could be narrower, and
  `flat.Node` itself (64 bytes, 3.29 M nodes).

## Parse and check wall time, 2026-11-10

Follow-up to the section below for the `parse .v`, `resolve imports` and `check` stages of the
self-host command, against master `d59b2d37eb`. No limits were given; the work stopped early
(see "What is left in parse and check"), so these stages are faster but not finished:

| Stage wall time, median ms | Before | After | Pairs faster |
| --- | ---: | ---: | ---: |
| parse .v, quiet host (load 6), 10 pairs | 60.9 | 45.2 | 10/10 |
| resolve imports, quiet host | 16.6 | 18.5 | 0/10 |
| check, quiet host | 171.6 | 148.6 | 10/10 |
| parse .v, 45 busy processes beside it, 30 pairs | 83.9 | 64.7 | 30/30 |
| resolve imports, 45 busy processes | 23.6 | 26.5 | 4/30 |
| check, 45 busy processes | 442.3 | 353.2 | 26/30 |

| Median metric, quiet host, 10 pairs | Before | After |
| --- | ---: | ---: |
| Retired instructions | 42,352,145,195 | 42,137,838,080.5 |
| Parsed physical source lines | 499,071 | 499,071 |
| Retired instructions/parsed line | 84,861.96 | 84,432.55 |
| Peak memory footprint, MiB | 1,042 | 1,018 |
| Elapsed time, s | 0.94 | 0.91 |

Instructions barely move (-0.51%, 4/10 pairs worse): the gain is in the critical path, the sum
over time of instructions divided by runnable threads (8 alternating pairs, quiet host):

| Stage | Instructions, G | Critical path, G | Low-parallel, G |
| --- | ---: | ---: | ---: |
| parse before | 3.85 | 0.778 | 0.65 |
| parse after | 3.85 | 0.525 | 0.31 |
| resolve imports before | 0.24 | 0.241 | 0.24 |
| resolve imports after | 0.27 | 0.258 | 0.26 |
| check before | 12.31 | 2.091 | 1.78 |
| check after | 12.10 | 1.700 | 1.65 |

Before this work 80 to 90% of both stages' critical path was low-parallel. What changed:

- Parse. A file is parsed by one thread, and the compiler's import graph arrives in waves, so
  each wave waited for its largest file (`driver.v` alone for 16 ms, then `transform.v`,
  `cleanc.v` and the checker files for 14 ms). A file of at least half a chunk's byte target is
  now a chunk of its own and starts first. For a compiler build the driver also predicts the
  next wave from the import lines of the current one and parses it in the same pool phases;
  the resolver stays the authority and the parse ahead is dropped unless the wave it reaches is
  exactly the predicted one. That prediction is the 2 ms added to `resolve imports`.
- Check, called-function closure. The set of functions reachable from the selected files was a
  breadth-first walk of 13 rounds, each a small pool phase and a serial merge of string-keyed
  sets. The pool now scans every candidate body once and the walk follows declaration indexes.
- Check, collect. The index, import-line and misspelling scans share two balanced pool batches
  instead of five small ones; the pass-2 signature lanes classify and warm what the collecting
  thread did per function; deprecated symbols and interface implementers are found beside or
  inside existing lanes.

Generated C is identical for the self-host build at 18, 4, 2 and 1 jobs (five runs at 18), for
114 example programs and for `cmd/v`, `vdoc`, `vfmt`, `vpm`, `vtest`, `vrepl` and `tetris` built
as ordinary programs; `compiler_errors_test.v` (1881 cases) and the parser tests pass as before.
ThreadSanitizer found one race introduced here (pool jobs slicing a shared array, which marks
its buffer) and it is fixed: the instrumented compiler reports nothing for the self-host build,
`cmd/v`, `cmd/tools/vdoc`, `examples/2048` and `examples/news_fetcher.v`, three runs each.

### What is left in parse and check

Check is still two thirds low-parallel. By wall time on the collecting thread, quiet host:

- Pass 2 of collect registers every declaration serially: 14 ms, 116 M instructions.
- Tails of the short pool phases (signature lanes, ancillary tables, body pool, clones): 13 ms.
- `check_semantics_opt` before the pool: 4 to 6 ms in `new_check_decl_indexes`, a loop over
  the 60k top-level nodes that reads one cold cache line each, and 2 to 3 ms in
  `prepare_check_name_filters`. The checker has 84 loops over the top-level index; a compact
  per-entry kind table would let most of them skip the node memory.
- Before the body pool: constant values and struct field defaults, 5 ms. After it: the merge
  (symbol interning, type promotion) 4 ms, `warn_unhandled_result_calls` 5 ms, unused imports
  2 ms.
- The body pool itself is balanced; cutting it into finer chunks with larger batches was
  measured and changed neither instructions nor the critical path.
- `resolve imports` lists each module directory twice now (prediction, then resolver).

## Transform and C generation wall time, 2026-11-10

The request was stage wall time: `transform` at most 250 ms and `cgen` at most 220 ms for the
self-host command, measured at about 470 ms and 440 ms on a busy host. **Neither limit is met on
a busy host.** Against master `22d0de2482` the same command now runs:

| Stage wall time, median ms | Before | After | Pairs faster |
| --- | ---: | ---: | ---: |
| transform, quiet host (load 8), 10 pairs | 124.3 | 98.9 | 10/10 |
| cgen, quiet host, 10 pairs | 125.7 | 105.2 | 10/10 |
| transform, 45 busy processes beside it, 40 pairs | 460.3 | 335.0 | 39/40 |
| cgen, 45 busy processes beside it, 40 pairs | 416.9 | 402.3 | 25/40 |

| Median metric, quiet host, 10 pairs | Before | After |
| --- | ---: | ---: |
| Retired instructions | 43,988,418,114 | 42,221,617,152 |
| Parsed physical source lines | 497,332 | 497,332 |
| Retired instructions/parsed line | 88,448.80 | 84,896.24 |
| Peak memory footprint, MiB | 1,029 | 1,039 |
| Elapsed time, s | 0.98 | 0.95 |

The median paired difference is `-1.709 G` (-4.02%); no pair regresses. The serial (`VJOBS=1`)
stages go from 10.98 G to 10.56 G (transform) and from 9.98 G to 9.44 G (cgen).

### Why instructions were the wrong guide here

A stage's wall time is not proportional to its instruction count. Sampling every thread with
per-thread instruction counters showed that about half of each stage's wall time passed while
fewer than four threads were runnable: serial setup before the worker pool starts, serial merges
after it, and the tail of a pool phase in which most workers had finished. The useful measure is
the critical path, the sum over time of instructions divided by runnable threads:

| Stage, 8 alternating pairs, quiet host | Instructions, G | Critical path, G | Low-parallel, G |
| --- | ---: | ---: | ---: |
| transform before | 12.30 | 1.063 | 0.40 |
| transform after | 11.30 | 0.846 | 0.24 |
| cgen before | 10.64 | 1.074 | 0.51 |
| cgen after | 9.71 | 0.825 | 0.33 |

What changed, in order of effect:

- Transform gave every job one static chunk of function bodies. On six fast and twelve slow
  cores, or under load, the chunks finished far apart and the runnable threads decayed from 18
  to 1 over the last third of the phase. A compiler build now cuts the chunks into pieces that
  all threads pull from one queue; the pieces keep the chunk order, so node numbering and the
  generated C are unchanged. The caller merges finished pieces while the pool is still running.
- A piece is transformed as one scratch batch. About 1150 batches, each with a freshly forked
  checker and transformer, cost 8% of the stage's instructions for no memory benefit.
- C generation computed the referenced C structs, the embedded field table, the literal
  numbering, the sparse call-name index and the signature tables on the main thread before any
  function body was generated. They now run inside existing pool phases or beside them.
- Sixteen dynamic body chunks per job instead of thirty-two (2% of the stage's instructions).
- Per-function work: memoized declared return types, call names and per-name facts, cheaper C
  name lookups, a direct answer for bound identifiers and plain literals.

Generated C is identical for the self-host build at 18, 4, 2 and 1 jobs (five runs at 18) and
for 114 example programs; the self-hosted compiler builds and runs `hello_world`.
A ThreadSanitizer build of the compiler reports nothing for the self-host build, `examples/2048`,
`cmd/tools/vdoc` and `examples/news_fetcher.v`, three runs each.

### What is left

- Under heavy load C generation barely improves. Its preparation is about ten short pool phases
  and helper threads; one descheduled worker stalls each of them, so 1.0 G of preparation takes
  as long as the 7.7 G of function bodies (about 190 ms against 177 ms with 45 busy processes).
  Cutting those phases into more pieces than threads did not help: the stall is the wait for a
  preempted thread, not the size of its piece. The fix is one combined pass over the tree that
  feeds all of the scans, followed by one merge.
- Function bodies are 90% of both stages' instructions and their profiles are flat. Measured in
  transform: the escape walk 1.25 G (it marks fixed-array views in 4,841 of 15,411 bodies), type
  queries 1.45 G (38% of the transformer's identifier answers differ from the checker's recorded
  type, so those cannot be substituted), and 1.17 G of tests before a call is known not to be a
  special form. In cgen: about fifty helpers of 0.1 to 0.2 G each.
- The transform prelude still lowers constants serially (about 45 M instructions); moving it
  would change node numbering.

## Profile-driven follow-up, 2026-11-03 (round 2)

The same self-host command retires **3.39% fewer instructions** at the median of ten alternating
pairs against master `0fe95943038a0fd2a5f278f50cb3a4ff4f037291` (which includes the previous
round); the requested 5% was not reached. The median paired difference is `-1.704 G`, **2/10 pairs
regress** (both load spikes in a candidate run), the minima are 44.944 G against 43.282 G, and the
serial (`VJOBS=1`) run goes from 39.96 G to 38.5 G (-3.9%).

| Median metric | Before | After |
| --- | ---: | ---: |
| Retired instructions | 45,394,049,406.5 | 43,857,074,914 |
| Parsed physical source lines | 492,696 | 492,696 |
| Retired instructions/parsed line | 92,133.99 | 89,014.47 |
| Peak memory footprint, MiB | 1,022 | 1,031 |
| Elapsed time, s | 1.33 | 1.25 |

This round was driven by `v -profile`: a production compiler built with `-profile` compiled the
fixed input serially and reported exact call counts per function (3.28 G calls). The counts, not
the instrumented times, chose the work: 83 M map operations, 131 M string comparisons, 30 M
allocations, 130 M bounds-checked array reads, 52 M type-registry entry reads. The changes read
spelling shapes and syntax entries through dense per-id tables, check accessor bounds with one
comparison, copy into fresh string and array storage without pointer guards, memoize the callee's
declared value type and per-name declaration facts, and skip repeated promotion, reachability,
smartcast and resolution lookups in the checker, transformer and C generator.

Generated C is identical for the self-host build and for 114 example programs; the self-hosted
compiler builds and runs `hello_world`. Both compilers use the user's recipe, the same fixed input
tree, one warmup per role and alternating AB/BA order under host load 16-18. The retained
`base-*.out` and `cand-*.out` logs in `/Users/alex/code/v-self6-tools/ab/int2/` agree on the
complete inventory: **492,696 physical lines in 458 parsed `.v` files**, with no `.vh` files.
Both normalized medians divide the exact median instruction totals by that common line count;
warmups are excluded. The table now uses the exact totals from the retained timing samples.

Left for a next round, measured but not changed: after transform the AST has 3.57 M nodes while
the C generator's trusted type cache covers the first 1.88 M, so every transform-created node is
re-resolved from scratch on each query (489k slow resolutions from the C generator, about
1.3 G of `node_type_uncached` in the transformer); the checker's existing per-function resolve
memo could serve them, but the C generator changes scope, binding and smartcast state at 51
sites that would each have to advance the memo's epoch. Also: the transformer's node-type memo
recomputes 705k identical answers after conservative invalidation, `call_info` makes about seven
lookups per call, the reachability walk costs ~1.2 G, markused's three per-body walks ~1.9 G,
and the parallel parse merge ~1.1 G.

## Memory churn and per-area follow-up, 2026-11-03

The user's self-host command, `cd vlib/v && ../../v -gc none -prealloc -prod -o v3 v.v &&
./v3 -nocache -building-v -o v4 -v v.v` (default parallel workers), retires **3.76% fewer
instructions** at the median of ten alternating pairs against master
`a2068ec9092e26b8678515f47617e3a631fc7c08`; the requested 5% was not reached. The median paired
difference is `-1.510 G`, **1/10 pairs regress** (a load spike in one candidate run), and the
minima are 46.442 G against 44.906 G. The serial (`VJOBS=1`) run goes from about 40.9 G to 39.7 G.

| Median metric | Before | After |
| --- | ---: | ---: |
| Retired instructions | 47,197,000,000 | 45,422,000,000 |
| Peak memory footprint, MiB | 1,001 | 1,022 |
| Elapsed time, s | 1.39 | 1.39 |

The kernel's work counts towards the process total on macOS: a first-touch fault of a 16 KB page
costs about 7.8k instructions and an `munmap` about 1.6k per resident page. The baseline mapped
2.9 GB and unmapped 2.3 GB for a 1 GB peak, because the per-thread arena caches held freed blocks
idle while other threads mapped fresh ones. A process-wide pool of freed arena blocks, a plain
build that leaves the arenas freed after cgen to the OS, and the exit handler skipping its unmaps
remove most of that churn (page faults 115k to 93k, mmap+munmap calls 2,900 to 560). The map hash
takes one product per 16 bytes of key. The checker, the C generator and the transformer skip
repeated per-node lookups, size their indexes once, share read-only indexes between parallel
jobs, and answer hot name and type probes from node-indexed memos.

Generated C is identical for the self-host build and for 114 example programs (build hash and
compiler path masked); the self-hosted compiler builds and runs `hello_world`. Both compilers were
built with the user's recipe from the same `vlib/v/v.v`, measured from the same fixed input tree
with one warmup per role, in alternating AB/BA order, with `/usr/bin/time -l` under host load 9-15.
Elapsed time is a contextual measurement under shared host load. The parsed inventory is the same
458 `.v` files in both roles.

Left for a next round: the parallel mode itself costs 2.2 G more than the serial one with two
workers already (parse merge probes per node, two pre-collect passes over every source byte,
per-batch checker forks), the eager parse of every new type spelling into all of its views
(`flat.source_type_syntax_miss`, 1.2% inclusive), the markused fallback inference for
alias-typed parameters (0.6 G), and the 1.69 M transform-created nodes that every later stage
types again under `-building-v`.

## Follow-up optimization, 2026-10-26

The pinned follow-up uses **8.0317% fewer retired instructions**,
exceeding the accepted 7.5% target. This compares baseline
`f7e9ee96c22ca6db47b56d28332e7553715c659f` with measured source revision
`e71269ceddda4651e29b0363cae5f88bda0d4362`. The later integration with upstream
`c2eda292429ae843a501180a9ad32eca7360e380` is validated separately and has not been
remeasured; these numbers do not claim a reduction against that newer base.

The changes reuse immutable node snapshots, type references, and names; defer unnecessary
checker, transform, markused, and C generation queries; and accelerate map, short-string, builder,
and scanner operations. Regression tests cover cache lifetimes, custom map callbacks, overlapping
builder writes, and borrowed storage. No language or CLI behavior change is intended.

| Median metric | Before | After |
| --- | ---: | ---: |
| Retired instructions | 59,509,416,234.5 | 54,729,825,042 |
| Instructions/parsed line | 106,268.71 | 97,733.58 |
| Elapsed time, ms | 15,262.58 | 12,667.81 |
| Peak resident memory, MiB | 1,122.44 | 1,095.13 |
| CPU cycles, billions | 28.2215 | 26.2491 |

One warmup per role precedes ten alternating measured pairs. All 22 runs succeed with exactly one
positive retired-instruction counter each; warmups are excluded. **0/10 pairs regress**. The median
paired instruction difference is `-4,629,942,000.5`.
Elapsed time and cycles are contextual measurements under shared host load, without a controlled
latency claim.

The fixture remains `2d1367e589ed30c03325e586a8ddfd3bc96c8c3d`, with all **8,498 file hashes
unchanged**. Separate verbose inventories match: **559,990 physical lines in 562 parsed `.v`
files**, no `.vh` files. Both roles use the same fixture, executable, and C output paths.
The fixture executable is restored after the comparison.

Both compilers use the same compatible seed, then their own-source self build, then production,
with Apple Clang 21 and **no PGO**. Restore each role to the same build path. Clear inherited
`VFLAGS`, `VEXE`, `LLVM_PROFILE_FILE`, `CC`, `CFLAGS`, and `LDFLAGS`; use the environment below
for `./v -cc /usr/bin/clang -gc none self` and the production build:

```sh
env -u VFLAGS -u VEXE -u LLVM_PROFILE_FILE -u CC -u CFLAGS -u LDFLAGS \
  VJOBS=4 SOURCE_DATE_EPOCH=0 \
  V_MACOS_V3_VHASH=f7e9ee96c22ca6db47b56d28332e7553715c659f \
  ./v -prod -cc /usr/bin/clang -gc none -no-memory-limit -prealloc \
  -compile-backend fastc -nocache -o ./v-perf cmd/v
```

Install each production binary as `./v` in the fixed fixture, then measure serially:

```sh
env -u VFLAGS -u VEXE -u LLVM_PROFILE_FILE -u CC -u CFLAGS -u LDFLAGS \
  VJOBS=1 SOURCE_DATE_EPOCH=0 \
  V_MACOS_V3_VHASH=2d1367e589ed30c03325e586a8ddfd3bc96c8c3d \
  /usr/bin/time -l -o "$run_log" \
  ./v -nocache -gc none -prealloc -compile-backend fastc -building-v \
  -o /Users/alex/code/v-speed-next10-20261025/output.c cmd/v
```

The common seed SHA-256 is
`a17d929dbba4205a49f5fb0e0d178e70b3902b60074478765b37749a4bfb8d6d`.
The baseline production SHA-256 is
`e4e2c6b42f757a99a6159b21ebda12bd15af0aa927aaccd645e1dee762db6369`;
the candidate production SHA-256 is
`5d12d2dd03dab024837cf41d6ef4bd15f3967681f572d7ccf89342cfa0c8bec8`.

Generated C intentionally differs in audited local storage representations. Every sample matches
its approved role output: baseline SHA-256
`35f76ab8160d9172bfced3fea28a4970226b71f3e2da5e8445695c6e3ada8d32`, candidate
`1fcc487b2a39c089dea4e511dd4d14c6878b00e7046acaceef038ddd90c191a3`.
Both outputs pass Clang syntax checks and native linking. Both linked compilers generate
byte-identical second-generation C, SHA-256
`4b3998af7880683073a01a21ff3f726c61f2058e6c933bd8bf7f50838f46cb27`.

Evidence remains under `/Users/alex/code/v-speed-next10-20261025/`:
`c8-integrated-next/final-ten-pair/` contains all raw logs, commands, environment, inventories,
samples, summary, and integrity checks; its sibling build and output directories retain binaries
and generated C. Baseline build records are in `c8-integrated-original/`.
`c9-final-validation/` pins the measured source commit and records 26 passing build/execution
commands, with 70 test-function invocations across final-source and exact-production checks.
Latest-base integration checks are recorded separately in `pr-integration-evidence/` and the
`pr-integration-validation-*` directories. The full suite and `test-all` are skipped at the user's
explicit request. Historical broader validation below belongs to its recorded revisions.

## Upstream integration, 2026-10-25

A fresh comparison of the merged implementation against upstream
`fca9fad345075a468aef230453816841ebd141b7` uses **7.8398% fewer retired
instructions**, preserving the requested 7% improvement. Both compilers use the same self-built
seed and direct `-prod` Apple Clang recipe **without PGO**. This comparison is separate from
the historical C12 PGO result below.

| Median metric | Updated upstream | Merged optimization |
| --- | ---: | ---: |
| Retired instructions | 64,435,580,516.5 | 59,383,971,240 |
| Instructions/parsed line | 115,065.59 | 106,044.70 |
| CPU cycles, billions | 27.1854 | 24.8506 |
| Peak resident memory, MiB | 1,442.68 | 1,122.41 |
| Elapsed time, ms | 8,711.12 | 7,634.60 |

One warmup per role precedes ten alternating measured pairs. All 22 runs exit successfully with
exactly one positive retired-instruction counter and byte-identical generated C. The common C
passes Clang's Objective-C syntax check before the measured pairs. **0/10 pairs regress**;
the median paired instruction difference is `-4,967,599,700`. Elapsed time and cycles are
contextual measurements under shared host load, without a controlled latency claim.

The fixed fixture, all 8,498 tracked file hashes, and the parsed inventory remain unchanged:
**559,990 physical lines in 562 parsed `.v` files**, with no parsed `.vh` files. Both roles run
from the fixture directory using the same executable and output paths. The fixture executable is
restored after measuring. A common `V_MACOS_V3_VHASH` controls only build metadata; both roles use
`SOURCE_DATE_EPOCH=0` and no inherited compiler overrides.

Both production builds use this recipe, outside the measured workload:

```sh
env -u VFLAGS -u VEXE -u LLVM_PROFILE_FILE -u CC -u CFLAGS -u LDFLAGS \
  VJOBS=4 SOURCE_DATE_EPOCH=0 \
  ./v -prod -cc /usr/bin/clang -gc none -no-memory-limit -prealloc \
  -compile-backend fastc -nocache -o ./v-perf cmd/v
```

Each role is installed as `./v` in the fixed fixture directory, then measured serially with:

```sh
env -u VFLAGS -u VEXE -u LLVM_PROFILE_FILE -u CC -u CFLAGS -u LDFLAGS \
  VJOBS=1 SOURCE_DATE_EPOCH=0 \
  V_MACOS_V3_VHASH=2d1367e589ed30c03325e586a8ddfd3bc96c8c3d \
  /usr/bin/time -l -o "$run_log" \
  ./v -nocache -gc none -prealloc -compile-backend fastc -building-v \
  -o /Users/alex/code/v-speed-7pct-20261023/pr-conflicts-20261025/output.c cmd/v
```

The upstream production SHA-256 is
`b9e6b3e0daabe0ae68b86d54e0949b66c244eb731aeb9051d33e27562dcfb922`;
the merged production SHA-256 is
`cfd1597ab0b3d04205424f919ec32220cb57e20f39f5e566c98478a72fbc40ce`.
The common generated C SHA-256 is
`0e690ac8d47aea18e67aa4ae7a929bd6ef6f2df06a42d149853f4a26dd1239be`.

Evidence is retained in `/Users/alex/code/v-speed-7pct-20261023/pr-conflicts-20261025/`:
`upstream-build/` and `merged-build/` record exact sources, seed, flags, toolchain, and binaries;
`measurement/` retains commands, effective environment, inventories, raw logs, all samples,
summary, independent audit, output syntax check, and fixture restoration proof. Two test-only
follow-ups replace deprecated `usize` fixture spellings with `uint`; their exact diffs and passing
reruns are retained in `fixture-uint-followup/`. No assertions or production build inputs change.

## Compiler hot paths, historical C12 focused validation

The corrected C12 production compiler uses **8.0268% fewer retired instructions** on the
fixed self-compilation workload with `VJOBS=1`, meeting the requested 7% improvement.
It uses **85,064.49 instructions per parsed line**. These are fresh measurements of the
exact final production binary; default-worker performance has not been measured for C12.

The comparison baseline is compiler revision `b5bcdbb224752525c0a38aaccd3487a78641e269`.

The changes reuse canonical type references, source spellings, function signatures, and immutable
worker metadata. They avoid repeated declaration walks, name qualification, parameter copies, and
temporary strings in checking, transforms, markused, and C generation. Snapshot, cache lifetime,
recursive lookup, and borrowed-storage tests cover these optimizations. C12 also corrects primitive
type lookup in `checker_tail_stmt.v`, fixing the FastC bootstrap regression found in C11.

The fixture remains commit `2d1367e589ed30c03325e586a8ddfd3bc96c8c3d`: **559,990 physical
lines in 562 parsed `.v` files**, with no parsed `.vh` files. Its 8,498 tracked files match the
original fixture manifest. The SSD restoration has no `.git` directory, which changes five build
metadata literals relative to historical generated C. Within this new comparison, both roles and
all 22 runs produce byte-identical C; that output passes Clang's Objective-C syntax check.

The production build preserves the original compatible seed, production flags, and Apple Clang
toolchain recipe. It reuses the retained canonical merged PGO profile, originally trained with
default and serial workers. C12 does not claim a newly trained profile. An exact copy of the main
compiler input and the existing `-path` option preserve the `c__` and `bench__` profile namespaces.
Imported sources and the baked resource root resolve to `/Users/alex/code/v`; production use does
not require the old RAM source mounts. Distinct build paths and profile reuse are recorded.

One warmup per role precedes ten alternating measured pairs (`AB`, `BA`, and so on). All 22
runs finish successfully, each with exactly one positive retired-instruction counter. Warmups are
excluded from the medians. Separate unmeasured verbose runs verify identical parsed-file hashes
and line counts. The executable, fixture, working directory, input flags, and output path match
between roles; only one benchmark process runs at a time under the measurement lock.

| Median metric | Baseline, VJOBS=1 | C12 production, VJOBS=1 |
| --- | ---: | ---: |
| Retired instructions, billions | 51.7926 | 47.6353 |
| Instructions/parsed line | 92,488.37 | 85,064.49 |
| CPU cycles, billions | 27.0106 | 24.9303 |
| Peak resident memory, MiB | 1,431.49 | 1,111.36 |
| Elapsed seconds | 23.8192 | 20.7233 |

The median paired instruction difference is `-4,203,069,670.0`; **0/10 pairs
regress**. Concurrent tests and other host activity were allowed. Elapsed time and cycles describe
uncontrolled host load and support no controlled latency claim.

At the user's explicit request, `skip full suite create pr`, the full suite was stopped after **297
passed, 7 failed, and 1 skipped out of 305 observed tests** (exit status -15). Of 4,305 scheduled
tests, **4,000 remain unobserved**. The user waived full-suite completion; this result does not
establish a full-suite pass.
All 7 observed failures have independently verified strict-baseline classifications; 7 reuse
disclosed historical baseline replays with fresh input and diagnostic equivalence checks. No new
regressions were found in the observed results; the 4,000 unobserved tests have no such conclusion.
The exact measured Clang production compiler separately passes 1,855 compiler-error cases
(five skipped; 1,860 total), eight define cases, 115 C-generation tests, FastC bootstrap, and
outside-checkout checks, plus reflection, optional-call ABI, and C-name tests in both normal
and preallocated modes (six direct checks).
The measured production binary ran the focused checks and observed full-suite prefix.
After the build and both outside-checkout checks pass, the production artifact is installed
at `./v`. The focused tests, performance comparison, and observed full-suite prefix use that exact
production identity. The installation record retains its predecessor and binds all input proofs.
The frozen source has 9,222 V/VH files and 82 task files: 30 implementation files, 51 tests,
and the type ownership README.
The final changed-file set has 83 files when this performance document is included. No test
expectations are changed to hide a regression.

Production and performance evidence uses the frozen 82-file task source set. The subsequent PR
commit `1d10482791e891852711f332ff84c16bc670ebda` separately removes 119 trace-only lines from nine
new tests. All nine cleaned tests pass with 49 assertions preserved. This test-only follow-up is
validated separately from the frozen production evidence; the final PR contains those cleaned tests.

The measured command, from the fixed fixture directory, is:

```sh
env -u VFLAGS -u VEXE -u LLVM_PROFILE_FILE -u CC -u CFLAGS -u LDFLAGS \
  VJOBS=1 SOURCE_DATE_EPOCH=0 \
  /usr/bin/time -l -o "$run_log" \
  ./v -nocache -gc none -prealloc -compile-backend fastc -building-v \
  -o /Volumes/v-speed-7pct-20261023/fixed-self.c cmd/v
```

The logical output path above links to a physical SSD task file. Outside-checkout validation denies
access to `/Volumes` for the compiler and its child processes. The benchmark preserves the old
output argument for path matching. The fixture's baseline executable is restored after measuring.

The baseline executable SHA-256 is
`ef0a6a621fe4caf10c9e0d6e5f1f95175c3c83849e20e510f8531bf902bdb5d9`;
the measured C12 production executable SHA-256 is
`48bf63d71323b662f3f89205084bec864b15d51e31bd37681fcc0e3e239b25e6`;
the observed full-suite-prefix compiler SHA-256 is
`48bf63d71323b662f3f89205084bec864b15d51e31bd37681fcc0e3e239b25e6`.
The common generated C SHA-256 is
`ee07cbaf2f2293587981aab4f9e14c07a64d1f6ae540d3437af613f9e94aaf90`.
The unchanged fixture manifest SHA-256 is
`f53a9b162657ba667fde1d8a00cd6f59c0f7e6c7f847985894d61189122a2966`.

Evidence is retained under `/Users/alex/code/v-speed-7pct-20261023/`, including:

- `candidate12-final-focused-acceptance-gate.json` and its hash-bound independent audits;
- `candidate12-root-production-installation.json` with exact installed and retained binary hashes;
- `candidate12-final-source-hashes.json` and the complete frozen source proof;
- `candidate12-root-path-production-build/metadata.json`, captured C, flags, and profile hashes;
- `candidate12-root-path-production-confirmed-serial` timing, inventory, output, and summary files;
- the serial output syntax check, focused logs, partial-suite stop proof, and explicit user waiver.

Incomplete attempts and superseded candidates remain separate and are excluded from these
statistics. The following sections are historical comparisons with different compiler baselines.

## Compact semantic type descriptors

`types.Type` is again **16 bytes on 64-bit targets**, down from the tagged-union revision's
72 bytes. Its seven large variants hold references to immutable payloads; the remaining
variants stay inline. Promoted fields, constructors, value equality, semantic hashing, and
owned copies retain their semantics. Shared defaults avoid allocations for empty payloads.
The layout and ownership regression tests are in `vlib/v/types/type_layout_test.v` and the
interner tests. See `vlib/v/types/README.md` for the payload ownership rules.

The combined patch also reduces repeated type, smartcast, source-name, and C-name lookups,
retains bounded transform-helper storage through C generation, and shortens builtin map,
string-search, and small-copy paths. FastC, C, and SSA regression tests cover indirect payload
defaults, promoted initializers, and callback aliases needed by the compact representation.

A fresh comparison against master `5f7d4d09805ebbef64650d7bf275a007c7120e12` used the same
**559,990-line** fixture at `2d1367e589ed30c03325e586a8ddfd3bc96c8c3d`. Both roles used the
same seed, two in-place TCC rebuilds, Apple Clang 21 production builds with `-mcpu=apple-m1`,
and fresh matching PGO profiles trained on this fixture with default and single-worker modes.
The compiler build directories differed; measured executable, input, output, and working-directory
paths matched. The measured candidate combines compact types and hot-path changes in the retained
`compact-v76` source snapshot. Subsequent FastC correctness fixes and master integration, including
atomic cache portability changes, are outside this measurement. The final reviewed revision has
not been benchmarked in that earlier comparison.

One warmup per role preceded ten alternating measured pairs with `VJOBS=1`. All 22 runs
succeeded, each with one positive retired-instruction counter and byte-identical generated C.
The common output passed Apple Clang's Objective-C syntax check with the fixture's include paths.

| Median metric | Master | Compact types and hot-path changes |
| --- | ---: | ---: |
| Retired instructions | 56,454,904,776.5 | 51,480,959,993.5 |
| Instructions/parsed line | 100,814.13 | 91,931.93 |
| CPU cycles, billions | 22.1275 | 21.1105 |
| Peak resident memory, MiB | 1,125.72 | 1,172.06 |
| Elapsed seconds | 7.3736 | 6.9148 |

The candidate used **8.81% fewer instructions**, with **0/10 regressing pairs** and a median
paired difference of `-4,934,100,840.5` instructions. Peak memory increased by about 46 MiB.
Elapsed time and cycles are contextual shared-host measurements, not controlled latency claims.
That comparison did not meet the **90,000 instructions/line target**, which requires
`50,399,100,000` instructions on this unchanged fixture. Keep the fixture and denominator fixed
when checking future changes.

The baseline executable SHA-256 is
`56b5b8210947b185aa7e73585ba33f4df072dabd2d0e5403ed8cbcc7db0e82bd`;
the candidate executable SHA-256 is
`15fc29aa638170d24cd98973f62d7bb5d48dcf638063695462b82a264680dcbe`.
Generated C has SHA-256
`ade8fd366a802bee022b06cdb2d3e5167988f2a918f031f10eb6586f6e50660f`.

Exact build commands, source snapshots, fixture inventories, binary hashes, all raw samples,
and generated-output checks are retained in
`/Users/alex/code/v3-self-90k-artifacts/compact-type-20261021/`.
Use `build.py`, `measure.py`, `baseline-master/metadata.json`,
`compact-v76-standard/metadata.json`, `compact-v76-source/sha256.json`, and
`compact-v76-pr-confirmation{,-metadata,-summary}.json` with their per-run logs.
The current fixture manifest and counting procedure are recorded below. Exploratory variants
are excluded from this comparison and from the patch.

## Why the reported scores differed

The earlier **115,328 -> 95,877 instructions/line** comparison used compiler sources and input
at `257b514a`, Apple Clang 21, and a **560,382-line** fixture. Its two roles were ordinary
production and PGO production builds.

The later **124,706.52** score was an **unprofiled baseline**, not its optimized result.
Homebrew Clang 23 wrote a profile that the selected Apple LLVM 21 merger could not read, so
self-building fell back to an ordinary production build. Fixing that tool lookup gave
**101,502.13** in the same comparison, on the newer **559,990-line** fixture.

Those historical scores changed compiler revision, input, and C toolchain. They must not be
presented as a continuous performance series. A fresh revision check, described below, kept
input and Apple Clang 21 fixed: **97,584.84 -> 105,074.91**, or **7.68% more instructions**.
That comparison confirms a revision-associated increase as well as the reporting error. The
follow-up bisection below locates the main increase at the tagged-union compiler change.

## Recent-commit bisection

The PGO failure was bisected over the eight first-parent commits from `257b514a30` to
`2d1367e589`. The first commit activating the failure is **`2d1367e589` (#30962)**,
which re-enabled automatic Clang PGO for production self-builds. Its parent does not attempt
automatic production PGO; a passing predicate there means no failing attempt, not successful PGO.

The underlying lookup predates that change: `find_llvm_profdata` was introduced in `a75cd076ed`
and searched PATH, then `xcrun`, without consulting the selected C compiler's installation.
With explicit Homebrew Clang 23 and Apple LLVM 21 selected for merging, the producer writes raw
profile format 11 while the merger expects format 10. The merge fails and self-building falls
back to an unprofiled compiler. Apple Clang 21 with its matching merger succeeds.

The bisect predicate compiled each historical, unmodified `vself.v` using one stable compiler.
A small V-driver stand-in built a real Clang 23 instrumented program, and the historical tool
ran it and attempted the real profile merge. This tests tool selection and fallback control flow;
it is not a full compiler self-build at each checkpoint. It reproduces the same format mismatch
as the retained full-build `latest2-before-build.log`. The toolchain lookup fix `8a6e8a32dc`
completed PGO in the same probe, providing a positive control.

Reproduction scripts, the complete Git bisect log, commands, and six checkpoint/control results
are in `/Users/alex/code/v3-self-90k-artifacts/bisect-20261021/`, including
`pgo-bisect.py`, `pgo-predicate.py`, `pgo-bisect.log`, and `pgo-summary.json`.

The instruction-count bisect identifies **`da62dd4bd7` (#29578), "v3: represent sum types as
tagged unions"**, with immediate parent `7940bb1a8e`. This is a separate change from the PGO
activation. Both sides completed PGO with Apple Clang 21 and its matching profile merger.

Each checkpoint was rebuilt twice in place with TCC using a seed compatible with its recursive
type representation. The resulting compiler then built its own instrumented and optimized
production versions with Apple Clang 21 and `-cflags '-mcpu=apple-m1'`. PGO training used the
same unchanged 559,990-line fixture, once with default workers and once with `VJOBS=1`.
This fresh recipe differs from earlier sessions; compare roles within this session rather than
treating their absolute scores as a continuation of earlier tables.

Three exploratory samples per checkpoint located the boundary. A separate confirmation used
one warmup per role and ten alternating measured pairs, with `VJOBS=1` and the same executable,
source, and output paths. The parent was built in a second checkout to overlap C compilation;
its exact build path is recorded. Fixture training and benchmark runs were serialized.

| Median metric | Parent `7940bb1a8e` | Tagged unions `da62dd4bd7` |
| --- | ---: | ---: |
| Retired instructions | 54,270,831,065.5 | 59,248,702,390.5 |
| Instructions/parsed line | 96,913.93 | 105,803.14 |
| CPU cycles, billions | 19.4757 | 21.6487 |
| Peak resident memory, MiB | 1,133.09 | 1,117.53 |
| Elapsed seconds | 5.0598 | 6.1247 |

The tagged-union commit used **9.17% more instructions**, increasing work in **all ten pairs**.
The median paired increase was `4,788,159,580` instructions. All 22 runs succeeded; generated
C was consistent within each role and passed Clang syntax checking. C intentionally differs
between these revisions, which change code generation. Elapsed time and cycles reflect shared
host load. These results attribute the main increase to the commit, not to one isolated hunk.

A separate exploratory control disabled PGO for both production compilers while retaining Apple
Clang 21 and the other build flags. Instructions/line increased from **116,908.51 to 125,334.54**
(*7.21% more*, all three pairs worse). Generated C matched the PGO output for each revision.
This supports a compiler-work increase that persists without PGO; the primary attribution remains
the ten-pair PGO comparison above. Control commands and all eight samples are retained as
`unprofiled-confirmation-*`. A disk-space failure before control measurement was retained and
retried after compressing owned artifacts; see `space-recovery.json`.

A separate verbose hardware-counter diagnostic, after one warmup per role, found approximately
1.97 billion additional instructions in checking, 0.98 billion in transforms, and 1.84 billion
in C generation/finish. Those instrumented runs are excluded from the primary statistics.

The commit changes semantic type handling as well as sum layout. An executable layout probe
using identical fixture definitions measured `sizeof(types.Type)` changing from **16 to 72 bytes**;
`flat.Node` remained 64 bytes. Type interning now canonicalizes child references, and C generation
replaces some raw-word identity checks with structural hashing/equality. The compatibility paths
also retain duplicated structural-equality calls when the first comparison returns false;
disassembly confirms both calls survive optimization in `fn_param_compatible` and
`fn_return_compatible`. These are concrete follow-up targets, not a measured attribution of the
entire increase to larger values or duplicated calls. Overall peak memory decreased in this run.

The bisect log, checkpoint builds/profiles, 22 confirmation samples, generated-output checks,
stage counters, layout probe, and disassembly are retained in the bisection directory above.
See `instruction-bisect.log`, `confirmation-{metadata,samples,summary}.json`,
`stage-breakdown.json`, `layout-probe.json`, and `compatibility-assembly.json`.
`exploratory-log-audit.json` records reused exploratory filenames during the parallel parent
prebuild; the accepted confirmation has distinct raw logs for every sample.
Large generated C artifacts were losslessly compressed to `.c.gz` with SHA-256 roundtrip checks;
`generated-c-compression.json` records their original paths and hashes. No compiler source or
test expectations were changed as part of the bisection.

## Tagged-union regression follow-up

The follow-up patch removes repeated work made more expensive by the tagged representation:

* Cache complete inline-storage walks for sums as well as structs, including concrete generic
  sums. Reuse positive nested results immediately. Cache negative results across a recursive
  component only after a complete root walk proves that it contains no inline fixed array.
* Read existing immutable canonical type references when checking a cached expression, avoiding
  intermediate copies of the 72-byte type value. Preserve worker ranges and probe overlays;
  sparse map values use stable copies because map growth can move their backing storage.
* Remove duplicate semantic-equality calls in three compatibility paths. This cleanup alone did
  not establish a measurable improvement in exploratory runs.

Both compilers were freshly built from `36232086a5`, with the candidate's exact source diff
retained in the build artifacts. Each used the same seed, two in-place TCC rebuilds, Apple
Clang 21, `-mcpu=apple-m1`, and fresh matching PGO training on the unchanged fixture. Compiler
build paths differed; benchmark executable, input, output, and working-directory paths matched.
The PGO option-selection fixes were present in the candidate and do not change this explicit
Apple Clang build recipe. No compiler layout, language semantics, or generated output changed.

One warmup per role preceded ten alternating pairs in each mode. All 44 runs succeeded with
one positive retired-instruction count per run and byte-identical generated C within each mode.
No builds or tests from this task ran concurrently with these comparisons.
Parsed input remained 559,990 lines.

| Median metric | Before, one worker | Fix, one worker | Before, default | Fix, default |
| --- | ---: | ---: | ---: | ---: |
| Retired instructions, billions | 56.5777 | 55.8777 | 60.8406 | 60.1385 |
| Instructions/parsed line | 101,033.39 | 99,783.40 | 108,645.90 | 107,392.18 |
| CPU cycles, billions | 18.7694 | 18.6136 | 27.4735 | 27.3065 |
| Peak resident memory, MiB | 1,117.98 | 1,118.08 | 1,011.30 | 1,010.96 |
| Elapsed seconds | 4.4335 | 4.3891 | 1.0224 | 1.0229 |

The patch used **1.24% fewer instructions with one worker** and **1.15% fewer with default
workers**, with **0/10 regressing pairs** in each mode. Median paired differences were
`-668,456,564` and `-704,473,390.5` instructions, respectively. This comparison measures the
combined patch; it does not assign the improvement to each edit. Elapsed time and cycles remain
contextual measurements on a shared host, not controlled latency claims.
The **90,000 instructions/line target remains unmet**, and the full tagged-union regression has
not been recovered. Do not add percentages from different sessions or compare their medians as
a single continuous optimization series.

The baseline executable SHA-256 is
`5f8939b958bb5f8c9727202c12d51fad8449ab1fca00346f2cc605e6fbf68c68`;
the candidate executable SHA-256 is
`5e5686330fc08937d3bd8252ba9aacc0dfe75113d1a3a5d388fe2bfa6cf2f9af`.
Serial generated C has SHA-256
`88583a0ca0e4f59877f7c2b7a6cb4260c046c4737a61c665b62af265344bba8d`;
default-worker generated C has SHA-256
`04603de3a32496290c63a567e46069509fd0f985906a40b9696303f14a337158`.

Reproduction scripts, exact build/environment metadata, source diffs, fixture inventories,
per-run timing/stdout/stderr/status logs, binary hashes, and generated-output checks are in
`/Users/alex/code/v3-self-90k-artifacts/fix-tagged-unions-20261021/`.
Use `build.py`, `measure.py`, `source-a/metadata.json`, `combined/metadata.json`,
`pr-source-verification.json`, and `combined-confirmation-{serial,default}*`.
The PR source adds a helper comment and a reference ownership/visibility test to the measured
implementation. Failed and rejected exploratory variants remain separately labeled in this
artifact directory and are excluded from the accepted statistics.

Validation rebuilt the compiler in place and passed the type-cache, storage-query, parallel-check,
fixed-array escape, and loop-lowering tests. Compiler diagnostics passed 1,848 cases with 5 skipped;
PGO tool-selection tests, both generated-C syntax checks, formatting, and Markdown checks passed.
Vet reported the same 92 existing diagnostics as the unchanged baseline.

The broad compiler suite finished with **4,138 passed, 40 skipped, and 30 failed**. Twenty-eight
failing files also failed on the unchanged baseline. The two additional failures were harness
effects: the relocated benchmark compiler retained its build-directory path in REPL output, and
`SOURCE_DATE_EPOCH=0` contradicted a test requiring a recent build timestamp. After rebuilding in
the test checkout, all 47 REPL cases passed. The timestamp test passed with the override unset;
the unchanged baseline reproduced its failure with the override set.

The cache-refresh failure also varied with compiler placement and macOS `/tmp` versus
`/private/tmp` aliases. Both baseline and candidate passed this test in the same checkout with
the same canonical `VTMP`. Other failure assertions and primary diagnostics matched the baseline.
No tests or expectations were changed to suppress failures; the broad run remains a failed run.
Logs and comparisons are retained as `final-*`, including `final-full-audit.json`,
`final-harness-reruns.json`, and `final-cache-canonical-comparison.json` in the artifact directory.

## Metric and scope

Use **retired instructions per parsed source line** to express compiler work; lower is better:

```text
instructions per source line = retired instructions / parsed source lines
```

Also retain total retired instructions per fixed self-compilation. With the same source fixture,
both metrics give the same percentage improvement. Instructions per second depends on hardware,
scheduling, and instruction mix, so it is not a compiler-efficiency score.

Count physical lines in the `.v` and `.vh` files actually parsed, including builtins and imported
modules. Include blank lines and comments: count newline characters and add one for a nonempty
final line without a newline. Empty files contribute zero. Use the compiler's `parsed .v lines`
plus `parsed .vh lines` reports from a separate verbose run of the same workload. Do not use the
entry file alone, generated C, or every source file in the repository as the denominator.

Keep the fixture and counting rule fixed. Different lines can require very different amounts of
checking, generic instantiation, and code generation; instructions/line is not a fair ranking of
unrelated programs. Adding blank lines must not count as an optimization. When updating the
fixture, establish a new baseline instead of comparing normalized scores across fixture versions.

Compare on the same machine and architecture. Keep compiler build options identical unless
changing the build recipe is the optimization being evaluated; record that change. Record elapsed
time, CPU cycles, and peak resident memory too. Fewer instructions do not guarantee lower latency.

Retired instructions are counted for the measured process. Other processes do not contribute
their instructions, so an idle host is not required. These are dynamic execution counts: locks,
retries, and other runtime paths can still introduce variation. Use `VJOBS=1` and repeated pairs
to assess consistency. Record competing work as context for elapsed time and cycles; collect
latency claims separately under controlled load. Apple documents the per-thread and per-task
accounting in [XNU Recount][recount].

[recount]: https://github.com/apple-oss-distributions/xnu/blob/main/doc/observability/recount.md

The reference workload compiles the full `cmd/v` compiler through C generation, matching the V
stages of `v self`. It excludes the external C compiler, linker, replacement of `./v`, and
execution of the resulting compiler. It includes parsing, checking, transforms, and C generation.
Use one worker for the instruction comparison; validate default parallelism separately.

## Measurement instructions for agents

Use the [fixed reference fixture](#current-self-compilation-fixture) for both roles. These steps
describe the `cmd/v`-to-C comparison, not the historical `vlib/v/v.v` self-host commands above.

1. Start from a clean baseline and preserve its commit. Build baseline and candidate compilers
   outside measured runs with the same production command and C toolchain:

   ```sh
   env -u VFLAGS -u VEXE SOURCE_DATE_EPOCH=0 \
     ./v -prod -cc clang self
   ```

2. Keep an unchanged checkout as the source fixture, including its standard library and native
   dependencies. Copy each built compiler to the same `./v` path in that fixture in turn.
   Use identical source, executable, working-directory, and output paths for both roles.
   Record the fixture commit and content hashes, binary hashes, OS, hardware, toolchain,
   build commands, flags, and effective environment. Never measure a stale binary.
3. From the fixture root, collect the source-line denominator outside measured runs:

   ```sh
   benchmark_out=$(mktemp -d "${TMPDIR:-/tmp}/vself-speed.XXXXXX")
   env -u VFLAGS -u VEXE -u LLVM_PROFILE_FILE VJOBS=1 SOURCE_DATE_EPOCH=0 \
     ./v -nocache -gc none -prealloc -compile-backend fastc -building-v -v \
       -o "$benchmark_out/self.c" cmd/v \
     > "$benchmark_out/inventory.stdout" 2> "$benchmark_out/inventory.stderr"
   ```

   Require success, sum the two parsed-line reports, and preserve the log and source-file list.
   Verify that baseline and candidate parse the same files and line counts. Repeat this inventory
   when changing the fixture, target, defines, backend, or other input-compilation flags.
   Verbose reporting performs extra work; exclude this run from instruction statistics.
4. Measure this command on macOS arm64, without verbose reporting:

   ```sh
   env -u VFLAGS -u VEXE -u LLVM_PROFILE_FILE VJOBS=1 SOURCE_DATE_EPOCH=0 \
     /usr/bin/time -l -o "$benchmark_out/time.txt" \
     ./v -nocache -gc none -prealloc -compile-backend fastc -building-v \
       -o "$benchmark_out/self.c" cmd/v \
     > "$benchmark_out/stdout.txt" 2> "$benchmark_out/stderr.txt"
   benchmark_status=$?
   printf '%s\n' "$benchmark_status" > "$benchmark_out/exit-status.txt"
   cat "$benchmark_out/time.txt"
   ```

   The measured input is a normal compiler build; `-prod` optimizes the compiler running the
   benchmark, not the input workload. `-nocache` disables V caches, not filesystem caches.
   Reuse one output C path across all paired runs and keep distinct timing/stdout/stderr logs.
5. Run one warmup per role, then ten measured pairs, alternating AB, BA, AB, BA, and so on.
   Run only one benchmark at a time. Do not wait for an idle host or pause unrelated work.
   Other builds and tests do not invalidate process instruction counts. Keep native support
   objects warm for both roles and record that state. Disable tracing and profiling.
   Label elapsed time and cycles collected under uncontrolled load as contextual measurements.
6. Require exit status zero and exactly one positive `instructions retired` counter per sample.
   Preserve failed samples but do not count them as a completed comparison. If hardware counters
   are missing or zero, report them as unavailable; do not substitute elapsed time.
7. Verify byte-identical generated C for an internal optimization, allowing only recorded build
   metadata differences. Run the relevant correctness tests and rebuild the working `./v`.
8. Divide each run's retired instructions by the fixed parsed-line count. Report the denominator,
   median instructions/line, total instructions, percentage reduction, median paired instruction
   difference, number of pairs that regressed, elapsed time, cycles, and memory.
   Retain all raw samples and reproduction metadata. Investigate inconsistent pairs; never
   select the fastest run or compare medians from separate sessions as proof of a small gain.

On another platform, use an available hardware retired-instruction counter with the same scope
and protocol; do not compare its absolute counts with this machine's results.

## Current self-compilation fixture

New comparisons following the reference protocol use a detached checkout of merged master
`2d1367e589ed30c03325e586a8ddfd3bc96c8c3d`, including its standard library.
It contains **559,990 parsed physical lines in 562 `.v` files**, with no `.vh` files.
The 90,000 instructions/line target is **50,399,100,000 instructions** for this fixture.
Keep this source and denominator fixed across baseline and candidate runs.
This is the reference for the commands in the measurement instructions, not the source inventory
of the historical November self-host runs. Those runs retain their own reported denominators.

The older 257b fixture below is incompatible with the merged compiler's sum-type representation:
it emits incomplete recursive C union fields for its old compiler types. A C-file hash match
alone did not catch this. The new fixture's generated C passes Clang syntax checking. Validate
generated C when changing the fixture or compiler representation; do not accept counts for an
invalid output. This establishes a new baseline; do not compare normalized scores across fixtures.

An exploratory three-pair run measured 105,611.36 instructions/line for merged master and
105,762.28 for local-storage lookup guards. Generated C matched in every run. The guards showed
no convincing gain and are excluded from the optimization. Three pairs do not establish a small
regression or a completed ten-pair comparison. Logs remain under
`/Users/alex/code/v3-self-90k-artifacts/guard-probe*`.

The new fixture is `/Users/alex/code/v3-self-90k-fixture`. Its 8,498-file source manifest
uses the encoding described below and has SHA-256:
`f53a9b162657ba667fde1d8a00cd6f59c0f7e6c7f847985894d61189122a2966`.
Its source inventory, syntax-check logs, build logs, binaries, and instruction samples remain in
`/Users/alex/code/v3-self-90k-artifacts/`.

### Compatibility run for compilers rejecting import shadowing

At the pinned commit, three locals in `vlib/v/transform/transform.v` shadow the imported
`v.errors` module. If the inventory reports `duplicate of an import symbol` for these bindings,
use a separate compatibility workload. Start from a fresh detached checkout of
`2d1367e589ed30c03325e586a8ddfd3bc96c8c3d`. From its root, rename only those three locals and their
return references. Newer compilers also emit calls to three helpers absent from that checkout.
Copy `split_next`, `to_lower_ascii_eq`, and `trim_space_eq` from a pinned revision so Clang can
compile those calls. Both commits must be available locally.

```sh
(
  set -eu
  file=vlib/v/transform/transform.v
  builtin=vlib/builtin/string.v
  source=40680da291bb808536db67547aa411edc9e72ef1
  test "$(git rev-parse HEAD)" = 2d1367e589ed30c03325e586a8ddfd3bc96c8c3d
  test -z "$(git status --porcelain)"
  git cat-file -e "$source:$builtin"
  sed -e '1401,1403s/errors/issues/g' -e '1442,1443s/errors/issues/g' \
      -e '2191,2192s/errors/issues/g' "$file" > "$file.tmp"
  test "$(git hash-object "$file.tmp")" = 00cead7e84af3229a31d9f3d9a5c3766d3f39a45
  cp "$builtin" "$builtin.tmp"
  git show "$source:$builtin" | sed -n '1244,1271p;1935,1953p;2165,2183p' >> "$builtin.tmp"
  test "$(git hash-object "$builtin.tmp")" = 90cebd59c645b20154fdcf6b589fc33adab24f5b
  mv "$file.tmp" "$file"
  mv "$builtin.tmp" "$builtin"
)
```

The adjusted 8,498-file manifest SHA-256 is
`3e209918dc2a8d5e0e1980d612d2b83ce85b1403994f85d0b20845ec6deee983`.
On macOS arm64, compiler `f21f8318a6` parsed 527,160 lines in 472 `.v` files and no `.vh` files.
The sorted list of fixture-relative paths with one newline per path has SHA-256
`7bcbf2f3bf168665b400755b0336047f3eede62a7fa6c1494e98112b2e8e8273`.

Use the same adjusted tree for both roles and repeat the inventory and paired measurements
above. Validate the generated C with Clang. Report a separate baseline and the observed line
count. The original target and historical scores apply only to the unmodified workload.

### Compatibility run for stricter reference and map checks

Compiler `e552c670596abea6067aa7836997904fed209f6f` rejects null reference returns in
`vlib/v/flat/flat.v` and unchecked map indexing in `vlib/v/types/checker_comptime.v`
when compiling the reference fixture. The import shadowing adjustments leave these errors
in place.

If either compiler reports these errors, use a separate detached checkout of
`e552c670596abea6067aa7836997904fed209f6f` as a compatibility workload. Keep its sources
unchanged for both compilers. Repeat the inventory, warmups and alternating pairs from the
[measurement instructions](#measurement-instructions-for-agents). Report the fixture commit,
target and observed line count with a separate baseline. The original 90,000 instructions
per line target applies only to the original workload.

On Linux x86-64 the compiler at that commit parsed 642,037 lines in 742 `.v` files and no
`.vh` files. The 10,106-file source manifest and the sorted list of parsed relative paths
use the same encodings as the reference fixture. Their SHA-256 digests are

- Source manifest `4675f34e36632fb0b05c9bb224fcb68abfbcf933417cbbfaf62b285708469379`
- Parsed paths `8482e3d432e29079c22dc6f490584c26991d897391b295f30d5e1564ac43396b`

Check the generated C from the fixture root before using the counts. On Linux x86-64
with Clang, run the following after the verbose inventory.

```sh
clang -w -fsyntax-only -std=gnu11 -D_GNU_SOURCE -I thirdparty/libgc/include \
  -I thirdparty/stdatomic/nix "$benchmark_out/self.c"
```

### Compatibility run for array range helpers

If Clang reports an undeclared `new_array_from_c_array_range` in C generated from the
`e552c67059` workload, discard those counts. Use an unchanged detached checkout of
`032b4f1e58befb17b6ae64a0278943525bdeed17` for both compilers. Repeat the inventory and
Clang check above before running the warmups and alternating pairs. Report a separate
baseline for this workload. The original instructions per line target does not apply.

On Linux x86-64 the compiler at that commit parsed 670,867 lines in 815 `.v` files and no
`.vh` files. Using the reference encodings, the SHA-256 digests are

- 11,144-file source manifest `f035e2f3cb76d298c80232b353c62ab59e988ef7fa52c5aacc8a1f065a103f86`
- Parsed paths `cfb0bc125d62bed3dcdf3e77bb2b0a72f282116fa7aa21ed67e59212b225a3f4`

## Semantic interning cache comparison

The first source optimization on master `9ca360c4ff` adds an atomic cache of immutable canonical
semantic types. Hits verify complete structural equality before bypassing recursive hashing,
locking, and map lookup. Promotion clears the cache before worker arenas are released. The
checker also uses the cheap fingerprint for its existing type-name cache, retaining its full
structural-equality check.

Both roles use successful Clang 23 PGO builds with `-mcpu=apple-m1`, the same build recipe,
and the unchanged 559,990-line fixture. The candidate is the first cache variant, before the
subsequent source-spelling and child-fingerprint experiments.

| Median metric | Before, one worker | Cache, one worker | Before, default | Cache, default |
| --- | ---: | ---: | ---: | ---: |
| Retired instructions | 57,045,612,737.0 | 55,295,951,631.0 | 61,027,236,671.0 | 59,242,819,343.0 |
| Instructions/parsed line | 101,868.98 | 98,744.53 | 108,979.15 | 105,792.64 |
| CPU cycles, billions | 27.0600 | 26.8994 | 28.7436 | 28.6683 |
| Peak resident memory, MiB | 1,118.17 | 1,118.55 | 1,011.12 | 1,014.97 |
| Elapsed seconds | 10.6821 | 9.4104 | 2.7068 | 2.6945 |

Retired instructions decreased **3.07% with one worker** and **2.92% with default parallelism**.
All ten pairs in each mode improved. Median paired instruction differences were
`-1,799,425,264` and `-1,775,404,206.5`, respectively. All 44 samples succeeded and generated
byte-identical C within each mode. C passed Clang syntax checking. Elapsed time and cycles
were collected under uncontrolled host load. **The 90,000 instructions/line target is not met.**

The 151 type tests passed, including borrowed-payload mutation, concurrent growth, and arena
promotion checks. Validation of the final cache bundle is recorded below.
Commands, environment, raw counters, and output checks are retained as
`interner-cache-matched-*` and `interner-cache-syntax-validation.json` in the artifacts directory.
The baseline executable SHA-256 is
`575ec55f8f553cfea6bff81ad937192687a840d84cc0f7e8832327804be5b8b7`;
the candidate executable SHA-256 is
`22e35698c36f05c7009b2516cda9270985366404230fabdf2399c16f178a3572`.

## Follow-up cache comparison with Apple Clang 21

A fresh comparison on master `9ca360c4ff` used Apple Clang 21 PGO for both roles and the same
559,990-line fixture. The candidate combines the semantic interning cache with source-spelling
content fingerprints, shallow semantic child fingerprints, and a reference receiver for
`Type.source_type_id`. Fingerprints still require complete equality checks before reuse.

| Median metric | Before, one worker | Cache, one worker | Before, default | Cache, default |
| --- | ---: | ---: | ---: | ---: |
| Retired instructions, billions | 59.0643 | 57.5221 | 63.1715 | 61.5222 |
| Instructions/parsed line | 105,473.91 | 102,719.79 | 112,808.22 | 109,862.98 |
| CPU cycles, billions | 29.1419 | 28.4944 | 31.1445 | 30.3943 |
| Peak resident memory, MiB | 1,117.54 | 1,118.23 | 1,007.91 | 1,010.11 |
| Elapsed seconds | 33.9576 | 34.9625 | 6.2985 | 6.6990 |

The combined change used **2.61% fewer instructions in both modes**, with **0/10 regressing
pairs** in each. Median paired differences were `-1,529,766,769` instructions serial and
`-1,646,091,022.5` default. All 44 runs succeeded and emitted byte-identical C within each mode.
Elapsed time and cycles reflect uncontrolled host load. This is a matched source-change
comparison; its absolute scores must not be compared with the Clang 23 sessions.
The 90,000 instructions/line target is still unmet.

Raw samples, binary hashes, commands, environment, and output checks are retained as
`reference21-content-matched-*` in the artifacts directory above. This bundle comparison does
not establish an independent benefit from each additional fingerprint change.

Validation of this exact cache bundle completed with 1,848 compiler-error cases passing and
5 skipped; all 151 type tests, source-spelling tests, and PGO/self-build tool tests passed.
Formatting, Markdown checks, and vet completed; vet reported existing documentation warnings.
The broad compiler suite finished with **4,140 passed, 40 skipped, and 28 failed**. All 28 failing
files also failed with the unchanged `9ca360c4ff` baseline binary. Assertion locations and primary
compilation diagnostics matched; the cache-refresh test required the same checkout path to reach
the same assertions. No tests or expectations were changed to suppress these failures.
This is not a full-suite pass. Raw logs and comparisons are retained as
`content-child-compiler-tests.*`, `baseline-failed-subset-*`, and `baseline-cache-same-root.*`.

## LLVM toolchain lookup comparison on latest master

Measured on 2026-10-21 with compiler sources from master `9ca360c4ff`, the toolchain lookup
fix at `8a6e8a32dc`, and the same 559,990-line fixture. Both compilers were rebuilt in place
with the command above, using Homebrew Clang 23.1.0 and `-cflags '-mcpu=apple-m1'`.
The baseline again fell back after the LLVM 21/23 profile-format mismatch; the candidate
completed PGO. This compares the tool lookup fix on the same compiler sources, so upstream
changes between master versions are not attributed to that fix.

| Median metric | Before, one worker | After, one worker | Before, default | After, default |
| --- | ---: | ---: | ---: | ---: |
| Retired instructions, billions | 68.9401 | 56.3825 | 73.8913 | 60.6981 |
| Instructions/parsed line | 123,109.57 | 100,684.76 | 131,951.04 | 108,391.44 |
| CPU cycles, billions | 23.0552 | 20.1368 | 32.7966 | 29.9206 |
| Peak resident memory, MiB | 1,116.04 | 1,118.15 | 1,009.52 | 1,014.15 |
| Elapsed seconds | 5.4194 | 4.7996 | 1.2632 | 1.1951 |

Instruction reductions were **18.22% serial** and **17.85% default**, with **0/10 regressing
pairs** in each mode. Median paired instruction differences were `-12,579,586,975.5` serial
and `-13,218,242,894.5` default. **The 90,000 instructions/line target remains unmet.**
All 44 runs succeeded and generated byte-identical C within each mode; both outputs passed
Clang syntax checking. Elapsed time and cycles were collected under uncontrolled host load.
The PGO, ordinary self-build, and cache-bypass tool tests passed, as did the hello-world smoke test.

Raw samples, complete environments, commands, build logs, binary hashes, syntax checks, and
validation logs are retained as `latest2-*` in the artifacts directory above. Generated C
hashes match the preceding master comparison below. SHA-256 values:

```text
baseline executable, latest2-before-v
8cdaf2fd18d6abd30e12e67953914abfa1d0b3e733211c4509b316095de71b9b
candidate executable, latest2-after-v
575ec55f8f553cfea6bff81ad937192687a840d84cc0f7e8832327804be5b8b7
merged training profile
93e991a1f4f6952c4645d0dab67a4da1a897fca48c647dea5dcc5c53f9f1db1b
```

## Compiler revision check on identical input

A separate 2026-10-21 comparison held the 559,990-line fixture, source-file list, Apple Clang 21,
production settings, and PGO recipe fixed. The older binary uses compiler sources at `257b514a`;
the newer binary uses merged sources at `2d1367e589`. Each build trained on its own revision's
compiler source, following the same self-build recipe. The older binary successfully compiles
the newer fixture to C, which makes this direction of comparison possible.

| Median metric | Older compiler | Merged compiler |
| --- | ---: | ---: |
| Retired instructions | 54,646,536,102.5 | 58,840,900,876.5 |
| Instructions/parsed line | 97,584.84 | 105,074.91 |
| CPU cycles, billions | 23.5851 | 25.1845 |
| Peak resident memory, MiB | 1133.02 | 1117.52 |
| Elapsed seconds | 7.9881 | 8.9251 |

The merged compiler executed **7.68% more instructions** between medians, with more work in
**10/10 pairs**. The median paired increase was `4,174,866,314` instructions. All 22 runs
succeeded and each role produced repeatable C. Both C outputs passed Clang syntax checking.
They intentionally differ across roles because compiler revisions changed sum-type representation;
this is a revision diagnostic, not an output-preserving internal optimization comparison.
It establishes increased work for these compiler builds without isolating a particular commit.
Elapsed time and cycles were collected under uncontrolled host load.

Thus the earlier reporting mixed an unprofiled baseline with a PGO result, but a compiler-version
increase also exists on matched input. The historical 95,877.04 result still uses the older
560,382-line fixture; attributing the remaining fixture effect requires a separate matched check.
Do not explain the entire discrepancy as denominator changes or assume that no regression exists.

Logs, inventories, counters, commands, environments, and syntax checks are retained as
`revision-diagnostic-*` in the artifacts directory above. The 562-file inventory matches exactly
between roles. SHA-256 values:

```text
older compiler executable
e554d76a9ad101c03c74864b5d428cef6f7b1df29fd11dad8ab43e74e60cbde4
merged compiler executable
7aab1e75525e5966566d7fe30debb543aaaeea68159dcd94047b46b7ada3788f
older compiler generated C on the current fixture
abb6372f6afc7892a15db0843ad4cca9fa2ca638ef331704866d59fb6d72d50d
merged compiler generated C on the current fixture
88583a0ca0e4f59877f7c2b7a6cb4260c046c4737a61c665b62af265344bba8d
```

## Matched Clang 23 comparison before the latest master rebuild

Measured on 2026-10-21 with compiler sources from merged master `2d1367e589` and the fixed
559,990-line fixture above. Both roles selected Homebrew Clang 23.1.0 and `-mcpu=apple-m1`.
The baseline selected Apple's LLVM 21 profile merger, which rejected Clang 23's version-11 raw
profile and triggered an ordinary production build. The candidate selected Clang 23's merger
and completed PGO. Both final binaries contain no profiling runtime instrumentation.

The same production self-build command was used in each checkout, outside measured runs:

```sh
env -u VFLAGS -u VEXE -u LLVM_PROFILE_FILE -u VJOBS SOURCE_DATE_EPOCH=0 \
  ./v -prod -cc /opt/homebrew/opt/llvm/bin/clang \
  -cflags '-mcpu=apple-m1' -o /absolute/path/to/role-v self
```

Each mode used one warmup per role and ten alternating measured pairs. All 44 runs succeeded;
generated C matched byte for byte within each mode. Elapsed time and cycles reflect shared-host
load and do not establish a latency improvement.

| Median metric | Before, one worker | After, one worker | Before, default | After, default |
| --- | ---: | ---: | ---: | ---: |
| Retired instructions, billions | 69.8344 | 56.8402 | 74.4558 | 61.1362 |
| Instructions/parsed line | 124,706.52 | 101,502.13 | 132,959.12 | 109,173.73 |
| CPU cycles, billions | 33.1496 | 28.9486 | 33.3547 | 30.3399 |
| Peak resident memory, MiB | 1116.16 | 1118.05 | 1008.88 | 1010.32 |
| Elapsed seconds | 21.2254 | 18.6263 | 5.4424 | 5.5684 |

The median instruction reductions were **18.61% serial** and **17.89% default**, with
**0/10 regressing pairs** in each mode. Median paired differences were `-12,984,267,344.5`
and `-13,337,504,752` instructions, respectively. The 90,000 target was not reached.
Logs and samples are `clang23-matched-{serial,default}*` in the artifacts directory above;
`clang23-before-build.log` records the version mismatch and fallback, while
`clang23-after-build.log` records the successful PGO build.

The optimized count is higher than the historical 95,877.04 result below, but these sessions
do not isolate a compiler regression. The historical result used Apple Clang 21, compiler
sources at `257b514a`, and a different source fixture.
Both compiler implementation and input changed after the tagged-union merge. The fixture has
only 392 fewer lines, so the denominator alone does not explain the difference. Isolating the
causes requires matched comparisons; comparing these two sessions cannot attribute the increase.
In particular, 124,706.52 is the current **unprofiled baseline**, not the optimized result.

SHA-256 values for this comparison:

```text
baseline executable, clang23-before-v
1541c85d77b10337467caacbc6cf67314a1635d78ce5c9e20e1b8b7f1fb6d454
candidate executable, clang23-after-v
c5ad981e88dc2f22fd0bd97042094e89a55ac85ee4dcd75e2ffa2ac86714edaa
generated C, every serial run
88583a0ca0e4f59877f7c2b7a6cb4260c046c4737a61c665b62af265344bba8d
generated C, every default-worker run
04603de3a32496290c63a567e46069509fd0f985906a40b9696303f14a337158
```

## Historical measurement status

The PGO comparison below records process instruction counts under shared-host load on the old
fixture. The earlier quiet-host gate was too strict: unrelated compilations do not invalidate
these instruction measurements. All ten paired differences favored PGO in each mode, with
matching source inventories and generated C. Elapsed times and cycles reflect uncontrolled
host load and do not establish a latency improvement. These results describe the older compiler
and fixture, not the current self-compilation baseline.

The 2026-10-21 attempt that waited 120 seconds for an idle host started no measurements.
Its logs remain in `/Users/alex/code/v3-self-speed-artifacts/quiet-20261021-attempt1.log`
and `quiet-20261021-attempt1-guard.json`; an idle host is no longer an acceptance requirement.

### Historical PGO instruction comparison

Measured on 2026-10-20. Baseline: merged master
`257b514a303f4d302ed23bbac1d51a2ca9624a66`. Candidate: that commit with the Clang production
self-build changes later merged in [#30962](https://github.com/vlang/v/pull/30962).
The compiler source compiled into both binaries is unchanged;
the intentional build difference is profile-guided optimization (PGO).
The candidate was rebuilt and remeasured after correcting atomic profile collection and
isolating the training environment.

Both used the production command above, with Clang's large-unit `-O2 -flto` settings, GC disabled,
preallocation, and FastC included. The baseline made one ordinary optimized compiler. The candidate
made a compiler with atomic profile counters, trained it on uncached self-compilation with
default workers and `VJOBS=1`, merged the profiles, and rebuilt with `-fprofile-use`. The compiler
contains no profiling instrumentation. This comparison evaluates the resulting compiler's execution,
not the cost of producing it.

The session measured 16.87% fewer instructions with one worker and 16.40% fewer with default
workers. These are instruction-count reductions, not elapsed-time improvement claims.
All 44 runs, including warmups, exited successfully and generated byte-identical C.
The fixed input contains **560,382 parsed physical lines in 555 `.v` files**, with no `.vh` files.
The baseline and candidate report the same source closure and line count. Normalizing the retained
instruction samples by this denominator gives the same 16.87% and 16.40% reductions.

| Median metric | Baseline, one worker | PGO, one worker | Baseline, default | PGO, default |
| --- | ---: | ---: | ---: | ---: |
| Retired instructions, billions | 64.6278 | 53.7278 | 68.9180 | 57.6124 |
| Parsed physical source lines | 560,382 | 560,382 | 560,382 | 560,382 |
| Retired instructions/source line | 115,328.08 | 95,877.04 | 122,983.97 | 102,809.22 |
| Elapsed seconds | 25.6428 | 21.7045 | 3.2356 | 2.9937 |
| CPU cycles, billions | 28.4689 | 25.4029 | 30.6580 | 27.2978 |
| Peak resident memory, MiB | 1129.77 | 1131.19 | 998.66 | 1004.67 |

Median paired instruction differences, candidate minus baseline:
`-10,938,181,556` with one worker and `-11,360,585,289.5` with default workers.
Instruction regressions: **0/10 pairs** in each mode, for both total instructions and
instructions per source line.

Process snapshots recorded unrelated compilations elsewhere on the shared host. Retain them
as context for the elapsed-time and cycle measurements. Compare subsequent compiler changes
against a freshly built baseline in the same measurement session, preserving the fixed fixture
and all raw data.

### Production self-build behavior

On non-Windows hosts, `./v -prod -cc clang self` uses PGO when `llvm-profdata` is available.
The profile merger is searched in Clang's reported installation directory, then beside its
resolved executable, then in `PATH` and through `xcrun` on macOS. This avoids a fallback when
a different LLVM release cannot read the selected compiler's raw profile format.
This spends more time building the production compiler: two C compilations plus training, rather
than one C compilation. Ordinary `./v self` keeps its existing build path. Explicit `-parallel-cc`,
`-no-prod-options`, explicit `-cflags` profile options, unavailable profiling tools, and other C
toolchains retain ordinary builds. A failed PGO step falls back to an ordinary production build.

Training clears inherited `VFLAGS`, `VEXE`, and `LLVM_PROFILE_FILE`, disables caches and legacy
fallback, and covers both default worker dispatch and the serial path. Profiling uses atomic
counter updates so worker threads do not lose increments. `VJOBS=1` or `-no-parallel` trains only
the serial path. Workspaces are private to each invocation and removed afterward; existing
workspaces and the caller's profile destination are preserved. Profile paths containing spaces
remain a single C compiler argument. The final effective `-cc` selects the PGO toolchain;
command-line options override compiler choices inherited through `VFLAGS`. Split `-cc clang`
and equals-form `-cc=clang` options have the same last-option-wins behavior.

### Reproduction metadata

- Host: Apple M5 Max, 18 CPU cores, 128 GiB RAM; macOS 26.5, build `25F71`, arm64.
- Toolchain: Apple Clang 21.0.0 (`clang-2100.1.1.101`), Command Line Tools; matching llvm-profdata.
- Fixture: clean detached checkout of the baseline commit, including its standard library.
  Bundled TCC: `1d0ad0ecf70a91a1df64cebf215e683b1d5aedb5`; native support objects were warm.
- Fixed executable and working directory: `/Users/alex/code/v3-self-speed-fixture/v` and its root.
- Fixed output: `/Users/alex/code/v3-self-speed-artifacts/self.c`.
- Environment: `SOURCE_DATE_EPOCH=0`;
  `VFLAGS`, `VEXE`, and `LLVM_PROFILE_FILE` were unset.
  `VJOBS=1` for serial measurements and unset for default workers. `CC`, `CFLAGS`, and `LDFLAGS`
  were unset. Locale: `LANG=LC_ALL=C.UTF-8`; SDK: Command Line Tools `MacOSX.sdk`.
- Elapsed seconds use Python `time.perf_counter()` around `/usr/bin/time -l`; the original
  two-decimal `time` output is also retained. Older JSON logs include instructions/second as
  historical data; do not use that field to score compiler efficiency.
- Raw timing, stdout, stderr, exit statuses, process snapshots, scripts, build logs, environment,
  binaries, and JSON samples remain in `/Users/alex/code/v3-self-speed-artifacts/`.
  The current comparison uses the `review-serial` and `review-parallel` logs and JSON files.
  Source-line inventories and normalized samples are retained as `stage-probe.log`,
  `loc-inventory.stdout`, and `loc-normalized.json`.
- The validation build inherited `LLVM_PROFILE_FILE` pointing to an existing caller profile;
  PGO completed successfully and preserved that file. The merged training profile is retained as
  `review-code.profdata`, with SHA-256:
  `f9a836d2f0ee04f0f4929d797a77fe61bfd5b0ca03bfff56acf1e0069186a995`.

SHA-256 values:

```text
baseline executable
5e34c408511cbc55280044e1dd8cd8ff8b4bf78454940d72b9d5346ac08de490
candidate executable
e554d76a9ad101c03c74864b5d428cef6f7b1df29fd11dad8ab43e74e60cbde4
generated C, every run in both modes
46a580197213a2619173a5a17a2f0dac81fd56b14306531e23a0122016e2e3b7
fixture source manifest, 8430 files
22eee10913aa354b01af6dfcf92a521c95f7c5d13c4ebba69bab7b4dd1abdef7
```

The fixture manifest contains sorted Git-tracked `.v`, `.vsh`, `.c`, and `.h` files under `cmd/v`
and `vlib`, with each entry encoded as relative path, NUL, hexadecimal file SHA-256, and newline.
The manifest hash covers those bytes. The task worktree is `/Users/alex/code/v3-self-speed`.
The retained `review-source.diff` records the tool changes used to build the measured candidate.

### All paired samples

The warmup pair is excluded from every statistic. Measured order alternated baseline/candidate
for odd pairs and candidate/baseline for even pairs. Counts are integers; elapsed seconds below
are rounded for display only.

One worker:

| Pair | Baseline instructions | PGO instructions | Baseline s | PGO s |
| --- | ---: | ---: | ---: | ---: |
| warmup | 64,797,713,503 | 53,466,693,440 | 10.0697 | 7.8065 |
| 1 | 64,563,117,272 | 53,457,419,214 | 17.3451 | 9.5121 |
| 2 | 64,357,789,151 | 53,434,337,434 | 9.6554 | 8.4718 |
| 3 | 64,608,456,228 | 53,462,161,257 | 8.7556 | 10.0894 |
| 4 | 64,768,758,757 | 53,534,779,015 | 16.6670 | 12.0576 |
| 5 | 64,586,520,655 | 54,052,280,113 | 46.9252 | 67.1949 |
| 6 | 64,932,154,872 | 54,166,175,890 | 42.3820 | 48.6051 |
| 7 | 64,805,895,480 | 53,852,984,085 | 42.0541 | 23.6558 |
| 8 | 64,609,248,554 | 53,703,915,249 | 25.0856 | 30.6926 |
| 9 | 64,646,316,518 | 54,043,118,299 | 26.2001 | 29.3813 |
| 10 | 64,843,362,579 | 53,751,619,879 | 31.3356 | 19.7531 |

Default workers:

| Pair | Baseline instructions | PGO instructions | Baseline s | PGO s |
| --- | ---: | ---: | ---: | ---: |
| warmup | 69,204,428,535 | 57,795,598,290 | 2.9232 | 2.9259 |
| 1 | 69,362,428,389 | 57,674,395,599 | 3.9125 | 3.3833 |
| 2 | 69,217,849,819 | 57,688,811,832 | 3.8882 | 3.3916 |
| 3 | 69,100,209,757 | 57,432,125,863 | 3.5501 | 2.8208 |
| 4 | 68,588,463,206 | 57,304,532,710 | 3.3423 | 2.4053 |
| 5 | 68,736,420,274 | 57,415,457,216 | 3.1290 | 2.3903 |
| 6 | 68,914,207,957 | 57,478,312,333 | 2.8508 | 2.7886 |
| 7 | 68,921,795,238 | 57,767,190,237 | 2.8897 | 3.1666 |
| 8 | 68,751,695,790 | 57,601,275,877 | 2.0765 | 1.9713 |
| 9 | 68,860,826,104 | 57,623,599,267 | 2.6765 | 3.6652 |
| 10 | 69,169,667,117 | 57,769,459,596 | 4.4418 | 4.6444 |
