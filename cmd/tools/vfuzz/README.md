# vfuzz

`vfuzz` orchestrates **external** fuzz engines for V harnesses. It contains no
mutation engine, no coverage instrumentation and no compiler change: afl++,
honggfuzz and radamsa do the mutating, and `vfuzz` builds the harness, wires the
engine up, replays and minimizes crashes, and turns a crash into a regression
test.

## Requirements

- V (the compiler is `$VEXE` when set, otherwise `v` on `PATH`).
- One or more engines on `PATH`:
  - `afl-fuzz` from [afl++](https://github.com/AFLplusplus/AFLplusplus)
  - `honggfuzz` from [honggfuzz](https://github.com/google/honggfuzz)
  - `radamsa` from [radamsa](https://gitlab.com/akihe/radamsa)
- On Windows, run `vfuzz` inside WSL: afl++, honggfuzz and radamsa are Unix
  tools. The tool's own commands (`init`, `repro`, `minimize`, `to-test`,
  `cover`) work natively; only the engine runs need WSL.

## Harness contract

A harness is a normal V program:

- It reads the input from `os.args[1]` (a file path the engine substitutes for
  its placeholder) or from stdin when no argument is given.
- It calls `pub fn fuzz_target(data []u8)`.
- `fuzz_target` returns on invalid input; only a real bug should crash or
  exit non-zero.

`vfuzz init` writes exactly this template.

## Commands

```
vfuzz init [dir]
vfuzz run <harness.v> [--engine afl|honggfuzz|radamsa] [--corpus dir] [--out dir]
    [--timeout seconds] [--iterations n] [--vflags "..."] [--san]
vfuzz repro <harness.v> <crashfile> [--timeout seconds] [--vflags "..."]
vfuzz minimize <harness.v> <crashfile> [--timeout seconds] [--vflags "..."]
vfuzz to-test <harness.v> <crashfile> --call <callee> [--arg string|bytes] [--result]
    [--output file]
vfuzz cover <harness.v> <corpus-dir> [--coverage] [--timeout seconds] [--vflags "..."]
```

### init

Creates `<name>_fuzz.v` (a compiling template) and the corpus folder
`fuzzdata/<name>/`, where `<name>` is the folder name. Existing files are left
untouched. Nothing is overwritten.

### run

Builds the harness once with
`v [-vflags ...] [-cflags <sanitizer>] -o <out>/build/<name> <harness.v>`,
then starts the engine:

- `afl`: `afl-fuzz -i <corpus> -o <out>/afl -- <harness> @@`
- `honggfuzz`: `honggfuzz -i <corpus> -W <out>/honggfuzz -- <harness> ___FILE___`
- `radamsa`: a small V loop: `radamsa <seed>` into a temporary file, run the
  harness on it with `--timeout`, and save non-zero-exit inputs under
  `<out>/radamsa/crashes` with a printed `vfuzz repro ...` hint. `--iterations`
  bounds the loop (0, the default, runs until interrupted).

Defaults: `--engine afl`, `--corpus fuzzdata/<name>`, `--out fuzz-out/<name>`,
`--timeout 10` seconds for inputs vfuzz itself runs. For afl and honggfuzz the
engine owns its per-input timeout, so `--timeout` only applies to radamsa (and
to `repro`, `minimize` and `cover`). For afl, vfuzz sets `AFL_CRASH_EXITCODE=1`
when it is unset: a V panic exits with code 1, and AFL saves only signals as
crashes by default. `--san` adds
`-cflags "-fsanitize=address -fno-omit-frame-pointer"`; it needs a C toolchain
with an ASan runtime (gcc inside WSL ships one; the msys gcc on some Windows
hosts does not).

### repro

Builds the harness the same way and runs it on one input, printing the exit
code and the harness output.

### minimize

Chunk-based delta debugging (`ddmin`) that keeps shrinking while the input still
exits non-zero. The result is written next to the original as `<name>.min`. It
refuses to run when the crash is not reproducible. The crash predicate is
injected into `ddmin`, so the algorithm is unit tested without a harness.

### to-test

Emits a `_test.v` file with the crash input embedded as an escaped string
(`--arg string`, the default) or a `[]u8` literal (`--arg bytes`) and a call to
`--call`:

- plain: `<call>(input)`
- with `--result`: `_ := <call>(input) or { return }`

The generated file reuses the harness's `module` declaration and imports, so it
is meant to sit beside the harness. `--call` must name a callee that accepts one
argument, e.g. `json.decode`. The default output file is
`<crashfile basename>_test.v`.

### cover

Replays every file in the corpus through the harness once and reports clean
exits, crashes and timeouts. These are replay counts, not line coverage.

With `--coverage`, the harness is built with `-coverage <dir>` instead, the
same corpus is replayed, and `v cover <dir>` prints the per-file line coverage
of everything the corpus reached. This needs a compiler that ships the vcover
tool (normal V builds do). A crashing input can leave its coverage data
incomplete, so prefer a corpus of valid inputs for a coverage report.

## Layout

```
cmd/tools/vfuzz/
  vfuzz.v              entry point (module main)
  vfuzz_test.v         tests (module main, imports vfuzzlib)
  vfuzzlib/
    vfuzz.v            dispatch, argument parsing, build and replay helpers
    engines.v          engine lookup, commands and the radamsa loop
    minimize.v         ddmin and crash-file minimization
    to_test_gen.v      crash file to regression test
```

The logic lives in the `vfuzzlib` module so the tests can import it: V compiles a
`_test.v` file in `module main` on its own, without the sibling files.

## Exit codes

- `0`: the command ran (for `repro`: the harness was executed, whether or not
  it crashed).
- `1`: bad usage, a missing file or engine, or an un-reproducible crash.
- `run` with afl or honggfuzz returns the engine's own exit code.

## Tests

`v test cmd/tools/vfuzz/` needs no fuzzer: engine wiring is tested with a fake
engine compiled from V and put on `PATH`, and `ddmin` is tested through its
injected predicate.

## Limitations

- `vfuzz` does not guide mutations with coverage; use afl or honggfuzz for
  coverage-guided fuzzing. `cover --coverage` reports coverage after the fact.
- `--san` depends on a C toolchain that ships an ASan runtime; the msys gcc
  used on some Windows hosts does not. Use WSL there.
- On a timeout the child process is killed, but output already written to a
  pipe is only read after it exits.
- Crash files are named `crash_<unix>_<pid>_<n>`; they are unique within a run,
  but an extremely unlikely same-second, same-PID rerun could reuse a name.
