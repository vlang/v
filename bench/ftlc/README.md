# Comparing FTLC with V's bundled TinyCC

This experiment measures how long each C compiler takes to turn the same V-generated C
into a runnable executable on Apple silicon. It includes process startup, linking and
signing. V source processing and running the result are outside the timer.

Install [FTLC](https://github.com/rysana-os/ftlc) on your PATH and build V with its
bundled TCC. From the repository root, run both optimization levels.

```sh
./vnew run bench/ftlc/compare.v -O0
./vnew run bench/ftlc/compare.v -O3
```

The default for the benchmark is `-O0`, to compare unoptimized builds. FTLC itself
defaults to `-O3`. Each run prints the compiler versions, generated C hashes, ten
alternating pairs of samples after one warmup per compiler, and the ratio of median
TCC time to median FTLC time. A ratio above 1 means FTLC finished sooner.

The benchmark generates C once per example with `-nocache -gc none`, disables FTLC's
build cache and calls each C compiler directly so V cannot retry with a different
compiler. It uses V's in-process Mach-O signer for TCC. Timing standalone TCC with
Apple's external `codesign` would charge TCC for a step V normally avoids.
Every executable must exit successfully and reproduce the TCC warmup's nonempty output.

## Compatibility limits

With FTLC 0.4.26 on macOS, Hello World works directly. V reduces it to a call to
`puts`. The Sudoku and Fibonacci programs exercise more of V's runtime. For both
compilers the benchmark disables V's native crash handler and backtraces for those
programs. FTLC's C library lacks the Darwin thread stack APIs used by the handler.
The FTLC command also compiles `streams.c` to supply the Darwin standard stream names
used by the generated C. Its cost is included in the measurement.

To try the Sudoku example through V's driver and inspect the actual compiler command,
run the following from the repository root.

```sh
./vnew -nocache -gc none -cc ftlc -showcc -d no_segfault_handler -d no_backtrace \
  -cflags "$PWD/bench/ftlc/streams.c" run examples/sudoku.v
```

These workloads only need a subset of the native dependencies a full V build uses.
For instance, an ordinary build of the Fibonacci workload also compiles the process
capture helper in `os`, which uses Darwin's `F_SETNOSIGPIPE`. The benchmark cannot
establish compatibility or predict the time to rebuild V itself.

## Rebuilding V with FTLC

On Apple silicon with macOS and FTLC 0.4.26 on your PATH, try a separate compiler
from the repository root.

```sh
./vnew self -cc ftlc -showcc -o v-ftlc
./v-ftlc version
./v-ftlc run examples/sudoku.v
```

Omitting `-o` replaces the invoking compiler after the new executable passes a version
check. The new compiler still uses V's usual C compiler selection for your programs.

The self-build generates a portable C bootstrap and compiles it with the Darwin
adapters in `cmd/tools/ftlc`. It uses serial compiler passes, portable multiplication,
and no native crash handler. The default is `-O0`. With `-prod`, FTLC uses `-O3`
and omits the automatic FastC backend because FTLC cannot link the libtcc objects.
This path is specific to `self`. A direct `-cc ftlc cmd/v` build still needs Darwin
APIs and native objects that FTLC cannot supply.
