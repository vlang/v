# V flags

> Flag placement is in the parent skill. This reference covers: the flags that
> come up most, what they cost, and the ones that surprise people.

## Placement

Every compiler option goes before the command. What follows the command belongs to
the command.

```bash
v -g run main.v          # -g is the compiler's, main.v gets no argument
v run main.v -g          # -g is passed to the program
```

To pass an argument to the program, separate them with `--`:

```bash
v run main.v -- --verbose --input=x
```

## Debug and optimisation

| Flag | Cost | Use |
| --- | --- | --- |
| `-g` | larger binary, V line numbers | whenever you will debug |
| `-cg` | adds C line numbers; keeps the C beside the output | when you need to step into the C |
| `-prod` | slower build | release builds only |
| `-no-lto` | keeps `-prod`'s flags, no automatic LTO | when LTO breaks the toolchain |
| `-O2` | request level 2 C optimization | tuning without `-prod` |
| `-Os`, `-Oz` | optimize for size | when size is the constraint |
| `-showcc` | prints the C command and post-link steps | when a C build or its output goes wrong |
| `-keepc` | keeps the generated `.c` | when debugging codegen |

`-O0` through `-O3`, `-Os` and `-Oz` request a C optimization level.
Use `-showcc` to see the arguments passed to the selected compiler. An explicit
level alone leaves `$if prod` disabled. With `-prod`, it overrides the default level.

`-prod` bypasses the V module-object cache so imported function bodies are available
for cross-module inlining. Native C support objects keep their separate cache.
The production array regression in
[`prod_module_cache_test.v`](../../prod_module_cache_test.v) checks this behavior.

`-no-lto` removes only the automatic `-flto` (and the Apple Silicon parallel
self-host `-flto=thin`) that `-prod` adds. The `-prod` optimization level stays,
and an explicit `-flto` from `-cflags`, `-ldflags` or `#flag` still applies.
[`no_lto_flag_test.v`](../../no_lto_flag_test.v) checks this with `-dump-c-flags`.

`-g` is nearly free and turns an unreadable crash into a usable backtrace. Leave it
on unless you are measuring size.

## C compiler

```bash
v -cc gcc     # or clang, tcc, msvc
v -showcc run main.v
```

CI pins this through the environment rather than the command line:

```bash
export VFLAGS='-cc gcc'
```

### Language standards

`-std=c99 -c-extensions=gnu` requests `gnu99`; an ISO-only override with no
`-std` requests `c11`. `-cxx-std=c++20` selects the C++ helper dialect.
`-strict-c` requests ISO mode and errors on a compiler downgrade. It does not
imply full `-pedantic-errors` conformance.

```bash
v -std=c11 run main.v
v -std=gnu11 -c-extensions=iso run main.v
v -cxx-std=c++20 run main.v
```

The default C dialect is `gnu11`. Unknown standard values are rejected.
`c_standard_flags_test.v` in the parent skills directory checks these
preference and option-parsing claims. Full GNU fallback status is documented
in `doc/gnu-extensions.md`.

### C flags

`-cflags` goes to the compiler for every translation unit; `-ldflags` goes to the
link step only. They are not interchangeable, and a library flag in `-cflags` is
accepted but may land in the wrong place on some toolchains.

```bash
v -cflags '-fsanitize=address' run main.v
v -ldflags '-L/usr/local/lib' run main.v
```

## Target

```bash
v -os windows -arch amd64 -shared build.c.v
v -b js main.v
v -b wasm32 main.v
```

`-b ext:<command>` keeps C code generation and replaces the final C
compile/link with `<command>`, one executable path (not a shell line). The
command gets `--c`, `--cc`, `--os`, `--arch`, `--emit` and `--out`. See
`doc/backends.md` and [the driver test](../../../driver/external_backend_test.v).

For a Windows C build with an explicit `-cc` and no `-arch`, V uses the compiler's
MinGW target from `-dumpmachine` to select x86, amd64 or arm64. This also applies
when writing C with `-o out.c`. An explicit `-arch` takes precedence, and `-cross`
keeps its portable behavior.

Supply `-arch` when `-cflags` or `CFLAGS` retarget the compiler, for example with
`-m32` or `--target=...`, or use a response file. V does not infer an architecture
from the compiler's default triple in those cases.

The target and override behavior is covered by
[windows_c_compiler_target_test.v](../../../driver/windows_c_compiler_target_test.v).

The JS and native backends are incomplete. Do not use them to check whether
portable V code compiles; use the `c` backend, and `$if` for the rest. See
`v-lang`'s `COMPTIME.md` for conditional code.

## Memory and GC

```bash
v -gc boehm run main.v      # default; tracing GC
v -gc none -prod build.c.v  # no GC, for a static binary
```

Portable C program output (`-cross`) omits Boehm by default. To keep Boehm in
the generated source, add `-gc boehm` (see [the regression test](../../cross_gc_test.v)).

A cross-compiled executable cannot keep Boehm, except for Linux amd64 executables
built on macOS, for which V compiles its bundled collector. For every other target,
an explicit `-gc boehm` or other Boehm mode is rejected, and the default prints a
warning and runs without a collector. Build natively for the target to keep the GC.

`-gc none` removes the collector entirely, which means no cycles, no finalisers
and no freeing of unreachable memory. It is a real constraint, not a switch to
flip casually. See [v-memory](../../v-memory/SKILL.md).

## Output

```bash
v -o out.exe main.v
v -o out.c main.v           # C only
v -o - main.v               # C to stdout
v -shared build.c.v         # a shared library
```

## Diagnostics

```bash
v -check file.v             # type-check, produce no binary
v -W error.v                # warnings as errors
v -cstrict file.v           # stricter C diagnostics
```

Use `-W` in CI to catch warnings. For example, `v -check` warns if a directory has
no V sources for the target. Adding `-W` or `-prod` makes that check fail.

## Coverage

```bash
v -no-skip-unused -coverage vcov/ test ./
v cover vcov/
```

`-coverage` instruments what the build emits: a counter per line point and per
function entry, written to the named directory when the program exits. It does
not produce a report — `v cover` reads what was written.

`-no-skip-unused` belongs with it. Without that flag a function nothing calls is
dropped from the build, so its coverage cannot be reported at all, and the
report cannot tell "not tested" from "not built".

## Where flags come from

1. the command line, before the subcommand
2. `VFLAGS` in the environment
3. `// vtest build:` constraints, when running through `v test` or `v build-tools`

When a flag appears to be ignored, check `VFLAGS` first — it is easy to forget it
is set.
