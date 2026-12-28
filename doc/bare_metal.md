# Bare metal and freestanding V

V can build a program with no host operating system under it: no C library
startup, no garbage collector, and a runtime that talks to the machine
directly. This document describes the *platform contract*: what a platform
module has to provide, how the process entry point is owned, and how the
current command-line flags compose.

The contract is being generalized into pluggable targets. The design is in
`rfcs/000-pluggable-targets-and-backends.md` of the `vlang/rfcs` repository,
and the work is tracked in
[vlang/v#35055](https://github.com/vlang/v/issues/35055). Entry ownership is
[vlang/v#34320](https://github.com/vlang/v/issues/34320); the Cortex-M startup
is [vlang/v#33735](https://github.com/vlang/v/issues/33735).

## What a platform module is

A platform module is a directory of V files that implements the runtime hooks
the freestanding `builtin` expects. Today it is selected with
`-platform <dir>` (or its older spelling, `-bare-builtin-dir <dir>`) and its
files are compiled as part of the `builtin` module, so they normally declare
`module builtin`.

The reference implementation is `vlib/builtin/linux_bare`; the per-OS bare
runtimes (`freebsd_bare`, `macos_bare`, ...) follow the same shape. A platform
directory replaces that runtime, it does not extend it.

## Directory layout

The layout is a convention, not an enforced rule: file selection is by suffix
and target, and every `.v` file in the directory is compiled.

```
my_platform/
  start.v        # entry: _start or main, stack setup, call main
  runtime.v      # panic, exit, TLS stubs, initializers
  allocator.v    # malloc/free, or a bump allocator
  syscalls.v     # optional: the syscall ABI; empty on bare metal
  atomics.c.v    # optional: C-level atomic primitives
```

- `start.v`: the entry, when the platform owns it. It sets up what the entry
  needs and calls `main`. Required unless the compiler provides the entry.
- `runtime.v`: `bare_panic`, `bare_backtrace`, `__exit`, TLS and initializer
  hooks. Required.
- `allocator.v`: `__malloc`, `__malloc_align`, `__free`, `__calloc`, `realloc`.
  Required unless `-noalloc` or a custom libc provides them.
- `syscalls.v`: the system call layer (`sys_call*`, `bf_*`). Only when the
  target has a kernel ABI.
- `atomics.c.v`: C-level atomics, when the C compiler cannot provide them as
  builtins. Optional.

Use a platform/backend suffix when a file is specific to one environment, for
example `atomics.c.v`, `start_arm32.v`, or `allocator_d_vlibc.v`.

## Required declarations per libc mode

The long-term contract is a list of declarations per libc mode. The manifest
that declares the mode is `-target` (see the integration section below); the
`provides` list is not implemented yet, so the modes describe the contract.

### `libc: none`

- An entry point, unless the target's `entry` names one the compiler provides.
- `panic` and `exit`.
- Allocation: `malloc`/`free`, or an explicit opt-out with `-noalloc`.
- `memcpy`, `memset`, `memmove`.
- `v_bare_tls_init` (it may be a no-op).
- The initializers hook.

### `libc: custom`

The same list, minus the declarations the custom libc provides. The libc
declares what it provides in a `provides` list.

### `libc: hosted`

Nothing is required: the host runtime is reused, exactly as a hosted target
does today. The module may still override individual functions.

### What `builtin` expects today

Without a manifest, the mode comes from the flags (`-freestanding`,
`-syscalls`, or neither) and the concrete hook list is the one
`vlib/builtin/linux_bare` implements:

| Hook | Purpose |
| --- | --- |
| `bare_print(buf &u8, len u64)` | Write to stdout. |
| `bare_eprint(buf &u8, len u64)` | Write to stderr. |
| `bare_panic(msg string)` | Print a panic and stop. |
| `bare_backtrace() string` | Return a backtrace, or say why there is none. |
| `__malloc`, `__malloc_align`, `__free`, `__calloc`, `realloc` | Allocation. |
| `memcpy`, `memset`, `memmove`, `memcmp`, `strlen` | C memory functions called directly. |
| `__exit(code int)` | Terminate, exported as `exit`. |
| `getchar`, `vsprintf`, `vsnprintf`, `__qsort` | The remaining C surface. |
| `v_bare_tls_init(initial_stack voidptr)` | Thread-local storage for a standalone entry. |
| initializers hook | Run V global/module initializers before `main`. |

A platform that leaves a hook out still compiles to C: the C backend emits a
prototype for the hooks it calls. It fails at link time if the image reaches
one, or if the C library linked into the image does not supply it.

## Entry ownership

A freestanding C program still needs a process entry point. The ownership
rules are from [vlang/v#34320](https://github.com/vlang/v/issues/34320):

- The C backend generates `_start` when the target is freestanding, the output
  is an executable, the target has a startup template row, and neither
  `v_bare_no_startup` nor `v_bare_custom_startup` is defined.
- The generated `_start` initializes TLS (`v_bare_tls_init`), runs the
  initializers, calls `main`, runs the finalizers and exits with `main`'s
  status.
- `v_bare_no_startup` opts out. It also excludes the runtime files that assume
  a C process ABI (argv/environment, TLS, initializers, thread startup), so a
  target that defines it must supply what it still needs.
- `v_bare_custom_startup` opts out of `_start` generation only. `-platform`
  and `-bare-builtin-dir` set it: the module in the directory owns the entry.

On a microcontroller the entry is a vector table, not a C `_start`, so the
platform supplies it. A Cortex-M core reads two words at address 0: the initial
stack pointer and the address of the reset handler. The vector table is the
entry, and `Reset_Handler` is what it calls:

```v ignore
@[cinit; export: 'vector_table'; _linker_section: '.vectors']
__global vector_table = [
	voidptr(&C._estack),      // initial stack pointer
	voidptr(Reset_Handler),   // reset entry
	// ... one handler per exception
]!
```

The linker script keeps `.vectors` at address 0 (`KEEP(*(.vectors))`), and
`Reset_Handler` initializes `.data` and `.bss`, calls `main` and exits through
semihosting. A platform like this sets `v_bare_custom_startup` (through
`-platform`) and, when it replaces the whole process ABI rather than just
`_start`, adds `-d v_bare_no_startup`. The full example is in
`examples/bare_metal/cortex_m/`.

## How the flags compose

**`-freestanding`** defines `freestanding`. It selects the no-host-runtime
branches of `vlib`, drops the garbage collector and, unless `v_bare_libc` is
set, links without the C runtime (`-nostdlib`). The C backend generates
`_start` for known targets.

**`-syscalls`, `-bare`** defines `syscalls`. It adds the bare runtime while
keeping libc: libc supplies process startup, TLS, pthreads and stdio, and V uses
the bare syscall routes. It also defines `freestanding` and, for a libc-backed
build, `v_bare_libc` and `v_bare_no_startup`. `-bare` is an alias.

**`-bare-builtin-dir <dir>`** replaces the per-OS bare runtime with `<dir>`. It
must be used with `-freestanding` or `-syscalls`, and sets
`v_bare_custom_startup`.

**`-platform <dir>`** is the general spelling of `-bare-builtin-dir`: same
requirements, same runtime selection, and it does not imply a profile. It
cannot be combined with `-bare-builtin-dir`. When the directory also holds the
program, the program's explicit inputs are not compiled a second time. A target
manifest with `libc: none` enables the freestanding profile, so `-platform` may
then be used without `-freestanding`.

**`-no-system-libc`** disables automatic CRT/libc linkage independently of
the runtime selection. **`-vlibc`** enables the `vlibc_*` API with the regular
runtime, and **`-shim-libc`** is an alias for `-vlibc -no-system-libc`.

**`-target-libc-headers`** means the target supplies its own C headers, so V
includes them instead of restating them. A kernel or a newlib toolchain is the
case.

The common combinations:

```sh
v -freestanding main.v
# vlib's per-OS bare runtime, and the C backend generates _start.

v -freestanding -platform my_platform/ main.v
# The platform module replaces the per-OS runtime and owns the entry.

v -freestanding -bare-builtin-dir my_platform/ main.v
# The same, with the older spelling of -platform.

v -syscalls main.v
# Bare syscall routes, with libc startup and TLS.

v -platform my_platform/ main.v
# Error: -platform must be used with -freestanding or -syscalls.
```

`-freestanding` is not supported for a Windows target yet, because there is no
`windows_bare` runtime. Generating C for a Linux target from Windows works:
`v -cc gcc -os linux -arch amd64 -freestanding -o out.c main.v`.

## Examples

- `examples/freestanding/linux_amd64_hello/`: the smallest freestanding
  program, with V's Linux bare runtime.
- `examples/bare_metal/cortex_m/`: a platform module with a vector table,
  `Reset_Handler`, a bump allocator and ARM semihosting, built with
  `arm-none-eabi-gcc` and run under `qemu-system-arm`.
- `examples/embedded/cortex_m/`: the same board with the runtime hooks in a
  classic `-bare-builtin-dir` layout.

## Integration with target manifests

A target manifest ([targets.md](targets.md)) describes a platform as data. Paired
with a platform module, it can compile for a target the compiler does not know:

```json
{
  "schema": 1,
  "name": "myboard",
  "os": "none",
  "family": "bare",
  "arch": "arm32",
  "libc": "none",
  "threads": false,
  "entry": "_start",
  "linker_script": "link.ld",
  "platform_dir": "platform"
}
```

```sh
v -target myboard/target.json -o firmware.elf src/main.v
v -target myboard/target.json -platform other_runtime/ src/main.v
v -target myboard/target.json -dump-target
```

The manifest selects the runtime: `platform/` replaces the per-OS bare runtime
exactly as `-platform` does, and `-platform` on the command line wins over
`platform_dir`. `libc: none` turns on the freestanding profile without an extra
`-freestanding` (the same internal defines) and requires a platform directory.
A platform directory always records `v_bare_custom_startup`, so the C backend
never emits `_start` beside it: the platform module owns the entry, as described
in [vlang/v#34320](https://github.com/vlang/v/issues/34320). `defines` and
`preludes` are applied; `linker_script` and `entry` become `-Wl,-T` and
`-Wl,-e` at the final link, and `threads: false` adds the `no_threads` define.
`-dump-target` prints the resolved manifest, platform directory and profile.

## Status

`-target` and `-dump-target` are implemented, and a manifest now pairs with
`-platform` (see above). The `provides` list and the contract test for the
required declarations are still planned; the pointer width and endianness are
applied, while `long`, `int`, `char_signed` and the suffix families are printed,
not applied. A custom C toolchain comes from #32356.
Follow [vlang/v#35055](https://github.com/vlang/v/issues/35055) for the
remaining phases.
