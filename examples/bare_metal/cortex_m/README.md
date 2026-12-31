# V on Cortex-M with a platform module

A minimal bare-metal V program for a Cortex-M3, run under QEMU. It shows the
platform contract in `doc/bare_metal.md`: the program brings its own runtime
directory, and that directory owns the process entry point.

The board is the QEMU `lm3s6965evb` machine: 256 KiB of flash at address 0,
64 KiB of SRAM at `0x20000000`, and ARM semihosting for output and exit.

## Files

| File | Role |
| --- | --- |
| `main.v` | The program. |
| `start.v` | Platform module: vector table, `Reset_Handler`, output hooks, allocator. |
| `start.c` | The C leaves: ARM semihosting, linker-symbol accessors and newlib stubs. |
| `link.ld` | Memory map and section placement. |

`-platform examples/bare_metal/cortex_m` compiles every `.v` file in this
directory as part of `builtin`, except the explicit input (`main.v`), which is
compiled once as the program. That is why the program can live beside its
platform module.

## Prerequisites

- `arm-none-eabi-gcc` (the ARM GNU toolchain, with newlib)
- `qemu-system-arm`

## Build

From the root of the V repository:

```sh
v -cc arm-none-eabi-gcc -os linux -arch arm32 -freestanding -target-libc-headers \
  -platform examples/bare_metal/cortex_m -enable-globals \
  -cflags "-mcpu=cortex-m3 -mthumb" \
  -ldflags "-static -T $PWD/examples/bare_metal/cortex_m/link.ld -lc -lgcc" \
  -o examples/bare_metal/cortex_m/cortex_m.elf examples/bare_metal/cortex_m/main.v
```

- `-os linux -arch arm32` selects V's bare runtime family and 32-bit ARM code
  generation. No Linux kernel is involved; the platform module supplies the
  runtime.
- `-freestanding` drops the host runtime and libc startup.
- `-target-libc-headers` uses the toolchain's own newlib headers.
- `-platform` selects this directory as the platform module and marks it as
  the owner of the entry point.
- `-enable-globals` is needed for `__global` (the vector table and the heap).
- The linker script path is absolute because V runs the linker from its
  temporary build directory.

## Run

```sh
qemu-system-arm -M lm3s6965evb -kernel examples/bare_metal/cortex_m/cortex_m.elf \
  -nographic -semihosting-config enable=on,target=native
```

Expected output:

```
Hello from V on Cortex-M!
1 + 2 = 3
```

Exit status 0 means the program returned through semihosting. Status 2 means a
fault handler ran.

## How it works

On reset the Cortex-M core reads the first two words at address 0: the initial
stack pointer and the reset entry. `link.ld` keeps the `.vectors` section there,
and `start.v` fills it:

- `vector_table` is a `__global` fixed array with
  `@[cinit; _linker_section: '.vectors']`, so it becomes a static C initializer
  in that section. Its first slot is `&C._estack`, a linker symbol.
- `Reset_Handler` copies `.data` from its flash load address, zeroes `.bss`,
  calls the C `main` that V generated, and exits through semihosting.
- `Default_Handler` is installed on every fault vector and exits with status 2
  instead of hanging.
- `start.c` provides the ARM semihosting `bkpt 0xAB` calls and the newlib
  system-call stubs; V's C backend has no ARM inline assembly, so those leaves
  stay in C.

## Generating C on another host

The V parts can be generated anywhere; only the C compile and link need the
ARM toolchain. From Windows, for example:

```powershell
.\v.exe -cc gcc -os linux -arch arm32 -freestanding -target-libc-headers `
  -platform examples/bare_metal/cortex_m -enable-globals `
  -o out.c examples/bare_metal/cortex_m/main.v
```

## Limits

This is an emulator example, not a board port: no interrupt handlers beyond
the fault traps, no clock or peripheral drivers, and it has not been run on
real hardware. `lm3s6965evb` is the only machine `link.ld` describes.
