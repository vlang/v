# V on Cortex-M

A minimal bare-metal V program for a Cortex-M3, run under QEMU. It demonstrates
that V can build firmware with no operating system: V's `-freestanding` mode
provides the language runtime, a small `bare/` directory supplies the platform
hooks (output, heap, startup), and ARM semihosting carries the output.

## Prerequisites

- `arm-none-eabi-gcc` (the ARM GNU toolchain)
- `qemu-system-arm`

Both are optional for the repository: `hello_test.v` skips when either is
missing.

## Build

From the root of the V repository (PowerShell):

```powershell
.\v.exe -cc arm-none-eabi-gcc -os linux -arch arm32 -freestanding `
  -target-libc-headers `
  -bare-builtin-dir examples/embedded/cortex_m/bare `
  -enable-globals `
  -cflags "-mcpu=cortex-m3 -mthumb" `
  -ldflags "-static -T $PWD/examples/embedded/cortex_m/lm3s6965.ld -lc -lgcc" `
  -o examples/embedded/cortex_m/hello.elf examples/embedded/cortex_m/hello.v
```

The linker script path must be absolute: V runs the linker from its temporary
build directory.

## Run

```powershell
qemu-system-arm -M lm3s6965evb -kernel examples/embedded/cortex_m/hello.elf `
  -nographic -semihosting-config enable=on,target=native
```

Expected output:

```
Hello from V on Cortex-M!
1 + 2 = 3
```

The firmware uses semihosting `SYS_EXIT_EXTENDED` to return status 0 on success
and status 2 if the default fault handler runs.

## How it works

- `hello.v` is ordinary V. `-freestanding` compiles it without a C library's
  startup or the V code paths that assume an operating system.
- `bare/bf.c.v` provides the output and exit hooks V's runtime calls. Output
  goes through semihosting, `bkpt 0xAB` with the operation in `r0`.
- `bare/alloc.v` is a bump allocator over a static 32 KiB heap.
- `bare/startup.c` holds the vector table, the reset handler (copies `.data`,
  zeroes `.bss`, calls `main`) and the newlib system-call stubs.
- `lm3s6965.ld` places the vector table at address 0 and the stack at the top of
  the 64 KiB SRAM of the QEMU `lm3s6965evb` board.

Newlib supplies `memcpy`, `memset`, `strlen` and friends; the stubs in
`startup.c` connect its file I/O to semihosting.

## Limits

This is an emulator example, not a board port: it has no interrupt handlers
beyond fault traps, no clock or peripheral drivers, and has not been run on
real hardware. The QEMU `lm3s6965evb` machine is the only target the linker
script describes.
