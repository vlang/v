# Hello world, freestanding, Linux amd64

A minimal V program with no C library and no garbage collector. The V bare
runtime in `vlib/builtin/linux_bare` provides the process entry point
(`_start`), the Linux syscalls, the allocator and the output hooks, so the
program talks to the kernel directly.

## Build and run on Linux amd64

```sh
v -cc gcc -freestanding -o hello main.v
./hello
```

Expected output:

```
hello from freestanding V
```

`-freestanding` selects the no-host-runtime branches of `vlib`, links without
the C runtime (`-nostdlib`) and lets the C backend generate `_start`. See
`v help build-c` for the other bare flags.

## Generate C on a non-Linux host

The target is Linux amd64, so name it explicitly when the host is something
else. On Windows:

```powershell
.\v.exe -cc gcc -os linux -arch amd64 -freestanding -o out.c main.v
```

`out.c` is the standalone translation unit: it carries `_start`, the syscall
wrappers and the program. Without `-os linux`, V refuses `-freestanding` on a
Windows target, because there is no Windows bare runtime yet.

## Related

- `-platform <dir>`: supply your own runtime hooks instead of `linux_bare`
  (see `doc/bare_metal.md`).
- `vlang/v#35055`: the pluggable targets and backends tracking issue.
