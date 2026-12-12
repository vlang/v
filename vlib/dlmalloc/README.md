## Description

`dlmalloc` is a V port of Doug Lea's malloc, a general-purpose heap
allocator. It backs the bare-metal and freestanding runtimes (for example
`linux_bare`, `macos_bare` and the BSD bare targets), where no libc allocator
is available. The platform files `dlmalloc_sys_nix.c.v` and
`dlmalloc_sys_windows.c.v` provide the system memory behind it.

## API

- `new(system_allocator)` creates a `Dlmalloc` instance on top of an `Allocator`.
- `Dlmalloc.malloc(size)`, `.calloc(size)`, `.realloc(oldmem, bytes)`,
  `.free_(mem)` and `.memalign(alignment, bytes)` allocate and release memory.
- `malloc`, `calloc`, `realloc`, `free` and `memalign` do the same through the
  process-wide `global` instance, mirroring the C library names.

The functions work with raw pointers, so they are marked `@[unsafe]`.

```v
import dlmalloc

fn main() {
	unsafe {
		ptr := dlmalloc.malloc(64)
		assert ptr != nil
		dlmalloc.free(ptr)
	}
}
```
