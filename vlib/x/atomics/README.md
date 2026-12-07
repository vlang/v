# v-atomics

Low-level atomic operations for V implemented with native inline assembly, without relying on C
FFI or `libatomic`. The module remains experimental (`x.` namespace). This PR only extends the
module; it does not migrate `sync` or `builtin` to use it.

## Supported architectures and types

| Architecture | Status | Notes |
|--------------|--------|-------|
| amd64 | existing | MMX not required |
| i386 | existing | MMX required for 64-bit operations |
| arm64 | new | ARMv8 LL/SC; works on macOS and Linux/Android |
| rv64 | new | Requires the RISC-V `A` extension |

The full operation set (`load`, `store`, `add`, `swap`, `cas`, `and`, `or`) is available for
`i8`, `i16`, `i32`, `i64`, `u8`, `u16`, `u32` and `u64` on every supported architecture.

Narrow types (`i8`, `i16`, `u8`, `u16`) are implemented with masked 32-bit CAS on the containing
aligned word. They are atomic with respect to other `x.atomics` operations on the same word, but
not with respect to plain non-atomic accesses to neighbouring bytes. `isize`/`usize` are not
special-cased; use `i64`/`u64` on 64-bit targets or `i32`/`u32` on 32-bit targets.

## Memory ordering

Existing un-suffixed functions (`load_i32`, `add_u64`, ...) keep their sequential-consistency
semantics and are unchanged.

An additive generic API takes an explicit `Ordering`:

```v ignore
import x.atomics

mut value := i32(0)
atomics.store(&value, 42, .relaxed)
old := atomics.swap(&value, 7, .acq_rel)
if atomics.cas(&value, old, 8, .seq_cst) {
	println('updated')
}
_ = atomics.add(&value, 1, .release) // returns the new value
_ = atomics.and(&value, 0x0f, .acquire) // returns the old value
_ = atomics.or_(&value, 0x10, .relaxed) // `or` is a V keyword
```

`Ordering` values are `.relaxed`, `.acquire`, `.release`, `.acq_rel` and `.seq_cst`.

Mapping per architecture:

- amd64/i386: x86 TSO already provides the needed ordering; the seq_cst instructions are used
  for every ordering (stronger than requested, always correct).
- arm64: `ldar`/`stlr`/`ldaxr`/`stlxr`; `.seq_cst` adds `dmb ish`. Relaxed is strengthened to
  acquire/release, acquire and release to acq_rel.
- rv64: `lr`/`sc` with `.aqrl`; `.relaxed` emits no fences, `.release`/`.acquire` use the
  appropriate `fence`, and `.seq_cst` uses `fence rw,rw`.

Providing a stronger ordering than requested is permitted by the memory model. Weaker variants
may get dedicated fast paths in future PRs.

All pointers must be naturally aligned. Unaligned atomics are not supported by the new generic
API; the legacy amd64/i386 functions still panic on misalignment.

## Validation

The arm64 and rv64 implementations were cross-compiled in a Linux environment and executed under
`qemu-aarch64-static` and `qemu-riscv64-static`. All architectures, types and orderings are covered
by `ordering_test.v`; `arm64_test.v` and `rv64_test.v` contain architecture-specific smoke tests.

## Benchmarks

`benchmarks/atomic_benchmark.v` compares the legacy native operations with the C `stdatomic`
baseline on amd64/i386. `benchmarks/ordering_benchmark.c.v` compares generic ordered operations
with the C baseline and is portable to the new architectures.
