# v-atomics

Low-level atomic operations for V implemented with native inline assembly where V supports it, and
a documented C `stdatomic` fallback elsewhere. The module remains experimental (`x.` namespace).
This PR only extends the module; it does not migrate `sync` or `builtin` to use it, remove the C
atomic path, or change any existing un-suffixed function.

## Architecture matrix

| Architecture | Implementation | Orderings |
|--------------|----------------|-----------|
| amd64 | native inline assembly (existing) | seq_cst instructions for all orderings |
| i386 | native inline assembly (existing, MMX for 64-bit) | seq_cst instructions for all orderings |
| arm64 | native LL/SC (`ldaxr`/`stlxr`) | acquire/release; `dmb ish` for seq_cst |
| rv64 | native `lr`/`sc` with `.aqrl` | fences per ordering |
| ppc (32-bit) | native `lwarx`/`stwcx.` for 32-bit and C fallback for 64-bit | full barrier when non-relaxed |
| arm32 | native `ldrex`/`strex` for 32-bit and C fallback for 64-bit | full barrier when non-relaxed |
| ppc64, ppc64le | native `lwarx`/`ldarx` with `stwcx.`/`stdcx.` | `sync` when non-relaxed |
| s390x | native `cs`/`csg` | `bcr 15,0` when non-relaxed |
| loongarch64 | native `ll`/`sc` | `dbar 0` when non-relaxed |
| sparc64 | native `cas`/`casx` | `membar #Sync` when non-relaxed |
| rv32 | documented C `stdatomic` fallback (`atomics.fallback.c.v`) | C seq_cst for every ordering |
| wasm32 | unsupported: neither inline asm nor the fallback is available; using the module fails at compile time | — |

The C fallback (rv32, and the 64-bit primitives on arm32/ppc) reuses the existing bundled C
atomic headers and `libatomic` linkage; it does not remove or alter any existing C atomic
path. Native inline assembly for six further targets
relies on the C-backend lowering added in the companion compiler PR.

## Types and operations

The full operation set (`load`, `store`, `add`, `swap`, `cas`, `and`, `or`) is available for
`i8`, `i16`, `i32`, `i64`, `u8`, `u16`, `u32` and `u64` on every architecture above. Both the
generic API and explicit per-type functions such as `load_i16` and `or_u8` are provided; the latter
always use sequential consistency.

Narrow types (`i8`, `i16`, `u8`, `u16`) are implemented with masked 32-bit CAS on the containing
aligned word. They are atomic with respect to other `x.atomics` operations on the same word, but
not with respect to plain non-atomic accesses to neighbouring bytes. `isize`/`usize` are not
special-cased; use `i64`/`u64` on 64-bit targets or `i32`/`u32` on 32-bit targets.

## Memory ordering

An additive generic API takes an explicit `Ordering`:

```v ignore
import x.atomics

mut value := i32(0)
atomics.store(&value, 42, .relaxed)
old := atomics.swap(&value, 7, .acq_rel)
if atomics.cas(&value, old, 8, .seq_cst) {
	println('updated')
}
_ = atomics.add(&value, 1, .release)
_ = atomics.and(&value, 0x0f, .acquire)
_ = atomics.or_(&value, 0x10, .relaxed) // `or` is a V keyword
```

The values are `.relaxed`, `.acquire`, `.release`, `.acq_rel` and `.seq_cst`. Providing a stronger
ordering than requested is permitted by the memory model: x86 and the C fallback use seq_cst
instructions for every ordering, and the native non-x86 paths add full barriers for seq_cst while
relaxed omits them. Dedicated weaker fast paths can be added in later PRs.

All pointers must be naturally aligned. The legacy amd64/i386 functions still panic on
misalignment; the generic API documents the requirement.

## Tests and validation

- `ordering_test.v` covers all seven operations, all eight types and all five orderings.
- `arm64_test.v`, `rv64_test.v`, `arm32_test.v`, `ppc_test.v`, `ppc64_test.v`, `ppc64le_test.v`,
  `s390x_test.v`, `loongarch64_test.v` and `sparc64_test.v` contain per-architecture smoke tests.
  All nine now exercise native inline assembly rather than the C fallback.
- `asm_clobber_test.v` checks all files containing inline assembly.
- Every supported target was cross-compiled in Linux and the tests were executed under the
  matching QEMU user-mode emulator (amd64 natively). The same suite passes with `-prod`.

## Benchmarks

`benchmarks/atomic_benchmark.v` compares the legacy native operations with the C `stdatomic`
baseline on amd64/i386. `benchmarks/ordering_benchmark.c.v` compares generic ordered operations
with the C baseline, is portable to every architecture above, and honours `ATOMICS_BENCH_ITERS`.
It was executed for all supported targets under QEMU; emulated timings are not performance data.
