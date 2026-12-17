# v-atomics

Low-level atomic operations for V implemented with native inline assembly where V supports it, and
a documented C `stdatomic` fallback elsewhere. The module remains experimental (`x.` namespace).
The `sync` and `builtin` modules continue to use their existing C atomics.

## Architecture matrix

| Architecture | Implementation | Orderings |
|--------------|----------------|-----------|
| amd64 | native inline assembly (existing) | plain movs for relaxed/acquire/release, locked form for seq_cst |
| i386 | native inline assembly (existing; `cmpxchg8b` for 64-bit, no MMX needed) | plain movs for relaxed/acquire/release, locked form for seq_cst |
| arm64 | native LL/SC (`ldaxr`/`stlxr`) | relaxed uses `ldr`/`str`/`ldxr`/`stxr`; `dmb ish` for seq_cst |
| rv64 | native `lr`/`sc` with `.aqrl` | fences per ordering |
| ppc (32-bit) | native `lwarx`/`stwcx.` for 32-bit; C fallback for 64-bit | full barrier when non-relaxed |
| arm32 | native `ldrex`/`strex` for 32-bit; C fallback for 64-bit | `dmb ish` when non-relaxed |
| ppc64, ppc64le | native `lwarx`/`ldarx` with `stwcx.`/`stdcx.` | `sync` when non-relaxed |
| s390x | native `cs`/`csg` | `bcr 15,0` when non-relaxed |
| loongarch64 | native `ll`/`sc` | `dbar 0` when non-relaxed |
| sparc64 | native `cas`/`casx` | `membar #Sync` when non-relaxed |
| rv32 | documented C `stdatomic` fallback (`atomics.fallback.c.v`) | C seq_cst for every ordering |
| wasm32 | unsupported: neither inline asm nor the fallback is available; using the module fails at compile time | — |

The C fallback (all word operations on rv32, and the 64-bit operations on arm32 and ppc) reuses
the existing bundled C atomic headers and `libatomic` linkage; it does not remove or alter any
existing C atomic path.

## Platforms and backends

- C backend: supported on every architecture in the matrix above with GCC or Clang, which accept
  GNU inline assembly. Windows amd64 and Linux amd64 were run natively; the other architectures
  were run under QEMU. macOS is only expected to work through the arm64 implementation, since
  the amd64/i386 assembly calls `panicUnaligned`, whose Mach-O symbol is `_panicUnaligned`; it
  has not been validated on macOS hardware.
- C backend with MSVC (`-cc msvc`): unsupported. MSVC has no GNU inline assembly, so building the
  module fails with `inline assembly is not supported when the C compiler is MSVC`.
- C backend with tcc: not validated for this module.
- Native backend (amd64/arm64): not usable yet; the native backend currently fails when compiling
  the module.
- JS and WASM backends: unsupported. V has no inline-assembly lowering for them, so importing the
  module fails at compile time.

## Types and operations

The full operation set (`load`, `store`, `add`, `swap`, `cas`, `and`, `or`) is available for
`i8`, `i16`, `i32`, `i64`, `u8`, `u16`, `u32` and `u64` on every architecture above. Both the
generic API and explicit per-type functions such as `load_i16` and `or_u8` are provided; the latter
always use sequential consistency.

Narrow types (`i8`, `i16`, `u8`, `u16`) use sequentially consistent byte and halfword
operations from the bundled C atomic helpers. These operations access only the addressed
value, including on big-endian targets. `isize` and `usize` are also accepted as
pointer-sized types; V marks them deprecated, so prefer the explicit widths.

`Atomic[T]` provides the same operations as methods:

```v ignore
import x.atomics

a := atomics.new_atomic(u64(0))
a.add(u64(1), .seq_cst)
assert a.load(.seq_cst) == 1
```

The wrapped value must keep a stable address: do not copy or move an `Atomic` while another
thread can access it.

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
ordering than requested is permitted by the memory model. On x86 a plain load is acquire and a plain
store is release, so only seq_cst uses the locked instructions; the C fallback always uses seq_cst,
and the native non-x86 paths add full barriers for seq_cst while relaxed omits them. On RV64,
every non-relaxed store includes a release fence or a stronger barrier, including stores using
`.acq_rel`.

All pointers must be naturally aligned. The legacy amd64/i386 functions still panic on
misalignment; the generic API documents the requirement.

## Tests and validation

- `ordering_test.v` covers all seven operations, all eight types and all five orderings.
- `arm64_test.v`, `rv64_test.v`, `arm32_test.v`, `ppc_test.v`, `ppc64_test.v`, `ppc64le_test.v`,
  `s390x_test.v`, `loongarch64_test.v` and `sparc64_test.v` contain per-architecture smoke tests.
- `asm_clobber_test.v` checks all files containing inline assembly.
- Every supported target was cross-compiled in Linux and the tests were executed under the
  matching QEMU user-mode emulator (amd64 natively). The same suite passes with `-prod`.

## Benchmarks

`benchmarks/atomic_benchmark.v` compares the legacy native operations with the C `stdatomic`
baseline on amd64/i386. `benchmarks/ordering_benchmark.c.v` compares generic ordered operations
with the C baseline, is portable to every architecture above, and honours `ATOMICS_BENCH_ITERS`.
It was executed for all supported targets under QEMU; emulated timings are not performance data.
