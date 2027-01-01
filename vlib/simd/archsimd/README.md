# archsimd (experimental)

`simd.archsimd` is an experimental, architecture-specific SIMD layer that mirrors Go's
`simd/archsimd` package ([golang/go#73787](https://github.com/golang/go/issues/73787)).
It complements V's portable, fixed-width `simd` module
([golang/go#78902](https://github.com/golang/go/issues/78902)), which should be preferred
for portable code.

**This API is experimental and non-portable.** Import it only on a supported architecture,
and opt in with `-d archsimd` (analogous to Go's `GOEXPERIMENT=simd`). Without the flag,
only the CPU feature probes are compiled.

The module lives at `vlib/simd/archsimd` to mirror Go's `simd/archsimd` path and V's
directory-hierarchy import rule: the file declares `module archsimd`, and
`import simd.archsimd` binds `archsimd`, so it can be used alongside `import simd`
without an import alias.

```v ignore
import simd.archsimd

fn main() {
	a := archsimd.splat_float32x4(2)
	b := archsimd.load_float32x4([f32(1), 2, 3, 4])!
	mut dst := [f32(0), 0, 0, 0]
	a.mul(b).store(mut dst)!
	println(dst) // [2.0, 4.0, 6.0, 8.0]
}
```

## Types and operations

Every vector type wraps the matching `simd` type and provides `add`, `sub`, `mul`, `store`
and `to_array`, plus a `splat_<type>` constructor and a `load_<type>` function. `load_*`
and `store` return an error when the slice is shorter than the vector; Go's equivalents
panic. Integer lanes wrap on overflow; float operations follow IEEE 754.

| Type | Lanes | Architectures |
| --- | --- | --- |
| `Float32x4` | 4 `f32` (128-bit) | amd64, arm64 (Neon) |
| `Int8x16` | 16 `i8` (128-bit) | amd64 |
| `Float64x8` | 8 `f64` (512-bit) | amd64 |

CPU feature probes are available on all architectures (`archsimd.x86.avx()`,
`archsimd.x86.avx2()`, `archsimd.x86.avx512()`, `archsimd.arm64.neon()`); they return
`false` on architectures where the feature does not exist.

## Lowering and limitations

This is a small, honest subset of Go's intrinsics, not a compiler intrinsic layer. V does
not recognize these methods as single machine instructions. Instead, they reuse
`vlib/simd`'s helpers, so lowering follows the C compiler's target flags:

- C backend with gcc or clang: `simd.h` declares GCC/Clang vector extensions
  (`__attribute__((vector_size(N)))`). On amd64, `-cflags -mavx2` and
  `-cflags -mavx512f` select AVX2 and AVX-512 instructions; on arm64, clang and gcc
  emit Neon instructions.
- V's ARM64 backend (`-b arm64`): `Float32x4` arithmetic is lowered to single Neon
  instructions by `vlib/v/gen/arm64/gen.v`, via `simd.F32x4`.
- TCC, MSVC, `-cflags -DV_SIMD_FORCE_SCALAR`, and other backends: scalar loops from
  `vlib/simd`, with the same results.

`archsimd.x86.avx2()` and `archsimd.x86.avx512()` use `__builtin_cpu_supports` on gcc and
clang and compile-time macros elsewhere. A `true` result reports CPU/target capability,
not that the current binary was compiled with those instructions enabled.

Go's `simd/archsimd` also defines opaque mask types, shuffles, conversions, and hundreds
of instruction-specific operations; none of those are provided here. There is no runtime
CPU-feature dispatch and no automatic selection of ISA-specific implementations.

See the [portable `simd` documentation](../README.md) for the full vector semantics and
lowering details.
