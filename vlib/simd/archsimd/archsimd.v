// archsimd provides an experimental, architecture-specific layer of fixed-width
// SIMD vector types and operations. It complements the portable `simd` module
// and mirrors Go's `simd/archsimd` package (golang/go#73787).
//
// The vector types are opt-in: build with `-d archsimd`. They are non-portable
// and exist only on the supported architectures listed in README.md. Use the
// `simd` module when portability across architectures and backends matters.
module archsimd

// X86Features reports AMD64 CPU features, mirroring Go's archsimd.X86.
// Every method returns false when the target architecture is not amd64.
pub struct X86Features {}

// x86 provides the AMD64 feature probes.
pub const x86 = X86Features{}

// Arm64Features reports ARM64 CPU features. Every method returns false when
// the target architecture is not arm64.
pub struct Arm64Features {}

// arm64 provides the ARM64 feature probes.
pub const arm64 = Arm64Features{}

// avx reports whether the AMD64 AVX feature is available. On non-C backends
// the vector types fall back to scalar code, so it returns false there.
pub fn (_ X86Features) avx() bool {
	$if @BACKEND == 'c' {
		return native_x86_has_avx()
	} $else {
		return false
	}
}

// avx2 reports whether the AMD64 AVX2 feature is available. When true, AVX is
// available as well.
pub fn (_ X86Features) avx2() bool {
	$if @BACKEND == 'c' {
		return native_x86_has_avx2()
	} $else {
		return false
	}
}

// avx512 reports whether the AMD64 AVX512F and AVX512VL features are
// available. When true, AVX and AVX2 are available as well.
pub fn (_ X86Features) avx512() bool {
	$if @BACKEND == 'c' {
		return native_x86_has_avx512()
	} $else {
		return false
	}
}

// neon reports whether AArch64 AdvSIMD (NEON) is available.
pub fn (_ Arm64Features) neon() bool {
	$if arm64 {
		return true
	} $else {
		return false
	}
}
