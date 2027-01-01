/* CPU feature probes for vlib/simd/archsimd. */
#ifndef VLIB_SIMD_ARCHSIMD_ARCHSIMD_H
#define VLIB_SIMD_ARCHSIMD_ARCHSIMD_H

/*
 * The vector operations themselves come from vlib/simd/simd.h; this header
 * declares no vector types or intrinsics. It only reports CPU features so
 * callers can decide whether the current build target can use them.
 *
 * With gcc and clang, __builtin_cpu_supports checks the running CPU. The
 * compiler flags used to build the program (-mavx2, -mavx512f, ...) still
 * decide which instructions are actually emitted. Other C compilers use the
 * target's compile-time macros as a conservative fallback.
 */

#if defined(__x86_64__) || defined(__i386__)

#if defined(__GNUC__) || defined(__clang__)
#define V_ARCHSIMD_CPU_SUPPORTS(feature) __builtin_cpu_supports(feature)
#else
#define V_ARCHSIMD_CPU_SUPPORTS(feature) 0
#endif

static inline int v_archsimd_has_avx(void) {
#if defined(__AVX__)
	return 1;
#else
	return V_ARCHSIMD_CPU_SUPPORTS("avx");
#endif
}

static inline int v_archsimd_has_avx2(void) {
#if defined(__AVX2__)
	return 1;
#else
	return V_ARCHSIMD_CPU_SUPPORTS("avx2");
#endif
}

static inline int v_archsimd_has_avx512(void) {
#if defined(__AVX512F__) && defined(__AVX512VL__)
	return 1;
#else
	return V_ARCHSIMD_CPU_SUPPORTS("avx512f") && V_ARCHSIMD_CPU_SUPPORTS("avx512vl");
#endif
}

#else

static inline int v_archsimd_has_avx(void) { return 0; }
static inline int v_archsimd_has_avx2(void) { return 0; }
static inline int v_archsimd_has_avx512(void) { return 0; }

#endif

#endif
