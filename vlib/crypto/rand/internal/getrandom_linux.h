#ifndef V_CRYPTO_RAND_GETRANDOM_LINUX_H
#define V_CRYPTO_RAND_GETRANDOM_LINUX_H

#if defined(__linux__)

/*
 * v_crypto_getrandom fills `buf` with `n` random bytes, like getrandom(2) with no
 * flags. Using libc allows its platform-specific optimizations, including vDSO
 * support where available. If the compiler cannot find <sys/random.h>, use the
 * syscall as before. Both paths retain getrandom(2)'s return value and flags.
 */
#if (defined(__V_HEADERLESS_LIBC) && __V_HEADERLESS_LIBC) || defined(CUSTOM_DEFINE_v3_headerless_bootstrap)
// The bootstrap preamble supplies size_t and SYS_getrandom. System headers
// would redeclare its libc types.
long syscall(long, ...);
#else
#include <unistd.h>
#include <sys/syscall.h>

// Bionic's libc wrapper requires API 28; Android uses the syscall at every API level.
#if defined(__has_include) && !defined(__ANDROID__)
#if __has_include(<sys/random.h>)
#include <sys/random.h>
#define V_CRYPTO_RAND_LIBC_GETRANDOM 1
#endif
#endif
#endif

static inline long v_crypto_getrandom(void* buf, size_t n) {
#ifdef V_CRYPTO_RAND_LIBC_GETRANDOM
	return (long)getrandom(buf, n, 0);
#else
	return syscall(SYS_getrandom, buf, n, 0);
#endif
}

#endif /* __linux__ */

#endif
