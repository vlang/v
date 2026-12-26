// viltrum_mul128 returns the high 64 bits of a * b and stores the low ones in *lo: one
// instruction where the compiler has 128-bit integers, four 32-bit products elsewhere.
#ifndef VILTRUM_MUL128_H
#define VILTRUM_MUL128_H
#include <stdint.h>
static inline uint64_t viltrum_mul128(uint64_t a, uint64_t b, uint64_t *lo) {
#if defined(__SIZEOF_INT128__)
	unsigned __int128 p = (unsigned __int128)a * b;
	*lo = (uint64_t)p;
	return (uint64_t)(p >> 64);
#else
	uint64_t a0 = a & 0xffffffffu, a1 = a >> 32, b0 = b & 0xffffffffu, b1 = b >> 32;
	uint64_t w0 = a0 * b0;
	uint64_t t = a1 * b0 + (w0 >> 32);
	uint64_t w1 = (t & 0xffffffffu) + a0 * b1;
	*lo = a * b;
	return a1 * b1 + (t >> 32) + (w1 >> 32);
#endif
}
// Shifts by a variable count, which V 0.5.2 wraps in a range check per use (n < 64 here).
static inline uint64_t viltrum_jshl64(uint64_t x, int n) { return x << n; }
static inline uint64_t viltrum_jshr64(uint64_t x, int n) { return x >> n; }
// viltrum_f2u truncates x, which the caller keeps in [0, 2^64): V's u64(x) checks the
// range on every use.
static inline uint64_t viltrum_f2u(double x) { return (uint64_t)x; }
// viltrum_digits64 is how many decimal digits n has (1 for 0): a bit scan guesses
// floor(log10) from the bit length (1233/4096 ~ log10 2), one compare corrects it.
static inline int viltrum_digits64(uint64_t n) {
	static const uint64_t p10[20] = {1ull, 10ull, 100ull, 1000ull, 10000ull, 100000ull,
		1000000ull, 10000000ull, 100000000ull, 1000000000ull, 10000000000ull,
		100000000000ull, 1000000000000ull, 10000000000000ull, 100000000000000ull,
		1000000000000000ull, 10000000000000000ull, 100000000000000000ull,
		1000000000000000000ull, 10000000000000000000ull};
	uint64_t x = n | 1;
#if (defined(__GNUC__) || defined(__clang__)) && !defined(__TINYC__)
	int t = ((64 - __builtin_clzll(x)) * 1233) >> 12;
	return t + (x >= p10[t]);
#else
	int d = 1;
	while (d < 20 && x >= p10[d]) d++;
	return d;
#endif
}
#endif
