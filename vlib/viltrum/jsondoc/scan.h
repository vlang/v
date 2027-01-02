// viltrum_json_special16 flags (bit i for byte i) which of the 16 bytes at p are a
// quote, a backslash or below 0x20: the bytes a JSON string stops or escapes at.
// SSE2 where the compiler has it; the V side calls it only on amd64 without tcc.
#ifndef VILTRUM_JSON_SCAN_H
#define VILTRUM_JSON_SCAN_H
#include <stdint.h>
#include <string.h>
#if defined(__SSE2__) || defined(_M_X64)
#include <emmintrin.h>
static inline uint32_t viltrum_json_special16(const uint8_t *p) {
	__m128i v = _mm_loadu_si128((const __m128i *)p);
	__m128i q = _mm_cmpeq_epi8(v, _mm_set1_epi8('"'));
	__m128i b = _mm_cmpeq_epi8(v, _mm_set1_epi8('\\'));
	__m128i c = _mm_cmpeq_epi8(_mm_min_epu8(v, _mm_set1_epi8(0x1f)), v);
	return (uint32_t)_mm_movemask_epi8(_mm_or_si128(_mm_or_si128(q, b), c));
}
// viltrum_json_copy_short copies the n bytes at p (at most 32) to to, reading and writing
// no others, and returns whether any of them needs escaping. Two loads that overlap
// cover a length without a loop or a call to memcpy.
static inline uint32_t viltrum_json_copy_short(uint8_t *to, const uint8_t *p, int n) {
	if (n >= 16) {
		__m128i a = _mm_loadu_si128((const __m128i *)p), b = _mm_loadu_si128((const __m128i *)(p + n - 16));
		uint32_t m = viltrum_json_special16(p) | viltrum_json_special16(p + n - 16);
		_mm_storeu_si128((__m128i *)to, a);
		_mm_storeu_si128((__m128i *)(to + n - 16), b);
		return m;
	}
	uint64_t w[2];
	if (n >= 8) {
		memcpy(&w[0], p, 8);
		memcpy(&w[1], p + n - 8, 8);
		memcpy(to, &w[0], 8);
		memcpy(to + n - 8, &w[1], 8);
	} else if (n >= 4) {
		uint32_t a, b;
		memcpy(&a, p, 4);
		memcpy(&b, p + n - 4, 4);
		memcpy(to, &a, 4);
		memcpy(to + n - 4, &b, 4);
		w[0] = w[1] = a | (uint64_t)b << 32;
	} else {
		w[0] = 0x2020202020202020;
		for (int i = 0; i < n; i++) {
			to[i] = p[i];
			w[0] = w[0] << 8 | p[i];
		}
		w[1] = w[0];
	}
	return viltrum_json_special16((const uint8_t *)w);
}
#else
static inline uint32_t viltrum_json_special16(const uint8_t *p) {
	uint32_t m = 0;
	for (int i = 0; i < 16; i++) {
		if (p[i] == '"' || p[i] == '\\' || p[i] < 0x20) m |= 1u << i;
	}
	return m;
}
static inline uint32_t viltrum_json_copy_short(uint8_t *to, const uint8_t *p, int n) {
	uint32_t m = 0;
	for (int i = 0; i < n; i++) {
		to[i] = p[i];
		m |= p[i] == '"' || p[i] == '\\' || p[i] < 0x20;
	}
	return m;
}
#endif
// viltrum_json_copy16 copies the 16 bytes at p to to and flags them the same way.
static inline uint32_t viltrum_json_copy16(uint8_t *to, const uint8_t *p) {
	memcpy(to, p, 16);
	return viltrum_json_special16(p);
}
#endif
