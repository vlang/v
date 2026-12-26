// viltrum_json_special16 flags (bit i for byte i) which of the 16 bytes at p are a
// quote, a backslash or below 0x20: the bytes a JSON string stops or escapes at.
// SSE2 where the compiler has it; the V side calls it only on amd64 without tcc.
#ifndef VILTRUM_JSON_SCAN_H
#define VILTRUM_JSON_SCAN_H
#include <stdint.h>
#if defined(__SSE2__) || defined(_M_X64)
#include <emmintrin.h>
static inline uint32_t viltrum_json_special16(const uint8_t *p) {
	__m128i v = _mm_loadu_si128((const __m128i *)p);
	__m128i q = _mm_cmpeq_epi8(v, _mm_set1_epi8('"'));
	__m128i b = _mm_cmpeq_epi8(v, _mm_set1_epi8('\\'));
	__m128i c = _mm_cmpeq_epi8(_mm_min_epu8(v, _mm_set1_epi8(0x1f)), v);
	return (uint32_t)_mm_movemask_epi8(_mm_or_si128(_mm_or_si128(q, b), c));
}
#else
static inline uint32_t viltrum_json_special16(const uint8_t *p) {
	uint32_t m = 0;
	for (int i = 0; i < 16; i++) {
		if (p[i] == '"' || p[i] == '\\' || p[i] < 0x20) m |= 1u << i;
	}
	return m;
}
#endif
#endif
