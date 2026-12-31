// viltrum_html16 copies 16 bytes and flags those HTML writes as entities: & < > " '
#ifndef VILTRUM_HTML_H
#define VILTRUM_HTML_H
#if (defined(__x86_64__) || defined(_M_X64)) && !defined(__TINYC__)
#include <emmintrin.h>
static inline unsigned viltrum_html16(void *d, const void *s) {
	__m128i x = _mm_loadu_si128((const __m128i *)s);
	_mm_storeu_si128((__m128i *)d, x);
	__m128i a = _mm_cmpeq_epi8(_mm_or_si128(x, _mm_set1_epi8(1)), _mm_set1_epi8(0x27)); // & '
	__m128i b = _mm_cmpeq_epi8(_mm_or_si128(x, _mm_set1_epi8(2)), _mm_set1_epi8(0x3e)); // < >
	__m128i c = _mm_cmpeq_epi8(x, _mm_set1_epi8(0x22));
	return (unsigned)_mm_movemask_epi8(_mm_or_si128(_mm_or_si128(a, b), c));
}
#endif
#endif
