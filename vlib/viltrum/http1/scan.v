module http1

// SSE2 masks for the head scans in parse.v. An `_amd64` file name would say the same,
// but V 0.5.2 does not read that suffix on `.c.v` files, so it is a compile-time if.
$if amd64 && !tinyc {
	#flag -msse2
	#include <emmintrin.h>

	@[typedef]
	struct C.__m128i {}

	fn C._mm_loadu_si128(p &u8) C.__m128i
	fn C._mm_set1_epi8(b i8) C.__m128i
	fn C._mm_setzero_si128() C.__m128i
	fn C._mm_andnot_si128(a C.__m128i, b C.__m128i) C.__m128i
	fn C._mm_or_si128(a C.__m128i, b C.__m128i) C.__m128i
	fn C._mm_cmpeq_epi8(a C.__m128i, b C.__m128i) C.__m128i
	fn C._mm_cmplt_epi8(a C.__m128i, b C.__m128i) C.__m128i
	fn C._mm_movemask_epi8(a C.__m128i) int

	// The input has at least 16 bytes. Keep high-bit bytes in field values.
	@[inline; unsafe]
	fn value_stop_mask16(p &u8) int {
		v := C._mm_loadu_si128(p)
		high := C._mm_cmplt_epi8(v, C._mm_setzero_si128())
		control := C._mm_cmplt_epi8(v, C._mm_set1_epi8(0x20))
		del := C._mm_cmpeq_epi8(v, C._mm_set1_epi8(0x7f))
		return C._mm_movemask_epi8(C._mm_andnot_si128(high, C._mm_or_si128(control, del)))
	}

	// The input has at least 16 bytes. Signed comparison also marks non-ASCII bytes.
	@[inline; unsafe]
	fn request_stop_mask16(p &u8) int {
		v := C._mm_loadu_si128(p)
		space_or_control := C._mm_cmplt_epi8(v, C._mm_set1_epi8(0x21))
		del := C._mm_cmpeq_epi8(v, C._mm_set1_epi8(0x7f))
		query := C._mm_cmpeq_epi8(v, C._mm_set1_epi8(0x3f))
		return C._mm_movemask_epi8(C._mm_or_si128(space_or_control, C._mm_or_si128(del, query)))
	}
}
