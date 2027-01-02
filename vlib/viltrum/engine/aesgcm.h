// aesgcm.h: AES-GCM (128 and 256-bit keys, 96-bit nonces) on AES-NI and PCLMULQDQ,
// for the TLS 1.3 record layer (tls13.v). mbedtls does GCM a block at a time through
// its cipher layer, which was two thirds of a 10 KB TLS echo; here eight counter
// blocks go through the AES rounds side by side, and GHASH multiplies eight blocks by
// H^8..H^1 (three carry-less multiplies each, Karatsuba) and reduces once; sealing
// runs both in one pass over the data.
//
// The methods are Intel's published ones: AES key expansion with AESKEYGENASSIST and
// GHASH by carry-less multiplication over byte-reflected blocks (Gueron and Kounavis,
// "Intel Carry-Less Multiplication Instruction and its Usage for Computing the GCM
// Mode", 2010), with products summed unreduced before one reduction.
// engine/aesgcm_linux_test.v checks it against FIPS-197 and the GCM spec's test vectors
// and against mbedtls on random inputs.
//
// Built only by gcc or clang for x86-64, the instructions enabled for these functions
// alone; viltrum_aesgcm_supported() asks the CPU at run time. Elsewhere the functions
// are stubs that report no support, and TLS stays on mbedtls.
#ifndef VILTRUM_AESGCM_H
#define VILTRUM_AESGCM_H

#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

typedef struct viltrum_gcm viltrum_gcm;

#if defined(__x86_64__) && !defined(__TINYC__) && (defined(__GNUC__) || defined(__clang__))

#include <immintrin.h>

#define VILTRUM_GCM_TARGET __attribute__((target("aes,pclmul,sse4.1")))

struct viltrum_gcm {
	__m128i rk[15]; // round keys
	__m128i hp[8];  // H^1..H^8, byte-reflected and times x (viltrum_gf_reduce)
	__m128i hk[8];  // their two 64-bit halves XORed, in the low half (Karatsuba)
	int nr;         // rounds: 10 or 14
};

static int viltrum_aesgcm_supported(void) {
	__builtin_cpu_init();
	return __builtin_cpu_supports("aes") && __builtin_cpu_supports("pclmul")
		&& __builtin_cpu_supports("sse4.1");
}

static viltrum_gcm *viltrum_gcm_new(void) {
	void *p = NULL;
	if (posix_memalign(&p, 64, sizeof(viltrum_gcm)) != 0) {
		return NULL;
	}
	memset(p, 0, sizeof(viltrum_gcm));
	return (viltrum_gcm *)p;
}

static void viltrum_gcm_wipe(viltrum_gcm *g) {
	volatile unsigned char *p = (volatile unsigned char *)g;
	for (size_t i = 0; i < sizeof(viltrum_gcm); i++) {
		p[i] = 0;
	}
}

VILTRUM_GCM_TARGET static inline __m128i viltrum_bswap128(__m128i x) {
	return _mm_shuffle_epi8(x, _mm_set_epi8(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15));
}

VILTRUM_GCM_TARGET static inline __m128i viltrum_aes128_step(__m128i k, __m128i assist) {
	assist = _mm_shuffle_epi32(assist, 0xff);
	__m128i t = _mm_slli_si128(k, 4);
	k = _mm_xor_si128(k, t);
	t = _mm_slli_si128(t, 4);
	k = _mm_xor_si128(k, t);
	t = _mm_slli_si128(t, 4);
	k = _mm_xor_si128(k, t);
	return _mm_xor_si128(k, assist);
}

// viltrum_aes256_odd is the odd round key step of AES-256: SubWord without RotWord.
VILTRUM_GCM_TARGET static inline __m128i viltrum_aes256_odd(__m128i prev, __m128i k) {
	__m128i assist = _mm_shuffle_epi32(_mm_aeskeygenassist_si128(prev, 0x00), 0xaa);
	__m128i t = _mm_slli_si128(k, 4);
	k = _mm_xor_si128(k, t);
	t = _mm_slli_si128(t, 4);
	k = _mm_xor_si128(k, t);
	t = _mm_slli_si128(t, 4);
	k = _mm_xor_si128(k, t);
	return _mm_xor_si128(k, assist);
}

VILTRUM_GCM_TARGET static void viltrum_aes_expand(viltrum_gcm *g, const uint8_t *key, int key_len) {
	__m128i *rk = g->rk;
	if (key_len == 16) {
		g->nr = 10;
		rk[0] = _mm_loadu_si128((const __m128i *)key);
#define VILTRUM_K128(i, rcon) rk[i] = viltrum_aes128_step(rk[i - 1], _mm_aeskeygenassist_si128(rk[i - 1], rcon))
		VILTRUM_K128(1, 0x01);
		VILTRUM_K128(2, 0x02);
		VILTRUM_K128(3, 0x04);
		VILTRUM_K128(4, 0x08);
		VILTRUM_K128(5, 0x10);
		VILTRUM_K128(6, 0x20);
		VILTRUM_K128(7, 0x40);
		VILTRUM_K128(8, 0x80);
		VILTRUM_K128(9, 0x1b);
		VILTRUM_K128(10, 0x36);
#undef VILTRUM_K128
		return;
	}
	g->nr = 14;
	rk[0] = _mm_loadu_si128((const __m128i *)key);
	rk[1] = _mm_loadu_si128((const __m128i *)(key + 16));
#define VILTRUM_K256(i, rcon)                                                             \
	rk[i] = viltrum_aes128_step(rk[i - 2], _mm_aeskeygenassist_si128(rk[i - 1], rcon)); \
	if (i + 1 < 15) {                                                                     \
		rk[i + 1] = viltrum_aes256_odd(rk[i], rk[i - 1]);                                 \
	}
	VILTRUM_K256(2, 0x01);
	VILTRUM_K256(4, 0x02);
	VILTRUM_K256(6, 0x04);
	VILTRUM_K256(8, 0x08);
	VILTRUM_K256(10, 0x10);
	VILTRUM_K256(12, 0x20);
	VILTRUM_K256(14, 0x40);
#undef VILTRUM_K256
}

VILTRUM_GCM_TARGET static inline __m128i viltrum_aes_block(const viltrum_gcm *g, __m128i x) {
	x = _mm_xor_si128(x, g->rk[0]);
	for (int r = 1; r < g->nr; r++) {
		x = _mm_aesenc_si128(x, g->rk[r]);
	}
	return _mm_aesenclast_si128(x, g->rk[g->nr]);
}

// viltrum_clmul_wide is the 256-bit carry-less product of a and b as (lo, hi), not
// yet reduced; products to be added are summed in this form and reduced once.
VILTRUM_GCM_TARGET static inline void viltrum_clmul_wide(__m128i a, __m128i b, __m128i *lo, __m128i *hi) {
	__m128i l = _mm_clmulepi64_si128(a, b, 0x00);
	__m128i h = _mm_clmulepi64_si128(a, b, 0x11);
	__m128i m = _mm_xor_si128(_mm_clmulepi64_si128(a, b, 0x10), _mm_clmulepi64_si128(a, b, 0x01));
	*lo = _mm_xor_si128(*lo, _mm_xor_si128(l, _mm_slli_si128(m, 8)));
	*hi = _mm_xor_si128(*hi, _mm_xor_si128(h, _mm_srli_si128(m, 8)));
}

// viltrum_clmul_kar adds a*b to (lo, mid, hi) with three multiplies instead of four
// (Karatsuba): mid collects (a1^a0)(b1^b0), and viltrum_kar_fold turns the sums into
// viltrum_clmul_wide's (lo, hi) once per batch. bk is b's halves XORed, in its low half.
VILTRUM_GCM_TARGET static inline void viltrum_clmul_kar(__m128i a, __m128i b, __m128i bk, __m128i *lo, __m128i *mid, __m128i *hi) {
	*lo = _mm_xor_si128(*lo, _mm_clmulepi64_si128(a, b, 0x00));
	*hi = _mm_xor_si128(*hi, _mm_clmulepi64_si128(a, b, 0x11));
	__m128i ak = _mm_xor_si128(a, _mm_shuffle_epi32(a, 0x4e));
	*mid = _mm_xor_si128(*mid, _mm_clmulepi64_si128(ak, bk, 0x00));
}

VILTRUM_GCM_TARGET static inline void viltrum_kar_fold(__m128i *lo, __m128i mid, __m128i *hi) {
	mid = _mm_xor_si128(mid, _mm_xor_si128(*lo, *hi));
	*lo = _mm_xor_si128(*lo, _mm_slli_si128(mid, 8));
	*hi = _mm_xor_si128(*hi, _mm_srli_si128(mid, 8));
}

// viltrum_gf_reduce reduces a 256-bit product modulo x^128 + x^7 + x^2 + x + 1. The
// product of two byte-reflected operands is one bit short of its place; H's powers carry
// that bit (hp), so it is not shifted here and each half folds with one multiply (Gueron,
// "AES-GCM-SIV: Specification and Analysis", section 5: Montgomery reduction).
VILTRUM_GCM_TARGET static inline __m128i viltrum_gf_reduce(__m128i lo, __m128i hi) {
	const __m128i poly = _mm_set_epi64x((long long)0xc200000000000000ULL, 1);
	lo = _mm_xor_si128(_mm_shuffle_epi32(lo, 0x4e), _mm_clmulepi64_si128(lo, poly, 0x10));
	lo = _mm_xor_si128(_mm_shuffle_epi32(lo, 0x4e), _mm_clmulepi64_si128(lo, poly, 0x10));
	return _mm_xor_si128(hi, lo);
}

// viltrum_gf_mul multiplies a by b, one of H's powers as hp holds them.
VILTRUM_GCM_TARGET static inline __m128i viltrum_gf_mul(__m128i a, __m128i b) {
	__m128i lo = _mm_setzero_si128();
	__m128i hi = _mm_setzero_si128();
	viltrum_clmul_wide(a, b, &lo, &hi);
	return viltrum_gf_reduce(lo, hi);
}

// viltrum_gcm_init sets the key (16 or 32 bytes) and H's powers. 0, or -1 for a bad length.
VILTRUM_GCM_TARGET static int viltrum_gcm_init(viltrum_gcm *g, const uint8_t *key, int key_len) {
	if (key_len != 16 && key_len != 32) {
		return -1;
	}
	viltrum_aes_expand(g, key, key_len);
	__m128i h = viltrum_bswap128(viltrum_aes_block(g, _mm_setzero_si128()));
	// H times x: one bit left, and the bit that falls out folded back in
	__m128i out = _mm_shuffle_epi32(_mm_srai_epi32(h, 31), 0xff);
	h = _mm_or_si128(_mm_slli_epi64(h, 1), _mm_slli_si128(_mm_srli_epi64(h, 63), 8));
	h = _mm_xor_si128(h, _mm_and_si128(out, _mm_set_epi64x((long long)0xc200000000000000ULL, 1)));
	g->hp[0] = h;
	for (int i = 1; i < 8; i++) {
		g->hp[i] = viltrum_gf_mul(g->hp[i - 1], h);
	}
	for (int i = 0; i < 8; i++) {
		g->hk[i] = _mm_xor_si128(g->hp[i], _mm_shuffle_epi32(g->hp[i], 0x4e));
	}
	return 0;
}

// viltrum_ghash_blocks folds n whole blocks at p into y (byte-reflected), up to eight for
// each reduction.
VILTRUM_GCM_TARGET static inline __m128i viltrum_ghash_blocks(const viltrum_gcm *g, __m128i y, const uint8_t *p, size_t n) {
	while (n > 0) {
		size_t m = n < 8 ? n : 8;
		__m128i lo = _mm_setzero_si128();
		__m128i mid = _mm_setzero_si128();
		__m128i hi = _mm_setzero_si128();
		for (size_t k = 0; k < m; k++) {
			__m128i x = _mm_xor_si128(y, viltrum_bswap128(_mm_loadu_si128((const __m128i *)(p + 16 * k))));
			viltrum_clmul_kar(x, g->hp[m - 1 - k], g->hk[m - 1 - k], &lo, &mid, &hi);
			y = _mm_setzero_si128();
		}
		viltrum_kar_fold(&lo, mid, &hi);
		y = viltrum_gf_reduce(lo, hi);
		p += 16 * m;
		n -= m;
	}
	return y;
}

// viltrum_ghash folds len bytes at p into y, zero-padding a final partial block.
VILTRUM_GCM_TARGET static inline __m128i viltrum_ghash(const viltrum_gcm *g, __m128i y, const uint8_t *p, size_t len) {
	y = viltrum_ghash_blocks(g, y, p, len / 16);
	size_t rest = len % 16;
	if (rest > 0) {
		uint8_t last[16] = {0};
		memcpy(last, p + len - rest, rest);
		y = viltrum_ghash_blocks(g, y, last, 1);
	}
	return y;
}

// The eight counter blocks from c on, whose last word is the counter as a number; CTR8
// also XORs the first round key in. A round of all eight, and the last one with the text.
#define VILTRUM_CTR_START(iv, ctr) _mm_insert_epi32(_mm_loadu_si128((const __m128i *)(iv)), (int)(ctr), 3)
#define VILTRUM_CTR1(k) b##k = _mm_xor_si128(_mm_shuffle_epi8(_mm_add_epi32(c, _mm_set_epi32(k, 0, 0, 0)), swap), g->rk[0])
#define VILTRUM_CTR8() \
	VILTRUM_CTR1(0); VILTRUM_CTR1(1); VILTRUM_CTR1(2); VILTRUM_CTR1(3); \
	VILTRUM_CTR1(4); VILTRUM_CTR1(5); VILTRUM_CTR1(6); VILTRUM_CTR1(7); \
	c = _mm_add_epi32(c, _mm_set_epi32(8, 0, 0, 0))
#define VILTRUM_ROUND8(key) do { \
	const __m128i rk_ = (key); \
	b0 = _mm_aesenc_si128(b0, rk_); b1 = _mm_aesenc_si128(b1, rk_); \
	b2 = _mm_aesenc_si128(b2, rk_); b3 = _mm_aesenc_si128(b3, rk_); \
	b4 = _mm_aesenc_si128(b4, rk_); b5 = _mm_aesenc_si128(b5, rk_); \
	b6 = _mm_aesenc_si128(b6, rk_); b7 = _mm_aesenc_si128(b7, rk_); } while (0)
// aesenclast XORs its key last, so the text goes in with the key. That key is loaded here:
// held across the rounds it takes a register too many, and a compiler may leave a copy of
// it on the stack.
#define VILTRUM_LAST1(k, in, out) _mm_storeu_si128((__m128i *)((out) + 16 * k), \
	_mm_aesenclast_si128(b##k, _mm_xor_si128(last, _mm_loadu_si128((const __m128i *)((in) + 16 * k)))))
#define VILTRUM_LAST8(in, out) do { \
	const __m128i last = g->rk[nr]; \
	VILTRUM_LAST1(0, in, out); VILTRUM_LAST1(1, in, out); VILTRUM_LAST1(2, in, out); VILTRUM_LAST1(3, in, out); \
	VILTRUM_LAST1(4, in, out); VILTRUM_LAST1(5, in, out); VILTRUM_LAST1(6, in, out); VILTRUM_LAST1(7, in, out); } while (0)
#define VILTRUM_CTR_SWAP _mm_set_epi8(12, 13, 14, 15, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1, 0)

// viltrum_gcm_clear zeroes a buffer that held text, so that none stays on the stack; the
// empty asm keeps the compiler from dropping the writes.
static inline void viltrum_gcm_clear(uint8_t end[128]) {
	memset(end, 0, 128);
	__asm__ volatile("" : : "r"(end) : "memory");
}

// viltrum_gcm_ctr_from XORs n bytes of in with the keystream from counter block ctr on,
// eight blocks at a time: the end of the text goes through a buffer of that size, since
// eight blocks cost little more than one. in and out may be the same buffer.
VILTRUM_GCM_TARGET static void viltrum_gcm_ctr_from(const viltrum_gcm *g, const uint8_t iv[12], uint32_t ctr, const uint8_t *in, uint8_t *out, size_t n) {
	uint8_t cb[16];
	memcpy(cb, iv, 12);
	memset(cb + 12, 0, 4);
	const __m128i swap = VILTRUM_CTR_SWAP;
	const int nr = g->nr;
	__m128i c = VILTRUM_CTR_START(cb, ctr);
	__m128i b0, b1, b2, b3, b4, b5, b6, b7;
	for (; n >= 128; n -= 128, in += 128, out += 128) {
		VILTRUM_CTR8();
		for (int r = 1; r < nr; r++) {
			VILTRUM_ROUND8(g->rk[r]);
		}
		VILTRUM_LAST8(in, out);
	}
	if (n > 0) {
		uint8_t end[128] = {0};
		memcpy(end, in, n);
		VILTRUM_CTR8();
		for (int r = 1; r < nr; r++) {
			VILTRUM_ROUND8(g->rk[r]);
		}
		VILTRUM_LAST8(end, end);
		memcpy(out, end, n);
		viltrum_gcm_clear(end);
	}
}

// viltrum_gcm_enc_ghash encrypts the whole 128-byte chunks of n bytes from counter block
// ctr on and folds the ciphertext into *y, in one pass: the AES rounds of chunk j run
// between the carry-less multiplies of chunk j-1's ciphertext, so the AES and PCLMUL
// units work at the same time instead of in two passes over the data. in may equal
// out. Returns the bytes done (n rounded down to 128).
VILTRUM_GCM_TARGET static size_t viltrum_gcm_enc_ghash(const viltrum_gcm *g, const uint8_t iv[12], uint32_t ctr, const uint8_t *in, uint8_t *out, size_t n, __m128i *y) {
	size_t chunks = n / 128;
	if (chunks == 0) {
		return 0;
	}
	viltrum_gcm_ctr_from(g, iv, ctr, in, out, 128);
	uint8_t cb[16];
	memcpy(cb, iv, 12);
	memset(cb + 12, 0, 4);
	const __m128i swap = VILTRUM_CTR_SWAP;
	const int nr = g->nr;
	__m128i c = VILTRUM_CTR_START(cb, ctr + 8);
	__m128i b0, b1, b2, b3, b4, b5, b6, b7;
	__m128i acc = *y;
	for (size_t j = 1; j < chunks; j++) {
		const uint8_t *prev = out + 128 * (j - 1);
		__m128i lo = _mm_setzero_si128();
		__m128i mid = _mm_setzero_si128();
		__m128i hi = _mm_setzero_si128();
		VILTRUM_CTR8();
		// nr - 1 >= 9 middle rounds: one block's multiply after each of the first eight
#define VILTRUM_BOTH(r, y0) \
		VILTRUM_ROUND8(g->rk[r]); \
		viltrum_clmul_kar(_mm_xor_si128(y0, viltrum_bswap128(_mm_loadu_si128((const __m128i *)(prev + 16 * (r - 1))))), \
			g->hp[8 - r], g->hk[8 - r], &lo, &mid, &hi)
		VILTRUM_BOTH(1, acc);
		VILTRUM_BOTH(2, _mm_setzero_si128());
		VILTRUM_BOTH(3, _mm_setzero_si128());
		VILTRUM_BOTH(4, _mm_setzero_si128());
		VILTRUM_BOTH(5, _mm_setzero_si128());
		VILTRUM_BOTH(6, _mm_setzero_si128());
		VILTRUM_BOTH(7, _mm_setzero_si128());
		VILTRUM_BOTH(8, _mm_setzero_si128());
#undef VILTRUM_BOTH
		for (int r = 9; r < nr; r++) {
			VILTRUM_ROUND8(g->rk[r]);
		}
		viltrum_kar_fold(&lo, mid, &hi);
		acc = viltrum_gf_reduce(lo, hi);
		VILTRUM_LAST8(in + 128 * j, out + 128 * j);
	}
	*y = viltrum_ghash_blocks(g, acc, out + 128 * (chunks - 1), 8);
	return chunks * 128;
}

// viltrum_gcm_ctr is the data's keystream: from counter block 2 on (block 1 masks the tag).
VILTRUM_GCM_TARGET static void viltrum_gcm_ctr(const viltrum_gcm *g, const uint8_t iv[12], const uint8_t *in, uint8_t *out, size_t n) {
	viltrum_gcm_ctr_from(g, iv, 2, in, out, n);
}

// viltrum_gcm_tag finishes GHASH with the length block and masks it with block 1.
VILTRUM_GCM_TARGET static void viltrum_gcm_tag(const viltrum_gcm *g, const uint8_t iv[12], __m128i y, size_t aad_len, size_t n, uint8_t tag[16]) {
	__m128i lens = _mm_set_epi64x((long long)(aad_len * 8), (long long)(n * 8));
	// the length block is big-endian; reflected, the two 64-bit halves land as set
	y = viltrum_gf_mul(_mm_xor_si128(y, lens), g->hp[0]);
	uint8_t cb[16];
	memcpy(cb, iv, 12);
	cb[12] = 0;
	cb[13] = 0;
	cb[14] = 0;
	cb[15] = 1;
	__m128i s = _mm_xor_si128(viltrum_bswap128(y), viltrum_aes_block(g, _mm_loadu_si128((const __m128i *)cb)));
	_mm_storeu_si128((__m128i *)tag, s);
}

// viltrum_gcm_seal encrypts n bytes (in may equal out) and writes the 16-byte tag.
VILTRUM_GCM_TARGET static void viltrum_gcm_seal(const viltrum_gcm *g, const uint8_t iv[12], const uint8_t *aad, size_t aad_len, const uint8_t *in, uint8_t *out, size_t n, uint8_t tag[16]) {
	__m128i y = viltrum_ghash(g, _mm_setzero_si128(), aad, aad_len);
	size_t done = viltrum_gcm_enc_ghash(g, iv, 2, in, out, n, &y);
	if (done < n) {
		viltrum_gcm_ctr_from(g, iv, 2 + (uint32_t)(done / 16), in + done, out + done, n - done);
		y = viltrum_ghash(g, y, out + done, n - done);
	}
	viltrum_gcm_tag(g, iv, y, aad_len, n, tag);
}

// viltrum_gcm_seal_record is viltrum_gcm_seal of n bytes of in followed by the byte typ
// (a TLS 1.3 record's content and type), written to out (n + 1 bytes, not overlapping
// in), without first copying in next to typ.
VILTRUM_GCM_TARGET static void viltrum_gcm_seal_record(const viltrum_gcm *g, const uint8_t iv[12], const uint8_t *aad, size_t aad_len, const uint8_t *in, size_t n, uint8_t typ, uint8_t *out, uint8_t tag[16]) {
	__m128i y = viltrum_ghash(g, _mm_setzero_si128(), aad, aad_len);
	size_t done = viltrum_gcm_enc_ghash(g, iv, 2, in, out, n, &y);
	uint8_t end[128] = {0};
	size_t rest = n - done; // below 128, so typ fits
	if (rest > 0) {
		memcpy(end, in + done, rest);
	}
	end[rest] = typ;
	viltrum_gcm_ctr_from(g, iv, 2 + (uint32_t)(done / 16), end, out + done, rest + 1);
	viltrum_gcm_clear(end);
	y = viltrum_ghash(g, y, out + done, rest + 1);
	viltrum_gcm_tag(g, iv, y, aad_len, n + 1, tag);
}

// viltrum_gcm_open checks the tag, in constant time, and only then decrypts (in may
// equal out). 0, or -1 when the tag does not match and nothing was written.
VILTRUM_GCM_TARGET static int viltrum_gcm_open(const viltrum_gcm *g, const uint8_t iv[12], const uint8_t *aad, size_t aad_len, const uint8_t *in, uint8_t *out, size_t n, const uint8_t tag[16]) {
	__m128i y = viltrum_ghash(g, _mm_setzero_si128(), aad, aad_len);
	y = viltrum_ghash(g, y, in, n);
	uint8_t want[16];
	viltrum_gcm_tag(g, iv, y, aad_len, n, want);
	unsigned diff = 0;
	for (int i = 0; i < 16; i++) {
		diff |= (unsigned)(want[i] ^ tag[i]);
	}
	if (diff != 0) {
		return -1;
	}
	viltrum_gcm_ctr(g, iv, in, out, n);
	return 0;
}

#else

struct viltrum_gcm {
	int unused;
};

static int viltrum_aesgcm_supported(void) {
	return 0;
}

static viltrum_gcm *viltrum_gcm_new(void) {
	return NULL;
}

static void viltrum_gcm_wipe(viltrum_gcm *g) {
	(void)g;
}

static int viltrum_gcm_init(viltrum_gcm *g, const uint8_t *key, int key_len) {
	(void)g;
	(void)key;
	(void)key_len;
	return -1;
}

static void viltrum_gcm_seal(const viltrum_gcm *g, const uint8_t iv[12], const uint8_t *aad, size_t aad_len, const uint8_t *in, uint8_t *out, size_t n, uint8_t tag[16]) {
	(void)g;
	(void)iv;
	(void)aad;
	(void)aad_len;
	(void)in;
	(void)out;
	(void)n;
	(void)tag;
}

static void viltrum_gcm_seal_record(const viltrum_gcm *g, const uint8_t iv[12], const uint8_t *aad, size_t aad_len, const uint8_t *in, size_t n, uint8_t typ, uint8_t *out, uint8_t tag[16]) {
	(void)g;
	(void)iv;
	(void)aad;
	(void)aad_len;
	(void)in;
	(void)n;
	(void)typ;
	(void)out;
	(void)tag;
}

static int viltrum_gcm_open(const viltrum_gcm *g, const uint8_t iv[12], const uint8_t *aad, size_t aad_len, const uint8_t *in, uint8_t *out, size_t n, const uint8_t tag[16]) {
	(void)g;
	(void)iv;
	(void)aad;
	(void)aad_len;
	(void)in;
	(void)out;
	(void)n;
	(void)tag;
	return -1;
}

#endif

#endif
