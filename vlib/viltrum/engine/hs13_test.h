// hs13_test.h: helpers for engine/hs13_linux_test.v only.
#ifndef VILTRUM_HS13_TEST_H
#define VILTRUM_HS13_TEST_H

#include <mbedtls/pk.h>
#include <mbedtls/rsa.h>
#include <mbedtls/sha256.h>

// viltrum_test_pss_verify checks an RSASSA-PSS (SHA-256, 32-byte salt) signature of
// hash with mbedtls: 0 when it verifies.
static int viltrum_test_pss_verify(mbedtls_pk_context *pk, const unsigned char hash[32], const unsigned char *sig) {
	if (mbedtls_pk_get_type(pk) != MBEDTLS_PK_RSA) {
		return -1;
	}
	return mbedtls_rsa_rsassa_pss_verify_ext(mbedtls_pk_rsa(*pk), MBEDTLS_MD_SHA256, 32, hash,
		MBEDTLS_MD_SHA256, 32, sig);
}

static int viltrum_test_sha256(const unsigned char *in, size_t n, unsigned char out[32]) {
	return mbedtls_sha256(in, n, out, 0);
}

// viltrum_test_rsa_adx sets whether signatures go by rows and gives what it was.
static int viltrum_test_rsa_adx(int on) {
	int was = viltrum_rsa_adx;
	viltrum_rsa_adx = on;
	return was;
}

// viltrum_test_mont compares the Montgomery products by rows with the ones by columns over
// n moduli and operands of k limbs, many of them all zeros or ones: 0 when all are equal.
static int viltrum_test_mont(int k, int n) {
#if !defined(__TINYC__) && defined(__SIZEOF_INT128__)
	uint64_t v[3][VILTRUM_RSA_MAX_LIMBS], r1[VILTRUM_RSA_MAX_LIMBS], r2[VILTRUM_RSA_MAX_LIMBS];
	uint64_t seed = 88172645463325252u, *a = v[0], *b = v[1], *m = v[2];
	for (int i = 0; i < n; i++) {
		for (int j = 0; j < 3 * k; j++) {
			seed ^= seed << 13;
			seed ^= seed >> 7;
			seed ^= seed << 17;
			v[j / k][j % k] = seed % 5 == 0 ? 0 : seed % 5 == 1 ? ~0ull : seed * 2685821657736338717u;
		}
		m[0] |= 1;
		m[k - 1] = i % 3 == 0 ? ~0ull : m[k - 1] | 1ull << 63;
		a[k - 1] = m[k - 1] - 1; // both below m
		b[k - 1] %= m[k - 1];
		uint64_t n0 = viltrum_rsa_n0(m[0]);
		viltrum_mont_mul_any(r1, a, b, m, n0, k);
		viltrum_mont_mul(r2, a, b, m, n0, k);
		if (memcmp(r1, r2, sizeof(uint64_t) * (size_t)k) != 0) {
			return 1;
		}
		viltrum_mont_sqr_any(r1, a, m, n0, k);
		viltrum_mont_sqr(a, a, m, n0, k);
		if (memcmp(r1, a, sizeof(uint64_t) * (size_t)k) != 0) {
			return 2;
		}
	}
#endif
	return 0;
}

#endif
