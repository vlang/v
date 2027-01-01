#ifndef V_CRYPTO_SECRET_ZERO_H
#define V_CRYPTO_SECRET_ZERO_H

#include <stddef.h>

/*
 * v_crypto_secret_zero writes `n` zero bytes to `ptr` through a volatile
 * pointer. Volatile makes every store observable to the C compiler, so an
 * optimizing compiler cannot drop the wipe as dead stores even when the buffer
 * is never read again. The caller must ensure that `n` bytes are writable.
 */
static inline void v_crypto_secret_zero(void *ptr, size_t n) {
	volatile unsigned char *p = (volatile unsigned char *)ptr;
	for (; n > 0; n--) {
		*p++ = 0;
	}
}

#endif /* V_CRYPTO_SECRET_ZERO_H */
