/* Export the existing Linux random helper for the AMD64 native linker. */
#define v_crypto_getrandom v_crypto_getrandom_inline
#include "getrandom_linux.h"
#undef v_crypto_getrandom

long v_crypto_getrandom(void *buf, unsigned int n) {
	return v_crypto_getrandom_inline(buf, n);
}
