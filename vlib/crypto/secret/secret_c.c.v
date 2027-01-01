module secret

#include "@DIR/secret_zero.h"

fn C.v_crypto_secret_zero(ptr voidptr, n usize)

// wipe_memory overwrites `size` bytes starting at `ptr` with zeros through an
// opaque C helper that writes via a volatile pointer, so the compiler cannot
// optimize the stores away.
@[unsafe]
pub fn wipe_memory(ptr voidptr, size usize) {
	// unsafe: the caller promises that `size` bytes at `ptr` are writable.
	unsafe { C.v_crypto_secret_zero(ptr, size) }
}
