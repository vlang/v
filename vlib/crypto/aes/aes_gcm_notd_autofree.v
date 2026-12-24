module aes

// free calls `wipe` for compatibility with callers that explicitly release AES-GCM state.
// It is unavailable with `-autofree` because automatically freeing a copy would wipe all copies.
@[deprecated: 'use AesGcm.wipe() instead']
@[unsafe]
pub fn (mut g AesGcm) free() {
	// The caller must ensure that no other thread is using or wiping the shared state.
	unsafe { g.wipe() }
}
