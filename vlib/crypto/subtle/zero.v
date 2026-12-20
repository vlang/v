module subtle

// secure_zero overwrites every byte of `b` with zero.
// Use it to wipe keys, nonces and other secrets once they are no longer needed.
// Unlike a plain loop or `vmemset`, the writes go through a volatile pointer,
// so an optimizing C compiler cannot remove them, even when `b` is never read again.
// Only the first `b.len` bytes are wiped: bytes between `b.len` and `b.cap`
// (left behind by `trim`, for example) are not touched.
// It does not change `b.len`, and it does not reach copies of the data made elsewhere.
pub fn secure_zero(mut b []u8) {
	// unsafe: the array owns `b.len` bytes from `b.data`.
	unsafe { secure_zero_memory(b.data, b.len) }
}

// secure_zero_memory overwrites `size` bytes of memory, starting at `ptr`, with zero, in the same
// way as `secure_zero`. Use it for secrets that are not in a `[]u8`, for example the words of a
// hash state.
// It does nothing when `size` is 0 or less. The caller must make sure that all of the bytes
// can be written.
@[unsafe]
pub fn secure_zero_memory(ptr voidptr, size int) {
	// `volatile` makes every store below observable, so the C compiler cannot drop them as
	// dead stores.
	mut volatile p := unsafe { &u8(ptr) }
	for i in 0 .. size {
		// unsafe: the caller promises that `size` bytes can be written.
		unsafe {
			p[i] = 0
		}
	}
}
