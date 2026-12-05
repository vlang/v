module subtle

// secure_zero overwrites every byte of `b` with zero.
// Use it to wipe keys, nonces and other secrets once they are no longer needed.
// Unlike a plain loop or `vmemset`, the writes go through a volatile pointer,
// so an optimizing C compiler cannot remove them, even when `b` is never read again.
// Only the first `b.len` bytes are wiped: bytes between `b.len` and `b.cap`
// (left behind by `trim` or `delete_last`, for example) are not touched.
// It does not change `b.len`, and it does not reach copies of the data made elsewhere.
@[direct_array_access]
pub fn secure_zero(mut b []u8) {
	if b.len == 0 {
		return
	}
	mut volatile p := unsafe { &u8(b.data) }
	for i in 0 .. b.len {
		unsafe {
			p[i] = 0
		}
	}
}
