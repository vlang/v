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

// secure_zero_slice overwrites every byte of `b` with zero, deriving the byte
// count from the slice's element type and length. Unlike secure_zero_memory,
// callers cannot pass an invalid pointer or a size larger than the slice.
// It returns an error when the total byte length does not fit in an int.
// Use it only for plain value types (integers, fixed arrays of integers, etc.),
// not for types that own heap memory or references.
pub fn secure_zero_slice[T](mut b []T) ! {
	elem_size := int(sizeof(T))
	if b.len > max_int / elem_size {
		return error('crypto.subtle.secure_zero_slice: slice byte length exceeds int range')
	}
	// unsafe: `b` owns `b.len` elements from `b.data`, and the byte size was checked.
	unsafe { secure_zero_memory(b.data, b.len * elem_size) }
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
