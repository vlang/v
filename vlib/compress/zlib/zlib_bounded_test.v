module zlib

import compress.deflate

// decompress_bounded must accept exactly the limit and reject one byte more,
// so that a caller's cap is the real bound on what a stream can allocate.
fn test_bounded_zlib_accepts_the_exact_limit() {
	plain := []u8{len: 1 << 20}
	compressed := compress(plain)!
	// A real bomb: the compressed form is far smaller than its expansion.
	assert compressed.len * 64 < plain.len
	decoded := decompress_bounded(compressed, plain.len)!
	assert decoded == plain
	unsafe {
		decoded.free()
		compressed.free()
		plain.free()
	}
}

fn test_bounded_zlib_rejects_one_byte_more() {
	plain := []u8{len: 1 << 20}
	compressed := compress(plain)!
	decompress_bounded(compressed, plain.len - 1) or {
		assert err is deflate.OutputLimitExceeded
		unsafe {
			compressed.free()
			plain.free()
		}
		return
	}
	assert false, 'a 1 MiB expansion was accepted with a smaller limit'
}

fn test_bounded_zlib_zero_limit_allows_only_empty_output() {
	compressed := compress([]u8{})!
	decoded := decompress_bounded(compressed, 0)!
	assert decoded.len == 0
	non_empty := compress([]u8{len: 64})!
	decompress_bounded(non_empty, 0) or {
		assert err is deflate.OutputLimitExceeded
		unsafe {
			decoded.free()
			compressed.free()
			non_empty.free()
		}
		return
	}
	assert false, 'non-empty output was accepted with a zero limit'
}
