module gzip

import compress.deflate

fn test_bounded_gzip_accepts_the_exact_limit() {
	plain := []u8{len: 1 << 20}
	compressed := compress(plain)!
	assert compressed.len * 64 < plain.len
	decoded := decompress_bounded(compressed, plain.len)!
	assert decoded == plain
	unsafe {
		decoded.free()
		compressed.free()
		plain.free()
	}
}

// The cap is cumulative: two members that each fit under it must still fail
// when their total does not.
fn test_bounded_gzip_caps_all_members_together() {
	first := compress([]u8{len: 1 << 19})!
	second := compress([]u8{len: 1 << 19})!
	mut both := []u8{cap: first.len + second.len}
	both << first
	both << second
	total := 1 << 20
	decompress_bounded(both, total - 1) or {
		assert err is deflate.OutputLimitExceeded
		unsafe {
			both.free()
			first.free()
			second.free()
		}
		return
	}
	assert false, 'a multi-member expansion was accepted with a smaller limit'
}

fn test_bounded_gzip_zero_limit_allows_only_empty_output() {
	compressed := compress([]u8{})!
	decoded := decompress_bounded(compressed, 0)!
	assert decoded.len == 0
	unsafe {
		decoded.free()
		compressed.free()
	}
}
