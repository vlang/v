module io

fn copy_bytes_fixture(text string) []u8 {
	// Only static strings are borrowed as read-only sources or expected values.
	return unsafe { text.str.vbytes(text.len) }
}

fn test_copy_bytes_uses_lengths_and_preserves_destination() {
	mut dst := 'xxxxx'.bytes()
	assert copy_bytes(mut dst, copy_bytes_fixture('abc')) == 3
	assert dst == copy_bytes_fixture('abcxx')
	assert copy_bytes(mut dst, copy_bytes_fixture('123456')) == 5
	assert dst == copy_bytes_fixture('12345')
	assert dst.len == 5
	mut empty := []u8{cap: 8}
	assert copy_bytes(mut empty, copy_bytes_fixture('abc')) == 0
	assert empty.len == 0
	assert copy_bytes(mut dst, []u8{}) == 0
	assert dst == copy_bytes_fixture('12345')
}

fn test_copy_bytes_overlapping_slices() {
	mut forward := 'abcdef'.bytes()
	assert copy_bytes(mut forward[2..], forward[..4]) == 4
	assert forward == copy_bytes_fixture('ababcd')
	mut backward := 'abcdef'.bytes()
	assert copy_bytes(mut backward[..4], backward[2..]) == 4
	assert backward == copy_bytes_fixture('cdefef')
	assert copy_bytes(mut backward, backward) == 6
	assert backward == copy_bytes_fixture('cdefef')
}

fn test_copy_bytes_function_value() {
	copier := copy_bytes
	mut dst := []u8{len: 3}
	assert copier(mut dst, copy_bytes_fixture('abcd')) == 3
	assert dst == copy_bytes_fixture('abc')
}
