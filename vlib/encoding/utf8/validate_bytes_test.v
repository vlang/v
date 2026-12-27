import encoding.utf8

fn test_validate_bytes_valid_and_invalid() {
	assert utf8.validate_bytes('café'.bytes())
	assert utf8.validate_bytes('a★b'.bytes())
	assert utf8.validate_bytes([]u8{})
	assert !utf8.validate_bytes([u8(0xff), 0xfe])
	assert !utf8.validate_bytes([u8(0xc3)]) // truncated 2-byte sequence
	assert utf8.validate_bytes('café'.bytes()) == utf8.validate_str('café')
}

fn test_validate_bytes_only_checks_slice_length() {
	buf := [u8(0xc3), 0xa9, 0xff]
	// unsafe: share memory with `buf` to check the slice length bounds validation.
	prefix := unsafe { buf[..2] }
	assert utf8.validate_bytes(prefix)
	assert !utf8.validate_bytes(buf)
}
