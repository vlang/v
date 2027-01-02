// vtest vflags: -nocache
module clipboard

const invalid_utf8_inputs = [
	'\xff', // lone continuation byte
	'\xc3', // truncated two-byte sequence
	'\xe2\x82', // truncated three-byte sequence
	'\xed\xa0\x80', // UTF-8 encoded UTF-16 surrogate
	'\xf4\x90\x80\x80', // code point above U+10FFFF
	'valid\xfftail', // invalid byte following valid text
	'\x00\xff', // invalid byte after an embedded NUL
]

fn test_to_wide_rejects_invalid_utf8() {
	for input in invalid_utf8_inputs {
		// With MB_ERR_INVALID_CHARS, MultiByteToWideChar returns 0 for malformed UTF-8.
		// Before the fix, this still allocated a zero-sized HGLOBAL and wrote at locked[-1].
		assert to_wide(input) == unsafe { nil }, 'to_wide accepted invalid UTF-8: ${input.hex()}'
	}
}

fn test_to_wide_valid_utf8_roundtrip() {
	for input in ['', 'hello', 'héllo 🌍'] {
		buf := to_wide(input)
		assert buf != unsafe { nil }, 'to_wide failed for valid UTF-8: ${input.hex()}'
		locked := C.GlobalLock(buf)
		assert locked != unsafe { nil }
		str := unsafe { string_from_wide(&u16(locked)) }
		C.GlobalUnlock(buf)
		C.GlobalFree(buf)
		assert str == input
	}
}

fn test_copy_rejects_invalid_utf8() {
	mut cb := new()
	if !cb.is_available() {
		return
	}
	defer {
		cb.destroy()
	}
	for input in invalid_utf8_inputs {
		assert cb.copy(input) == false, 'copy accepted invalid UTF-8: ${input.hex()}'
	}
}
