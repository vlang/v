module layout

// byte_offset_of_rune is the bridge from rune indices back to source bytes, so
// these pin it against the language's own decoder: exact offsets for valid and
// invalid UTF-8, and the documented properties for everything else.

// bytes_of builds a string from raw byte values so invalid UTF-8 can be
// written without relying on escape sequences the compiler might reject.
fn bytes_of(values []int) string {
	mut b := []u8{cap: values.len}
	for v in values {
		b << u8(v)
	}
	return b.bytestr()
}

fn test_byte_offset_ascii() {
	assert byte_offset_of_rune('abc', 0) == 0
	assert byte_offset_of_rune('abc', 1) == 1
	assert byte_offset_of_rune('abc', 2) == 2
	// One past the last rune is the end of the text, where a selection ends.
	assert byte_offset_of_rune('abc', 3) == 3
	assert byte_offset_of_rune('abc', 4) == -1
	assert byte_offset_of_rune('abc', -1) == -1
	assert byte_offset_of_rune('', 0) == 0
	assert byte_offset_of_rune('', 1) == -1
}

fn test_byte_offset_multibyte() {
	s := [rune(0x61), rune(0xE9), rune(0x62)].string() // a, e-acute, b
	assert s.len == 4
	assert byte_offset_of_rune(s, 0) == 0
	assert byte_offset_of_rune(s, 1) == 1
	assert byte_offset_of_rune(s, 2) == 3
	assert byte_offset_of_rune(s, 3) == 4
	assert byte_offset_of_rune(s, 4) == -1
	emoji := [rune(0x1F600)].string()
	assert emoji.len == 4
	assert byte_offset_of_rune(emoji, 1) == 4
}

fn test_byte_offset_invalid_bytes_count_one_each() {
	// A lone continuation byte decodes to one U+FFFD and the walk resumes
	// at the next byte, so each invalid byte is its own rune.
	assert byte_offset_of_rune(bytes_of([0x61, 0xFF, 0x62]), 0) == 0
	assert byte_offset_of_rune(bytes_of([0x61, 0xFF, 0x62]), 1) == 1
	assert byte_offset_of_rune(bytes_of([0x61, 0xFF, 0x62]), 2) == 2
	assert byte_offset_of_rune(bytes_of([0x61, 0xFF, 0x62]), 3) == 3
	// Truncated three-byte sequence: two invalid bytes.
	assert byte_offset_of_rune(bytes_of([0xE2, 0x82]), 1) == 1
	assert byte_offset_of_rune(bytes_of([0xE2, 0x82]), 2) == 2
	// Overlong two-byte sequence.
	assert byte_offset_of_rune(bytes_of([0xC0, 0xAF]), 1) == 1
	assert byte_offset_of_rune(bytes_of([0xC0, 0xAF]), 2) == 2
	// A surrogate is refused.
	assert byte_offset_of_rune(bytes_of([0xED, 0xA0, 0x80]), 3) == 3
	// F5 never starts a rune.
	assert byte_offset_of_rune(bytes_of([0xF5, 0x80, 0x80, 0x80]), 4) == 4
	// Overlong and past-the-maximum four-byte sequences are refused.
	assert byte_offset_of_rune(bytes_of([0xF0, 0x80, 0x80, 0x80]), 4) == 4
	assert byte_offset_of_rune(bytes_of([0xF4, 0x90, 0x80, 0x80]), 4) == 4
	// A valid emoji is one rune of four bytes.
	assert byte_offset_of_rune(bytes_of([0xF0, 0x9F, 0x98, 0x80]), 1) == 4
	// NUL is ASCII.
	assert byte_offset_of_rune(bytes_of([0x61, 0x00, 0x62]), 1) == 1
}

fn test_byte_offset_matches_rune_decoder() {
	inputs := [
		'',
		'abc',
		bytes_of([0x61, 0xC3, 0xA9, 0x20, 0x62]),
		bytes_of([0xF0, 0x9F, 0x98, 0x80, 0x78]),
		bytes_of([0x61, 0xFF, 0x62]),
		bytes_of([0xE2, 0x82]),
		bytes_of([0xED, 0xA0, 0x80]),
		bytes_of([0xF4, 0x90, 0x80, 0x80]),
	]
	for s in inputs {
		rs := s.runes()
		// The end index is the byte length, which is where the last rune
		// ends however the bytes decoded.
		assert byte_offset_of_rune(s, rs.len) == s.len
		mut prev := -1
		for i in 0 .. rs.len {
			off := byte_offset_of_rune(s, i)
			assert off > prev
			prev = off
		}
	}
}
