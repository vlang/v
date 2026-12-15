// Coverage for the 32-bit half of leb128. The module's existing suite drives
// only encode_u64/decode_u64 and encode_i64/decode_i64; the four 32-bit
// functions were untested. Every expected byte sequence below was measured,
// not recalled.
import encoding.leb128

// Store the expected wire bytes in string literals for read-only comparisons.
// Signed values that pin the 7-bit group boundaries and the sign-extension
// path: 0, the 6-bit singles, the values that need a second byte, the
// three-byte boundary, and the i32 extremes.
const i32_cases = [
	IntCase{ value: 0, encoded: '\x00' },
	IntCase{ value: 1, encoded: '\x01' },
	IntCase{ value: -1, encoded: '\x7f' },
	IntCase{ value: -64, encoded: '\x40' },
	IntCase{ value: 63, encoded: '\x3f' },
	IntCase{ value: 64, encoded: '\xc0\x00' },
	IntCase{ value: -65, encoded: '\xbf\x7f' },
	IntCase{ value: 127, encoded: '\xff\x00' },
	IntCase{ value: 128, encoded: '\x80\x01' },
	IntCase{ value: 8191, encoded: '\xff\x3f' },
	IntCase{ value: 8192, encoded: '\x80\xc0\x00' },
	IntCase{ value: -1048576, encoded: '\x80\x80\x40' },
	IntCase{ value: 1048576, encoded: '\x80\x80\xc0\x00' },
	IntCase{ value: 2147483647, encoded: '\xff\xff\xff\xff\x07' },
	IntCase{ value: -2147483648, encoded: '\x80\x80\x80\x80\x78' },
]

// The unsigned equivalents. u32 needs five bytes for the top half of the
// range, and 4294967295 is the longest possible encoding.
const u32_cases = [
	UIntCase{ value: 0, encoded: '\x00' },
	UIntCase{ value: 1, encoded: '\x01' },
	UIntCase{ value: 127, encoded: '\x7f' },
	UIntCase{ value: 128, encoded: '\x80\x01' },
	UIntCase{ value: 16383, encoded: '\xff\x7f' },
	UIntCase{ value: 16384, encoded: '\x80\x80\x01' },
	UIntCase{ value: 2147483647, encoded: '\xff\xff\xff\xff\x07' },
	UIntCase{ value: 2147483648, encoded: '\x80\x80\x80\x80\x08' },
	UIntCase{ value: 4294967295, encoded: '\xff\xff\xff\xff\x0f' },
]

struct IntCase {
	value   i32
	encoded string
}

struct UIntCase {
	value   u32
	encoded string
}

fn test_encode_i32_known_vectors() {
	for c in i32_cases {
		enc := unsafe { c.encoded.str.vbytes(c.encoded.len) }
		assert leb128.encode_i32(c.value) == enc, c.encoded.hex()
	}
}

fn test_encode_u32_known_vectors() {
	for c in u32_cases {
		enc := unsafe { c.encoded.str.vbytes(c.encoded.len) }
		assert leb128.encode_u32(c.value) == enc, c.encoded.hex()
	}
}

fn test_i32_round_trip_and_byte_count() {
	for c in i32_cases {
		enc := unsafe { c.encoded.str.vbytes(c.encoded.len) }
		value, used := leb128.decode_i32(enc)
		assert value == c.value, c.encoded.hex()
		assert used == enc.len, '${c.encoded.hex()}: byte count ${used} != ${enc.len}'
		// Re-encoding the decoded value reproduces the same bytes.
		assert leb128.encode_i32(value) == enc, c.encoded.hex()
	}
}

fn test_u32_round_trip_and_byte_count() {
	for c in u32_cases {
		enc := unsafe { c.encoded.str.vbytes(c.encoded.len) }
		value, used := leb128.decode_u32(enc)
		assert value == c.value, c.encoded.hex()
		assert used == enc.len, '${c.encoded.hex()}: byte count ${used} != ${enc.len}'
		assert leb128.encode_u32(value) == enc, c.encoded.hex()
	}
}

// A 32-bit value must encode identically to the same value widened to 64
// bits: LEB128 is width agnostic for in-range values.
fn test_i32_encoding_matches_the_i64_encoding() {
	for c in i32_cases {
		assert leb128.encode_i32(c.value) == leb128.encode_i64(i64(c.value)), c.encoded.hex()
	}
}

fn test_u32_encoding_matches_the_u64_encoding() {
	for c in u32_cases {
		assert leb128.encode_u32(c.value) == leb128.encode_u64(u64(c.value)), c.encoded.hex()
	}
}

// The returned byte count is what makes a mixed-width buffer walkable.
fn test_decode_i32_walks_a_multi_value_buffer() {
	values := [i32(1), -2, 3, -4, 2147483647, -2147483648, 0]!
	// A 32-bit value needs at most five LEB128 bytes.
	mut buf := []u8{cap: values.len * 5}
	for v in values {
		buf << leb128.encode_i32(v)
	}
	mut offset := 0
	for i in 0 .. values.len {
		value, used := leb128.decode_i32(buf[offset..])
		assert value == values[i], 'index ${i}'
		assert used > 0, 'index ${i} consumed no bytes'
		offset += used
	}
	assert offset == buf.len, 'the walk overran the buffer'
}

fn test_decode_u32_walks_a_multi_value_buffer() {
	values := [u32(300), 70000, 4294967295, 0, 1, 127, 128]!
	// A 32-bit value needs at most five LEB128 bytes.
	mut buf := []u8{cap: values.len * 5}
	for v in values {
		buf << leb128.encode_u32(v)
	}
	mut offset := 0
	for i in 0 .. values.len {
		value, used := leb128.decode_u32(buf[offset..])
		assert value == values[i], 'index ${i}'
		assert used > 0, 'index ${i} consumed no bytes'
		offset += used
	}
	assert offset == buf.len, 'the walk overran the buffer'
}

// NOTE: the decoders do not reject over-long (non-canonical) encodings, so
// 0x80 0x00 reads as 0 rather than an error. That is lenient, not wrong for
// LEB128, and it is what the 64-bit functions do too, but it is pinned here
// so a change is visible.
fn test_decode_accepts_non_canonical_encodings() {
	encoded_data := [u8(0x80), 0x00]!
	// Both decoders borrow the exact-sized fixture for this test.
	encoded := unsafe { (&encoded_data[0]).vbytes(encoded_data.len) }
	v, used := leb128.decode_i32(encoded)
	assert v == 0
	assert used == 2
	uv, uused := leb128.decode_u32(encoded)
	assert uv == 0
	assert uused == 2
}

// Truncated input has no complete value and reports the documented failure length.
fn test_decode_reports_truncation_for_unterminated_input() {
	truncated_data := [u8(0x80), 0x80, 0x80]!
	// Both decoders borrow the exact-sized fixture for this test.
	truncated := unsafe { (&truncated_data[0]).vbytes(truncated_data.len) }
	sv, sused := leb128.decode_i32(truncated)
	assert sv == 0
	assert sused == 0
	uv, uused := leb128.decode_u32(truncated)
	assert uv == 0
	assert uused == 0
}

// The two width families agree about how many bytes an empty input uses.
fn test_decode_of_an_empty_input_reports_zero_bytes_for_both_signs() {
	iv, iused := leb128.decode_i32([]u8{})
	assert iv == 0
	assert iused == 0
	uv, uused := leb128.decode_u32([]u8{})
	assert uv == 0
	assert uused == 0
}
