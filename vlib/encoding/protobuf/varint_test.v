module protobuf

// u64_max and the int64 bounds are spelled out rather than taken from u64_max
// and friends, which this compiler does not provide.
const u64_max = u64(0xffff_ffff_ffff_ffff)
const i64_max = i64(0x7fff_ffff_ffff_ffff)
const i64_min = i64(-0x8000_0000_0000_0000)

fn test_varint_size() {
	assert varint_size(0) == 1
	assert varint_size(1) == 1
	assert varint_size(127) == 1
	assert varint_size(128) == 2
	assert varint_size(300) == 2
	assert varint_size(16383) == 2
	assert varint_size(16384) == 3
	assert varint_size(u64(0xffff_ffff)) == 5
	assert varint_size(u64(0xffff_ffff_ffff_ffff)) == 10
}

struct VarintVector {
	value   u64
	encoded string
}

// The examples from the protobuf encoding spec, plus the 10-byte maximum.
const varint_vectors = [
	VarintVector{0, '\x00'},
	VarintVector{1, '\x01'},
	VarintVector{127, '\x7f'},
	VarintVector{128, '\x80\x01'},
	VarintVector{300, '\xac\x02'},
	VarintVector{16383, '\xff\x7f'},
	VarintVector{16384, '\x80\x80\x01'},
	VarintVector{0xffff_ffff, '\xff\xff\xff\xff\x0f'},
	VarintVector{u64_max, '\xff\xff\xff\xff\xff\xff\xff\xff\xff\x01'},
]!

fn test_put_varint_matches_size() {
	mut buf := []u8{}
	for v in varint_vectors {
		buf.clear()
		put_varint(mut buf, v.value)
		assert buf.len == varint_size(v.value), 'varint_size(${v.value})'
	}
}

fn test_put_varint_known_encodings() {
	mut buf := []u8{cap: 10}
	for v in varint_vectors {
		buf.clear()
		put_varint(mut buf, v.value)
		// The expected bytes are read directly from the static vector.
		expected := unsafe { v.encoded.str.vbytes(v.encoded.len) }
		assert buf == expected, 'encoding of ${v.value}'
	}
}

fn test_read_varint_round_trip() {
	mut data := []u8{cap: 10}
	for v in varint_vectors {
		data.clear()
		put_varint(mut data, v.value)
		got, pos := read_varint(data, 0)!
		assert got == v.value, 'round trip of ${v.value} gave ${got}'
		assert pos == data.len
	}
}

fn test_read_varint_at_offset() {
	data := [u8(0xaa), 0xac, 0x02, 0xbb]!
	// The byte view keeps the original reader input length.
	bytes := unsafe { (&data[0]).vbytes(data.len) }
	got, pos := read_varint(bytes, 1)!
	assert got == 300
	assert pos == 3
	// the trailing byte is untouched
	assert data[pos] == 0xbb
}

fn test_read_varint_accepts_nonminimal_encoding() {
	// The spec requires parsers to accept a varint padded with a redundant zero
	// group. 300 is `ac 02` in its shortest form, and `ac 82 00` is the same
	// value written in three bytes.
	data := [u8(0xac), u8(0x82), u8(0x00)]!
	// The byte view keeps the original reader input length.
	bytes := unsafe { (&data[0]).vbytes(data.len) }
	got, pos := read_varint(bytes, 0)!
	assert got == 300
	assert pos == 3
}

fn test_read_varint_truncated_fails() {
	data := [u8(0x80)]!
	// The reader sees exactly one byte for the truncated value.
	bytes := unsafe { (&data[0]).vbytes(data.len) }
	if got, _ := read_varint(bytes, 0) {
		assert false, 'expected a truncated varint to fail, got ${got}'
	} else {
		assert err is UnexpectedEofError
	}
}

fn test_read_varint_too_long_fails() {
	// Eleven continuation bytes exceeds what 64 bits can need.
	data := [11]u8{init: 0x80}
	// The byte view keeps the original reader input length.
	bytes := unsafe { (&data[0]).vbytes(data.len) }
	if got, _ := read_varint(bytes, 0) {
		assert false, 'expected an overlong varint to fail, got ${got}'
	} else {
		assert err is MalformedError
	}
}

fn test_read_varint_tenth_byte_overflow_is_truncated() {
	// The tenth byte may only carry one significant bit. The reference
	// implementations accept the rest and drop the excess, so a producer's
	// overflow must not break a consumer.
	data := [u8(0xff), u8(0xff), u8(0xff), u8(0xff), u8(0xff), u8(0xff), u8(0xff), u8(0xff), u8(0xff),
		u8(0x7f)]!
	// The byte view keeps the original reader input length.
	bytes := unsafe { (&data[0]).vbytes(data.len) }
	got, pos := read_varint(bytes, 0)!
	assert got == u64_max
	assert pos == 10
}

fn test_zigzag_encode_i32() {
	assert zigzag_encode_i32(0) == 0
	assert zigzag_encode_i32(-1) == 1
	assert zigzag_encode_i32(1) == 2
	assert zigzag_encode_i32(-2) == 3
	assert zigzag_encode_i32(2) == 4
	assert zigzag_encode_i32(2147483647) == 4294967294
	assert zigzag_encode_i32(-2147483648) == 4294967295
}

fn test_zigzag_encode_i64() {
	assert zigzag_encode_i64(0) == 0
	assert zigzag_encode_i64(-1) == 1
	assert zigzag_encode_i64(1) == 2
	assert zigzag_encode_i64(-2) == 3
	assert zigzag_encode_i64(i64_max) == u64_max - 1
	assert zigzag_encode_i64(i64_min) == u64_max
}

fn test_zigzag_round_trip() {
	i32s := [i32(0), 1, -1, 2, -2, 2147483647, -2147483648, 12345, -12345]!
	for value in i32s {
		assert zigzag_decode_i32(zigzag_encode_i32(value)) == value, 'i32 ${value}'
	}
	i64s := [i64(0), 1, -1, 2, -2, i64_max, i64_min, 1234567890123, -1234567890123]!
	for value in i64s {
		assert zigzag_decode_i64(zigzag_encode_i64(value)) == value, 'i64 ${value}'
	}
}

fn test_zigzag_keeps_small_negatives_small() {
	// The point of zigzag: -1 costs one byte, where an int32 would cost ten.
	assert varint_size(u64(zigzag_encode_i32(-1))) == 1
	assert varint_size(u64(zigzag_encode_i32(-64))) == 1
	assert varint_size(u64(zigzag_encode_i32(-65))) == 2
	// by contrast the plain int32 encoding
	assert varint_size(int32_varint(-1)) == 10
}

fn test_int32_varint_sign_extends_negative() {
	// int32 has no compact negative form: the spec requires sign extension to
	// 64 bits, so -1 takes ten bytes rather than being truncated to 1.
	assert int32_varint(0) == 0
	assert int32_varint(1) == 1
	assert int32_varint(-1) == u64_max
	assert int32_varint(2147483647) == 2147483647
	assert int32_varint(-2147483648) == 0xffff_ffff_8000_0000
}

fn test_int64_varint_sign_extends_negative() {
	assert int64_varint(0) == 0
	assert int64_varint(-1) == u64_max
	assert int64_varint(i64_max) == i64_max
	assert int64_varint(i64_min) == 0x8000_0000_0000_0000
}

fn test_int32_varint_round_trips_through_varint() {
	mut data := []u8{cap: 10}
	for value in [i32(0), 1, -1, 2147483647, -2147483648]! {
		data.clear()
		put_varint(mut data, int32_varint(value))
		got, _ := read_varint(data, 0)!
		assert i32(got) == value, 'int32 ${value} came back as ${got}'
	}
}
