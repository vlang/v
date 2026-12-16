module protobuf

// The fixed-width readers and writer assertions only read these exact-size fixtures.
const fixed32_fixture_data = [u8(0x04), 0x03, 0x02, 0x01]!
const fixed64_fixture_data = [u8(0x08), 0x07, 0x06, 0x05, 0x04, 0x03, 0x02, 0x01]!
const fixed32_fixture_bytes = unsafe { (&fixed32_fixture_data[0]).vbytes(fixed32_fixture_data.len) }
const fixed64_fixture_bytes = unsafe { (&fixed64_fixture_data[0]).vbytes(fixed64_fixture_data.len) }

fn test_put_fixed32_is_little_endian() {
	mut buf := []u8{cap: 4}
	put_fixed32(mut buf, 0x01020304)
	assert buf == fixed32_fixture_bytes
}

fn test_put_fixed64_is_little_endian() {
	mut buf := []u8{cap: 8}
	put_fixed64(mut buf, 0x0102030405060708)
	assert buf == fixed64_fixture_bytes
}

fn test_get_fixed32_known_encoding() {
	value, pos := get_fixed32(fixed32_fixture_bytes, 0)!
	assert value == 0x01020304
	assert pos == 4
}

fn test_get_fixed64_known_encoding() {
	value, pos := get_fixed64(fixed64_fixture_bytes, 0)!
	assert value == 0x0102030405060708
	assert pos == 8
}

fn test_fixed_round_trip() {
	values := [u32(0), 1, 0x7f, 0x80, 0xff, 0xffff, 0x7fff_ffff, 0x8000_0000, u32(0xffff_ffff)]!
	mut buf := []u8{}
	for value in values {
		buf.clear()
		put_fixed32(mut buf, value)
		got, pos := get_fixed32(buf, 0)!
		assert got == value, 'fixed32 ${value} came back as ${got}'
		assert pos == 4
	}
	bigs := [u64(0), 1, 0xffff_ffff, 0x1_0000_0000, 0x8000_0000_0000_0000, u64(0xffff_ffff_ffff_ffff)]!
	for value in bigs {
		buf.clear()
		put_fixed64(mut buf, value)
		got, pos := get_fixed64(buf, 0)!
		assert got == value, 'fixed64 ${value} came back as ${got}'
		assert pos == 8
	}
}

const fixed32_offset_data = [u8(0xaa), 0xbb, 0x04, 0x03, 0x02, 0x01]!

fn test_get_fixed32_at_offset() {
	// get_fixed32 only reads from the six-byte fixture.
	data := unsafe { (&fixed32_offset_data[0]).vbytes(fixed32_offset_data.len) }
	value, pos := get_fixed32(data, 2)!
	assert value == 0x01020304
	assert pos == 6
}

fn test_get_fixed32_truncated_fails() {
	if got, _ := get_fixed32([u8(0x01), u8(0x02), u8(0x03)], 0) {
		assert false, 'expected a truncated fixed32 to fail, got ${got}'
	} else {
		assert err is UnexpectedEofError
	}
}

fn test_get_fixed64_truncated_fails() {
	if got, _ := get_fixed64([u8(0x01), u8(0x02), u8(0x03), u8(0x04), u8(0x05), u8(0x06), u8(0x07)], 0) {
		assert false, 'expected a truncated fixed64 to fail, got ${got}'
	} else {
		assert err is UnexpectedEofError
	}
}

fn expected_float_wire(expected string) []u8 {
	// Test assertions only read this byte view of the static wire fixture.
	return unsafe { expected.str.vbytes(expected.len) }
}

fn test_put_float_known_bit_pattern() {
	// 1.0f is 0x3f800000, little-endian.
	mut buf := []u8{cap: 4}
	put_float(mut buf, f32(1.0))
	assert buf == expected_float_wire('\x00\x00\x80\x3f')

	// 0.5f is 0x3f000000.
	buf.clear()
	put_float(mut buf, f32(0.5))
	assert buf == expected_float_wire('\x00\x00\x00\x3f')

	// -2.0f is 0xc0000000.
	buf.clear()
	put_float(mut buf, f32(-2.0))
	assert buf == expected_float_wire('\x00\x00\x00\xc0')
}

fn test_put_double_known_bit_pattern() {
	// 1.0 is 0x3ff0000000000000, little-endian.
	mut buf := []u8{cap: 8}
	put_double(mut buf, f64(1.0))
	assert buf == expected_float_wire('\x00\x00\x00\x00\x00\x00\xf0\x3f')

	// -0.5 is 0xbfe0000000000000.
	buf.clear()
	put_double(mut buf, f64(-0.5))
	assert buf == expected_float_wire('\x00\x00\x00\x00\x00\x00\xe0\xbf')
}

fn test_float_round_trip() {
	values := [f32(0.0), 1.0, -1.0, 0.5, -0.5, 3.14159, 1e30, -1e-30]!
	mut buf := []u8{}
	for value in values {
		buf.clear()
		put_float(mut buf, value)
		assert buf.len == 4
		got, pos := get_float(buf, 0)!
		assert got == value, 'float ${value} came back as ${got}'
		assert pos == 4
	}
}

fn test_double_round_trip() {
	values := [f64(0.0), 1.0, -1.0, 0.5, -0.5, 3.141592653589793, 1e300, -1e-300]!
	mut buf := []u8{}
	for value in values {
		buf.clear()
		put_double(mut buf, value)
		assert buf.len == 8
		got, pos := get_double(buf, 0)!
		assert got == value, 'double ${value} came back as ${got}'
		assert pos == 8
	}
}

fn test_float_nan_and_infinity_survive() {
	// The bit pattern is what travels, so these must round trip unchanged.
	// The values are built from bits because this compiler exposes no infinity
	// or NaN literal, and the test is about the bits anyway.
	pos_inf := unsafe { U32F32{ u: 0x7f80_0000 }.f }
	neg_inf := unsafe { U64F64{ u: 0xfff0_0000_0000_0000 }.f }

	mut buf := []u8{cap: 8}
	put_float(mut buf, pos_inf)
	assert buf == expected_float_wire('\x00\x00\x80\x7f')
	got, _ := get_float(buf, 0)!
	assert got == pos_inf
	// An infinite float is still exactly as wide as a finite one.
	assert buf.len == 4

	buf.clear()
	put_double(mut buf, neg_inf)
	assert buf == expected_float_wire('\x00\x00\x00\x00\x00\x00\xf0\xff')
	gotd, _ := get_double(buf, 0)!
	assert gotd == neg_inf
}

fn test_nan_survives_as_a_bit_pattern() {
	// NaN never compares equal to itself, so only the bytes can be checked.
	nan_bits := u32(0x7fc0_0000)
	mut buf := []u8{cap: 4}
	put_float(mut buf, unsafe { U32F32{ u: nan_bits }.f })
	assert buf == expected_float_wire('\x00\x00\xc0\x7f')
	back, _ := get_float(buf, 0)!
	assert unsafe { U32F32{ f: back }.u } == nan_bits
}

fn test_negative_zero_is_preserved() {
	// -0.0 and 0.0 compare equal, so only the bytes can tell them apart.
	mut pos_buf := []u8{cap: 4}
	mut neg_buf := []u8{cap: 4}
	put_float(mut pos_buf, f32(0.0))
	put_float(mut neg_buf, unsafe { U32F32{ u: 0x8000_0000 }.f })
	assert pos_buf == expected_float_wire('\x00\x00\x00\x00')
	assert neg_buf == expected_float_wire('\x00\x00\x00\x80')
	assert pos_buf != neg_buf
}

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

// KeyCase is a field number paired with the wire type it should survive as.
struct KeyCase {
	number int
	wire   WireType
}

fn test_field_key_layout() {
	// The three low bits hold the wire type; everything above is the field
	// number shifted up by three.
	assert field_key(1, .varint) == 0x08
	assert field_key(1, .fixed64) == 0x09
	assert field_key(1, .length_delimited) == 0x0a
	assert field_key(2, .varint) == 0x10
	assert field_key(2, .fixed64) == 0x11
	assert field_key(3, .length_delimited) == 0x1a
	assert field_key(15, .fixed32) == 0x7d
	assert field_key(16, .varint) == 0x80
	assert field_key(16, .fixed64) == 0x81
	assert field_key(2047, .length_delimited) == 0x3ffa
	assert field_key(2048, .varint) == 0x4000
}

fn test_split_field_key_round_trip() {
	cases := [
		KeyCase{
			number: 1
			wire:   .varint
		},
		KeyCase{
			number: 1
			wire:   .length_delimited
		},
		KeyCase{
			number: 2
			wire:   .fixed64
		},
		KeyCase{
			number: 15
			wire:   .fixed32
		},
		KeyCase{
			number: 16
			wire:   .varint
		},
		KeyCase{
			number: 1234
			wire:   .length_delimited
		},
		KeyCase{
			number: max_field_number
			wire:   .fixed32
		},
	]!
	for c in cases {
		field, wire := split_field_key(field_key(c.number, c.wire))
		assert field == c.number, 'field number survived as ${field}'
		assert wire == c.wire, 'wire type survived as ${wire}'
	}
}

fn test_split_field_key_masks_wire_type() {
	// Six and seven are not assigned by the spec, but the mask still has to
	// keep them out of the field number rather than letting them bleed upward.
	high, _ := split_field_key(u64(0x0f))
	assert high == 1
	low, _ := split_field_key(u64(0x07))
	assert low == 0
}

fn test_max_field_number_fits_a_varint() {
	// The largest legal tag is 29 bits of field number plus 3 of wire type,
	// which is still only 32 bits, so five bytes at most.
	key := field_key(max_field_number, .length_delimited)
	assert varint_size(key) == 5
	field, wire := split_field_key(key)
	assert field == max_field_number
	assert wire == .length_delimited
}

fn test_field_key_valid_range() {
	assert field_key_valid(1)
	assert field_key_valid(max_field_number)
	assert !field_key_valid(0)
	assert !field_key_valid(-1)
	assert !field_key_valid(max_field_number + 1)
}

fn test_field_key_is_one_varint() {
	// Every field number a schema may use has to fit the tag encoding, or the
	// tag and the value would run together on the wire.
	mut buf := []u8{cap: 5}
	for number in [1, 15, 16, 1000, 100000, max_field_number] {
		for wire in [WireType.varint, WireType.fixed64, WireType.length_delimited, WireType.fixed32]! {
			buf.clear()
			put_varint(mut buf, field_key(number, wire))
			back, pos := read_varint(buf, 0)!
			assert pos == buf.len
			got_field, got_wire := split_field_key(back)
			assert got_field == number, 'field ${number} came back as ${got_field}'
			assert got_wire == wire
		}
	}
}

fn test_wire_type_numbers_are_fixed_by_the_spec() {
	// These numbers are the encoding, not an implementation detail. Changing
	// one would silently break interoperability, so they are asserted directly.
	assert int(WireType.varint) == 0
	assert int(WireType.fixed64) == 1
	assert int(WireType.length_delimited) == 2
	assert int(WireType.start_group) == 3
	assert int(WireType.end_group) == 4
	assert int(WireType.fixed32) == 5
}

fn test_wire_type_valid() {
	assert wire_type_valid(0)
	assert wire_type_valid(1)
	assert wire_type_valid(2)
	assert wire_type_valid(5)
	// Six and seven are unassigned, and a tag carrying one is malformed.
	assert !wire_type_valid(6)
	assert !wire_type_valid(7)
	assert !wire_type_valid(-1)
}

fn test_is_packable() {
	// The spec packs every repeated numeric type and leaves the rest alone.
	assert is_packable(.varint)
	assert is_packable(.fixed32)
	assert is_packable(.fixed64)
	assert !is_packable(.length_delimited)
}

// must_scalar returns the ProtoScalar `name` resolves to, failing if it does not.
fn must_scalar(name string) ProtoScalar {
	return scalar_by_name(name) or { panic('no scalar named ${name}') }
}

fn test_scalar_by_name_covers_the_schema_vocabulary() {
	assert must_scalar('bool') == .boolean
	assert must_scalar('boolean') == .boolean
	assert must_scalar('int32') == .int32
	assert must_scalar('int64') == .int64
	assert must_scalar('uint32') == .uint32
	assert must_scalar('uint64') == .uint64
	assert must_scalar('sint32') == .sint32
	assert must_scalar('sint64') == .sint64
	assert must_scalar('fixed32') == .fixed32
	assert must_scalar('sfixed32') == .sfixed32
	assert must_scalar('fixed64') == .fixed64
	assert must_scalar('sfixed64') == .sfixed64
	assert must_scalar('float') == .float32
	assert must_scalar('double') == .float64
	// not scalars: the generator must not confuse these for numbers
	for name in ['bytes', 'string', 'nonsense'] {
		if scalar_by_name(name) != none {
			assert false, '${name} must not resolve to a scalar'
		}
	}
}

fn test_scalar_wire_types_match_the_spec() {
	assert ProtoScalar.boolean.wire_type() == .varint
	assert ProtoScalar.int32.wire_type() == .varint
	assert ProtoScalar.int64.wire_type() == .varint
	assert ProtoScalar.uint32.wire_type() == .varint
	assert ProtoScalar.uint64.wire_type() == .varint
	assert ProtoScalar.sint32.wire_type() == .varint
	assert ProtoScalar.sint64.wire_type() == .varint
	assert ProtoScalar.fixed32.wire_type() == .fixed32
	assert ProtoScalar.sfixed32.wire_type() == .fixed32
	assert ProtoScalar.float32.wire_type() == .fixed32
	assert ProtoScalar.fixed64.wire_type() == .fixed64
	assert ProtoScalar.sfixed64.wire_type() == .fixed64
	assert ProtoScalar.float64.wire_type() == .fixed64
}

fn test_error_messages_name_the_module_and_position() {
	// The byte offset is the only way to locate a problem inside a nested
	// payload, so every message has to carry it.
	eof := unexpected_eof_at(42, 4, 1)
	assert eof.msg() == 'protobuf: unexpected end of input at pos 42: need 4 bytes, have 1'

	bad := malformed_at(7, 'tag is zero')
	assert bad.msg() == 'protobuf: malformed at pos 7: tag is zero'

	wt := unknown_wire_type(3, 6)
	assert wt.msg() == 'protobuf: unknown wire type 6 at pos 3'

	depth := max_depth_exceeded(11, 100)
	assert depth.msg() == 'protobuf: message nesting deeper than 100 at pos 11'

	length := max_length_exceeded(5, 1 << 40, 1024)
	assert length.msg().contains('exceeds the 1024 byte limit')

	utf8 := invalid_utf8_at(9)
	assert utf8.msg() == 'protobuf: string field at pos 9 is not valid UTF-8'

	unknown := unknown_field_at(13, 77)
	assert unknown.msg() == 'protobuf: unknown field number 77 at pos 13'

	group := group_unsupported_at(17, 5)
	assert group.msg() == 'protobuf: group field 5 at pos 17 is not supported'

	mismatch := wire_type_mismatch(2, .varint, .length_delimited)
	assert mismatch.msg() ==
		'protobuf: field 2 cannot be read as wire type length_delimited, expected varint'

	missing := MissingFieldError{ name: 'query' }
	assert missing.msg() == 'protobuf: required field `query` is missing'
}

fn test_errors_are_pattern_matchable() {
	// The point of typed errors: a caller can branch on the kind without
	// matching on message text.
	handlers := fn (e IError) string {
		if e is UnexpectedEofError {
			return 'truncated'
		} else if e is WireTypeMismatchError {
			return 'mismatch'
		}
		return 'other'
	}
	assert handlers(unexpected_eof_at(0, 2, 0)) == 'truncated'
	assert handlers(wire_type_mismatch(1, .varint, .fixed32)) == 'mismatch'
	assert handlers(malformed_at(0, 'x')) == 'other'
}
