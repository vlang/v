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
	mut buf := []u8{cap: 8}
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
	mut buf := []u8{cap: 4}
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
	mut buf := []u8{cap: 8}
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

const max_varint_wire = '\xff\xff\xff\xff\xff\xff\xff\xff\xff\x01'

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
	VarintVector{u64_max, max_varint_wire},
]!

fn test_put_varint_matches_size() {
	mut buf := []u8{cap: 10}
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

const test_zigzag_i32_values = [i32(0), 1, -1, 2, -2, 2147483647, -2147483648, 12345, -12345]!
const test_zigzag_i64_values = [i64(0), 1, -1, 2, -2, i64_max, i64_min, 1234567890123, -1234567890123]!

fn test_zigzag_round_trip() {
	for value in test_zigzag_i32_values {
		assert zigzag_decode_i32(zigzag_encode_i32(value)) == value, 'i32 ${value}'
	}
	for value in test_zigzag_i64_values {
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

const test_int32_varint_values = [i32(0), 1, -1, 2147483647, -2147483648]!

fn test_int32_varint_round_trips_through_varint() {
	mut data := []u8{cap: 10}
	for value in test_int32_varint_values {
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

const test_field_key_cases = [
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

fn test_split_field_key_round_trip() {
	for c in test_field_key_cases {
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

const test_field_numbers = [1, 15, 16, 1000, 100000, max_field_number]!
const test_field_wire_types = [WireType.varint, WireType.fixed64, WireType.length_delimited,
	WireType.fixed32]!

fn test_field_key_is_one_varint() {
	// Every field number a schema may use has to fit the tag encoding, or the
	// tag and the value would run together on the wire.
	mut buf := []u8{cap: 5}
	for number in test_field_numbers {
		for wire in test_field_wire_types {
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
	assert !is_packable(.start_group)
	assert !is_packable(.end_group)
}

// must_scalar returns the ProtoScalar `name` resolves to, failing if it does not.
fn must_scalar(name string) ProtoScalar {
	return scalar_by_name(name) or { panic('no scalar named ${name}') }
}

const test_non_scalar_names = ['bytes', 'string', 'nonsense']!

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
	for name in test_non_scalar_names {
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

const invalid_utf8_payload = '\xff\xfe'
const invalid_utf8_field_wire = '\x0a\x02\xff\xfe'
const packed_small_varints_wire = '\x0a\x03\x01\x02\x03'

fn packer_fixture_bytes(data string) []u8 {
	// Tests only read this view of the static wire fixture.
	return unsafe { data.str.vbytes(data.len) }
}

fn test_new_packer_starts_empty() {
	p := new_packer(EncodeOpts{})
	assert p.len() == 0
	assert p.bytes().len == 0
}

fn test_packer_writes_tag_and_value() {
	mut p := new_packer(EncodeOpts{ initial_cap: 3 })
	p.write_uint32(1, 150)
	// field 1, wire type 0 -> tag 0x08; 150 -> 0x96 0x01
	assert p.bytes() == packer_fixture_bytes('\x08\x96\x01')
	assert p.len() == 3
}

fn test_packer_len_delimited() {
	mut p := new_packer(EncodeOpts{ initial_cap: 4 })
	p.write_string(2, 'hi')!
	// field 2, wire type 2 -> tag 0x12; length 2; 'h' 'i'
	assert p.bytes() == packer_fixture_bytes('\x12\x02hi')
}

fn test_packer_writes_default_values_too() {
	// A Packer is a plain writer. It emits what it is told to, including
	// proto3 defaults; the presence rules live in the generated code.
	mut p := new_packer(EncodeOpts{ initial_cap: 2 })
	p.write_bool(1, false)
	assert p.bytes() == packer_fixture_bytes('\x08\x00')

	p.reset()
	p.write_uint32(1, 0)
	assert p.bytes() == packer_fixture_bytes('\x08\x00')
}

fn test_packer_negative_int32_takes_ten_bytes() {
	mut p := new_packer(EncodeOpts{ initial_cap: 11 })
	p.write_int32(1, -1)
	// tag plus the sign-extended 64-bit varint
	assert p.len() == 11
	data := p.bytes()
	assert data[0] == 0x08
	for i in 1 .. 10 {
		assert data[i] == 0xff, 'byte ${i} of the sign extension'
	}
	assert data[10] == 0x01
}

fn test_packer_sint32_negative_is_one_byte() {
	mut p := new_packer(EncodeOpts{ initial_cap: 2 })
	p.write_sint32(1, -1)
	assert p.bytes() == packer_fixture_bytes('\x08\x01')
}

fn test_packer_fixed_widths() {
	mut p := new_packer(EncodeOpts{ initial_cap: 9 })
	p.write_fixed32(1, 0x01020304)
	// tag 0x0d for field 1 wire type 5, then little-endian
	assert p.bytes() == packer_fixture_bytes('\x0d\x04\x03\x02\x01')

	p.reset()
	p.write_fixed64(1, 0x0102030405060708)
	assert p.bytes() == packer_fixture_bytes('\x09\x08\x07\x06\x05\x04\x03\x02\x01')
}

fn test_packer_floats() {
	mut p := new_packer(EncodeOpts{ initial_cap: 9 })
	p.write_float(1, f32(1.0))
	assert p.bytes() == packer_fixture_bytes('\x0d\x00\x00\x80\x3f')

	p.reset()
	p.write_double(1, f64(1.0))
	assert p.bytes() == packer_fixture_bytes('\x09\x00\x00\x00\x00\x00\x00\xf0\x3f')
}

fn test_packer_reset_keeps_capacity() {
	mut p := new_packer(EncodeOpts{ initial_cap: 64 })
	p.write_string(1, 'hello')!
	assert p.len() == 7
	cap_before := p.bytes().cap
	p.reset()
	assert p.len() == 0
	assert p.bytes().cap == cap_before, 'reset kept the allocation'
	// and the packer is usable again
	p.write_uint32(1, 1)
	assert p.bytes() == packer_fixture_bytes('\x08\x01')
}

fn test_packer_reserve_grows_once() {
	mut p := new_packer(EncodeOpts{ initial_cap: 4 })
	p.reserve(1000)
	assert p.bytes().cap >= 1000
	assert p.len() == 0, 'reserve must not change the length'
}

const packer_existing_data = [u8(0xaa), 0xbb]!

fn test_packer_from_existing_bytes() {
	// new_packer_from copies the bytes into its own buffer.
	data := unsafe { (&packer_existing_data[0]).vbytes(packer_existing_data.len) }
	mut p := new_packer_from(data, EncodeOpts{ initial_cap: 4 })
	p.write_uint32(1, 1)
	assert p.bytes() == packer_fixture_bytes('\xaa\xbb\x08\x01')
}

fn test_packer_write_string_rejects_bad_utf8_when_asked() {
	bad := invalid_utf8_payload

	mut strict := new_packer(EncodeOpts{ initial_cap: 8, validate_utf8: true })
	if _ := strict.write_string(1, bad) {
		assert false, 'expected invalid UTF-8 to be rejected'
	} else {
		assert err is InvalidUtf8Error
	}
	assert strict.len() == 0, 'a rejected string must not leave a partial field'

	// without the option the same bytes go through untouched
	mut lax := new_packer(EncodeOpts{ initial_cap: 4 })
	lax.write_string(1, bad)!
	assert lax.bytes() == packer_fixture_bytes(invalid_utf8_field_wire)

	// The strict writer still accepts valid multi-byte UTF-8.
	strict.write_string(1, 'héllo')!
	assert strict.len() == 1 + 1 + 6
}

const invalid_utf8_bytes = [u8(0xff), 0xfe]!

fn test_packer_write_bytes_is_exempt_from_utf8() {
	// `bytes` carries arbitrary octets by design, so validation must not
	// apply to it even when the option is on.
	mut p := new_packer(EncodeOpts{ initial_cap: 4, validate_utf8: true })
	// The writer only reads from this fixed two-byte buffer.
	data := unsafe { (&invalid_utf8_bytes[0]).vbytes(invalid_utf8_bytes.len) }
	p.write_bytes(1, data)
	assert p.bytes() == packer_fixture_bytes(invalid_utf8_field_wire)
}

fn test_packer_packed_varints() {
	mut p := new_packer(EncodeOpts{ initial_cap: 5 })
	p.write_packed_varints(1, [u64(1), 2, 3])
	// one tag, one length, then the values
	assert p.bytes() == packer_fixture_bytes(packed_small_varints_wire)
}

fn test_packer_packed_empty_still_writes_a_header() {
	// A present-but-empty list and an absent field are different on the wire,
	// so the empty case still emits the tag and a zero length.
	mut p := new_packer(EncodeOpts{ initial_cap: 2 })
	p.write_packed_varints(1, []u64{})
	assert p.bytes() == packer_fixture_bytes('\x0a\x00')
}

fn test_packer_packed_sint32s() {
	mut p := new_packer(EncodeOpts{ initial_cap: 5 })
	p.write_packed_sint32s(1, [-1, 1, -2])
	// zigzag: -1 -> 1, 1 -> 2, -2 -> 3
	assert p.bytes() == packer_fixture_bytes(packed_small_varints_wire)
}

fn test_packer_packed_fixed_and_float() {
	mut p := new_packer(EncodeOpts{ initial_cap: 10 })
	p.write_packed_fixed32s(1, [u32(1), 2])
	// two 32-bit values, little-endian
	assert p.bytes() == packer_fixture_bytes('\x0a\x08\x01\x00\x00\x00\x02\x00\x00\x00')

	p.reset()
	p.write_packed_floats(1, [f32(1.0)])
	assert p.bytes() == packer_fixture_bytes('\x0a\x04\x00\x00\x80\x3f')

	p.reset()
	p.write_packed_doubles(1, [f64(1.0)])
	assert p.bytes() == packer_fixture_bytes('\x0a\x08\x00\x00\x00\x00\x00\x00\xf0\x3f')
}

fn test_packer_many_fields_concatenate() {
	mut p := new_packer(EncodeOpts{ initial_cap: 8 })
	p.write_string(1, 'ab')!
	p.write_uint32(2, 3)
	p.write_bool(3, true)
	out := p.bytes()
	assert out == packer_fixture_bytes('\x0a\x02ab\x10\x03\x18\x01')
}

// The byte views borrow exact-size static fixtures for the readers and assertions.
const unpacker_tag_data = [u8(0x08), 0x96, 0x01]!
const unpacker_tag_bytes = unsafe { (&unpacker_tag_data[0]).vbytes(unpacker_tag_data.len) }

fn test_unpacker_reads_tag() {
	mut u := new_unpacker(unpacker_tag_bytes, DecodeOpts{})
	number, wire_type := u.read_tag()!
	assert number == 1
	assert wire_type == .varint
	assert u.read_uint32()! == 150
	assert u.eof()
	assert u.remaining() == 0
}

const unpacker_offsets_data = [u8(0x08), 0x01, 0x10, 0x02]!
const unpacker_offsets_bytes = unsafe { (&unpacker_offsets_data[0]).vbytes(unpacker_offsets_data.len) }

fn test_unpacker_offset_tracks_reads() {
	mut u := new_unpacker(unpacker_offsets_bytes, DecodeOpts{})
	assert u.offset() == 0
	u.read_tag()!
	assert u.offset() == 1
	u.read_uint32()!
	assert u.offset() == 2
	assert u.remaining() == 2
}

const unpacker_nonzero_bool_data = [u8(0x08), 0x02]!
const unpacker_nonzero_bool_bytes = unsafe { (&unpacker_nonzero_bool_data[0]).vbytes(unpacker_nonzero_bool_data.len) }

const test_bool_values = [true, false]!

fn test_unpacker_bool_round_trip() {
	// proto3 says any non-zero value is true, so a producer that wrote 2
	// instead of 1 still has to decode as true.
	mut p := new_packer(EncodeOpts{ initial_cap: 2 })
	for value in test_bool_values {
		p.reset()
		p.write_bool(1, value)
		mut u := new_unpacker(p.bytes(), DecodeOpts{})
		u.read_tag()!
		assert u.read_bool()! == value
	}
	mut u := new_unpacker(unpacker_nonzero_bool_bytes, DecodeOpts{})
	u.read_tag()!
	assert u.read_bool()! == true
}

fn test_unpacker_uint_round_trip() {
	mut p := new_packer(EncodeOpts{ initial_cap: 6 })
	p.write_uint32(1, 4294967295)
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	u.read_tag()!
	assert u.read_uint32()! == 4294967295
}

fn test_unpacker_int32_negative_round_trip() {
	mut p := new_packer(EncodeOpts{ initial_cap: 11 })
	p.write_int32(1, -2147483648)
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	u.read_tag()!
	assert u.read_int32()! == -2147483648
}

fn test_unpacker_int64_negative_round_trip() {
	mut p := new_packer(EncodeOpts{ initial_cap: 11 })
	p.write_int64(1, -9223372036854775807 - 1)
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	u.read_tag()!
	assert u.read_int64()! == -9223372036854775807 - 1
}

fn test_unpacker_sint_round_trip() {
	mut p := new_packer(EncodeOpts{ initial_cap: 7 })
	p.write_sint32(1, -12345)
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	u.read_tag()!
	assert u.read_sint32()! == -12345

	p.reset()
	p.write_sint64(1, -1234567890123)
	mut v := new_unpacker(p.bytes(), DecodeOpts{})
	v.read_tag()!
	assert v.read_sint64()! == -1234567890123
}

fn test_unpacker_fixed_round_trip() {
	mut p := new_packer(EncodeOpts{ initial_cap: 14 })
	p.write_fixed32(1, 0xdeadbeef)
	p.write_fixed64(2, 0x0123456789abcdef)
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	u.read_tag()!
	assert u.read_fixed32()! == 0xdeadbeef
	u.read_tag()!
	assert u.read_fixed64()! == 0x0123456789abcdef
	assert u.eof()
}

fn test_unpacker_sfixed_round_trip() {
	mut p := new_packer(EncodeOpts{ initial_cap: 14 })
	p.write_sfixed32(1, -12345)
	p.write_sfixed64(2, -1234567890123)
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	u.read_tag()!
	assert u.read_sfixed32()! == -12345
	u.read_tag()!
	assert u.read_sfixed64()! == -1234567890123
}

fn test_unpacker_float_round_trip() {
	mut p := new_packer(EncodeOpts{ initial_cap: 14 })
	p.write_float(1, f32(3.5))
	p.write_double(2, f64(-2.25))
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	u.read_tag()!
	assert u.read_float()! == f32(3.5)
	u.read_tag()!
	assert u.read_double()! == f64(-2.25)
}

const unpacker_byte_payload_data = [u8(0xde), 0xad, 0xbe, 0xef]!
const unpacker_byte_payload_bytes = unsafe { (&unpacker_byte_payload_data[0]).vbytes(unpacker_byte_payload_data.len) }

fn test_unpacker_string_and_bytes() {
	mut p := new_packer(EncodeOpts{ initial_cap: 13 })
	p.write_string(1, 'hello')!
	p.write_bytes(2, unpacker_byte_payload_bytes)
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	u.read_tag()!
	assert u.read_string()! == 'hello'
	u.read_tag()!
	assert u.read_bytes()! == unpacker_byte_payload_bytes
	assert u.eof()
}

const unpacker_invalid_utf8_data = [u8(0xff), 0xfe]!
const unpacker_invalid_utf8_bytes = unsafe { (&unpacker_invalid_utf8_data[0]).vbytes(unpacker_invalid_utf8_data.len) }

fn test_unpacker_read_string_rejects_bad_utf8_when_asked() {
	mut p := new_packer(EncodeOpts{ initial_cap: 4 })
	p.write_bytes(1, unpacker_invalid_utf8_bytes)
	mut strict := new_unpacker(p.bytes(), DecodeOpts{ validate_utf8: true })
	if number, _ := strict.read_tag() {
		if _ := strict.read_string() {
			assert false, 'expected invalid UTF-8 to be rejected at field ${number}'
		} else {
			assert err is InvalidUtf8Error
		}
	} else {
		assert false, 'expected the tag to read cleanly'
	}

	// the same payload is fine when validation is off
	mut lax := new_unpacker(p.bytes(), DecodeOpts{})
	lax.read_tag()!
	assert lax.read_string()! == '\xff\xfe'
}

fn test_unpacker_len_delimited_bounds() {
	// read_len_delimited starts at the length, not at a tag, so these buffers
	// begin with the count.
	// a length that claims more than the buffer holds
	mut overlong := new_unpacker(packer_fixture_bytes('\x05\x01'), DecodeOpts{})
	if got := overlong.read_len_delimited() {
		assert false, 'expected an overlong length to fail, got ${got}'
	} else {
		assert err is UnexpectedEofError
	}
}

const unpacker_exact_length_data = [u8(0x02), 0x01, 0x02]!
const unpacker_exact_length_bytes = unsafe { (&unpacker_exact_length_data[0]).vbytes(unpacker_exact_length_data.len) }
const unpacker_pair_data = [u8(0x01), 0x02]!
const unpacker_pair_bytes = unsafe { (&unpacker_pair_data[0]).vbytes(unpacker_pair_data.len) }
const unpacker_zero_length_data = [u8(0x00)]!
const unpacker_zero_length_bytes = unsafe { (&unpacker_zero_length_data[0]).vbytes(unpacker_zero_length_data.len) }

fn test_unpacker_len_delimited_exact_and_zero() {
	// a length of exactly what is left is fine
	mut ok := new_unpacker(unpacker_exact_length_bytes, DecodeOpts{})
	payload := ok.read_len_delimited()!
	assert payload == unpacker_pair_bytes
	// and so is a zero length
	mut zero := new_unpacker(unpacker_zero_length_bytes, DecodeOpts{})
	empty := zero.read_len_delimited()!
	assert empty.len == 0
}

fn test_unpacker_length_ceiling_is_checked_before_the_int_cast() {
	// A length is a 64-bit value while `int` is 32 bits on some targets, so
	// casting first would wrap. This declares u64 max with no payload behind
	// it: nine continuation bytes then the terminator, which is the longest
	// varint a 64-bit value can have.
	data := packer_fixture_bytes(max_varint_wire)
	mut u := new_unpacker(data, DecodeOpts{})
	if got := u.read_len_delimited() {
		assert false, 'expected the ceiling to reject this, got ${got}'
	} else {
		assert err is MaxLengthError
	}
}

fn test_unpacker_custom_length_ceiling() {
	// a length just past a tightened ceiling
	mut p := new_packer(EncodeOpts{ initial_cap: 18 })
	p.write_bytes(1, packer_fixture_bytes('\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa'))
	// start at the length the packer wrote, which is a full 16
	mut tight := new_unpacker(p.bytes()[1..], DecodeOpts{ max_length: 8 })
	if got := tight.read_len_delimited() {
		assert false, 'expected max_length 8 to reject 16 bytes, got ${got}'
	} else {
		assert err is MaxLengthError
	}
	// and the default ceiling is far above a small message
	mut roomy := new_unpacker(p.bytes()[1..], DecodeOpts{})
	payload := roomy.read_len_delimited()!
	assert payload.len == 16
}

fn test_unpacker_skip_field_steps_over_unknown_fields() {
	// The forward-compatibility requirement: a newer producer's extra field
	// must not break an older consumer.
	mut p := new_packer(EncodeOpts{ initial_cap: 30 })
	p.write_uint32(1, 42)
	p.write_string(99, 'a field from the future')!
	p.write_uint32(2, 7)

	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	mut seen := map[int]u64{}
	for !u.eof() {
		number, wire_type := u.read_tag()!
		if number == 1 || number == 2 {
			seen[number] = u.read_uint32()!
		} else {
			u.skip_field(number, wire_type)!
		}
	}
	assert seen[1] == 42
	assert seen[2] == 7
	assert seen.len == 2, 'the unknown field must not be recorded'
	assert u.eof()
}

fn test_unpacker_skip_field_rejects_when_unknown_fields_are_not_allowed() {
	mut p := new_packer(EncodeOpts{ initial_cap: 26 })
	p.write_string(99, 'a field from the future')!
	mut u := new_unpacker(p.bytes(), DecodeOpts{ allow_unknown_fields: false })
	number, wire_type := u.read_tag()!
	if _ := u.skip_field(number, wire_type) {
		assert false, 'expected the unknown field to be rejected'
	} else {
		assert err is UnknownFieldError
	}
}

fn test_unpacker_skip_covers_every_fixed_width() {
	mut p := new_packer(EncodeOpts{ initial_cap: 25 })
	p.write_uint32(10, 1)
	p.write_sint64(11, -5)
	p.write_fixed32(12, 9)
	p.write_fixed64(13, 9)
	p.write_string(14, 'x')!
	p.write_message(15, unpacker_pair_bytes)

	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	for _ in 0 .. 6 {
		number, wire_type := u.read_tag()!
		u.skip_field(number, wire_type)!
	}
	assert u.eof(), 'skipping every field must land exactly on the end'
}

const test_group_wire_types = [3, 4]!

fn test_unpacker_rejects_group_wire_types() {
	// start_group is tag ...| 3. A group's extent cannot be found without
	// reading fields the reader does not understand, so it is refused.
	for n in test_group_wire_types {
		data := [u8(0x08 | n), u8(0x01)]!
		// The reader borrows exactly the two bytes of this case.
		bytes := unsafe { (&data[0]).vbytes(data.len) }
		mut u := new_unpacker(bytes, DecodeOpts{})
		number, wire_type := u.read_tag()!
		if _ := u.skip_field(number, wire_type) {
			assert false, 'expected group wire type ${n} to be refused'
		} else {
			assert err is GroupUnsupportedError
		}
	}
}

const test_unassigned_wire_types = [6, 7]!

fn test_unpacker_rejects_unassigned_wire_types() {
	// Six and seven were never assigned, so a tag naming one is malformed
	// rather than merely unknown.
	for n in test_unassigned_wire_types {
		data := [u8(0x08 | n), u8(0x01)]!
		// The reader borrows exactly the two bytes of this case.
		bytes := unsafe { (&data[0]).vbytes(data.len) }
		mut u := new_unpacker(bytes, DecodeOpts{})
		if got, _ := u.read_tag() {
			assert false, 'expected wire type ${n} to be rejected, got ${got}'
		} else {
			assert err is UnknownWireTypeError
		}
	}
}

fn test_unpacker_rejects_out_of_range_field_number() {
	// Field number zero is reserved: a tag of zero names no field.
	mut u := new_unpacker(packer_fixture_bytes('\x00\x01'), DecodeOpts{})
	if got, _ := u.read_tag() {
		assert false, 'expected field number 0 to be rejected, got ${got}'
	} else {
		assert err is MalformedError
	}
}

fn test_unpacker_rejects_a_field_number_that_would_wrap_to_a_legal_one() {
	// 2^32 + 1 is 1 once truncated to 32 bits, so a target with a 32-bit `int`
	// would read it as field 1 unless the range is checked before the cast.
	mut data := []u8{cap: 6}
	put_varint(mut data, ((u64(1) << 32) | 1) << 3)
	data << u8(0x01)
	mut u := new_unpacker(data, DecodeOpts{})
	if got, _ := u.read_tag() {
		assert false, 'expected field number 2^32+1 to be rejected, got ${got}'
	} else {
		assert err is MalformedError
	}
	// The largest legal number still reads back as itself.
	mut ok := []u8{cap: 5}
	put_varint(mut ok, field_key(max_field_number, .varint))
	mut v := new_unpacker(ok, DecodeOpts{})
	number, _ := v.read_tag()!
	assert number == max_field_number
}

fn test_unpacker_depth_limit() {
	// Each outer message adds a field tag and a one-byte length.
	depth := 20
	mut payload := []u8{cap: 2 * depth + 1}
	for i in 0 .. depth {
		payload << u8(0x0a)
		payload << u8(2 * (depth - i) - 1)
	}
	payload << u8(0x00)
	mut u := new_unpacker(payload, DecodeOpts{ max_depth: 5 })
	for _ in 0 .. 5 {
		u.enter()!
	}
	if _ := u.enter() {
		assert false, 'expected the depth limit to stop the descent'
	} else {
		assert err is MaxDepthError
	}
}

fn test_unpacker_sub_reads_a_nested_message() {
	mut inner := new_packer(EncodeOpts{ initial_cap: 2 })
	inner.write_uint32(1, 99)
	mut outer := new_packer(EncodeOpts{ initial_cap: 6 })
	outer.write_message(1, inner.bytes())
	outer.write_uint32(2, 5)

	mut u := new_unpacker(outer.bytes(), DecodeOpts{})
	number, wire_type := u.read_tag()!
	assert number == 1
	assert wire_type == .length_delimited
	mut nested := u.sub()!
	inner_number, _ := nested.read_tag()!
	assert inner_number == 1
	assert nested.read_uint32()! == 99
	assert nested.eof()
	// the parent is positioned just past the nested payload
	u.read_tag()!
	assert u.read_uint32()! == 5
	assert u.eof()
}

fn test_unpacker_enter_leave_track_depth() {
	mut u := new_unpacker([]u8{}, DecodeOpts{})
	assert u.depth == 0
	u.enter()!
	u.enter()!
	assert u.depth == 2
	u.leave()
	assert u.depth == 1
	u.leave()
	assert u.depth == 0
	// leaving past zero must not wrap around
	u.leave()
	assert u.depth == 0
}

const unpacker_padded_varint_data = [u8(0x08), 0xac, 0x82, 0x00]!
const unpacker_padded_varint_bytes = unsafe { (&unpacker_padded_varint_data[0]).vbytes(unpacker_padded_varint_data.len) }

fn test_unpacker_nonminimal_varint_accepted_by_default() {
	// 300 padded to three bytes must still read as 300, because the spec asks
	// parsers to accept it.
	mut u := new_unpacker(unpacker_padded_varint_bytes, DecodeOpts{})
	u.read_tag()!
	assert u.read_uint32()! == 300
}

fn test_unpacker_nonminimal_varint_rejected_when_asked() {
	mut u := new_unpacker(unpacker_padded_varint_bytes,
		DecodeOpts{ reject_nonminimal_varint: true })
	u.read_tag()!
	if got := u.read_uint32() {
		assert false, 'expected the padded varint to be rejected, got ${got}'
	} else {
		assert err is MalformedError
	}
}

const unpacker_minimal_varint_data = [u8(0x08), 0xac, 0x02]!
const unpacker_minimal_varint_bytes = unsafe { (&unpacker_minimal_varint_data[0]).vbytes(unpacker_minimal_varint_data.len) }

fn test_unpacker_minimal_varint_passes_strict_mode() {
	mut u := new_unpacker(unpacker_minimal_varint_bytes,
		DecodeOpts{ reject_nonminimal_varint: true })
	u.read_tag()!
	assert u.read_uint32()! == 300
}

fn test_unpacker_truncated_value_fails() {
	// tag says varint, but the varint runs off the end
	data := [u8(0x08), u8(0x80)]!
	// Keep the original two-byte boundary when borrowing the fixture.
	bytes := unsafe { (&data[0]).vbytes(data.len) }
	mut u := new_unpacker(bytes, DecodeOpts{})
	u.read_tag()!
	if got := u.read_uint32() {
		assert false, 'expected a truncated value to fail, got ${got}'
	} else {
		assert err is UnexpectedEofError
	}
}

fn test_unpacker_packed_reads_back() {
	// A packed field is one length-delimited run of values; unpack it by hand
	// the way generated code does.
	mut p := new_packer(EncodeOpts{ initial_cap: 7 })
	p.write_packed_varints(1, [u64(1), 200, 300])
	mut u := new_unpacker(p.bytes(), DecodeOpts{})
	number, wire_type := u.read_tag()!
	assert number == 1
	assert wire_type == .length_delimited
	mut values := []u64{cap: 3}
	mut sub := u.sub()!
	for !sub.eof() {
		values << sub.read_varint()!
	}
	assert values == [u64(1), 200, 300]
}
