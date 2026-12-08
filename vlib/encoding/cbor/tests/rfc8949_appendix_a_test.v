// RFC 8949 Appendix A conformance tests. Each entry is taken verbatim
// from the published `cbor/test-vectors` list. Roundtrip-true entries
// are exercised in both directions (encode-and-compare-bytes plus
// decode-and-compare-value); roundtrip-false entries are decode-only,
// which matches the test-vector flag.
//
// Wire fixtures use byte arrays or string literals, including hexadecimal and escaped binary forms.
module main

import encoding.cbor
import math

fn bytes_eq(a []u8, b []u8) bool {
	if a.len != b.len {
		return false
	}
	for i in 0 .. a.len {
		if a[i] != b[i] {
			return false
		}
	}
	return true
}

fn matches_wire(got []u8, expected string) bool {
	if got.len != expected.len {
		return false
	}
	// Compare the existing buffers directly after checking their lengths.
	return got.len == 0 || unsafe { vmemcmp(got.data, expected.str, got.len) == 0 }
}

@[inline]
fn borrow_wire_bytes(wire string) []u8 {
	// These string literals are static fixtures that the decoder only reads.
	return unsafe { wire.str.vbytes(wire.len) }
}

fn assert_encode_uint(v u64, expected string) {
	got := cbor.encode[u64](v, cbor.EncodeOpts{ initial_cap: expected.len }) or { panic(err) }
	if !matches_wire(got, expected) {
		panic('encode u64 ${v}: got ${got.hex()}, want ${expected.bytes().hex()}')
	}
}

fn assert_encode_int(v i64, expected string) {
	got := cbor.encode[i64](v, cbor.EncodeOpts{ initial_cap: expected.len }) or { panic(err) }
	if !matches_wire(got, expected) {
		panic('encode i64 ${v}: got ${got.hex()}, want ${expected.bytes().hex()}')
	}
}

// ---------------------------------------------------------------------
// Unsigned integers (major type 0)
// ---------------------------------------------------------------------

fn test_unsigned_zero() {
	assert_encode_uint(0, '\x00')
}

fn test_unsigned_small() {
	assert_encode_uint(1, '\x01')
	assert_encode_uint(10, '\x0a')
	assert_encode_uint(23, '\x17')
}

fn test_unsigned_one_byte() {
	assert_encode_uint(24, '\x18\x18')
	assert_encode_uint(25, '\x18\x19')
	assert_encode_uint(100, '\x18\x64')
	assert_encode_uint(0xff, '\x18\xff')
}

fn test_unsigned_two_bytes() {
	assert_encode_uint(1000, '\x19\x03\xe8')
	assert_encode_uint(0xffff, '\x19\xff\xff')
}

fn test_unsigned_four_bytes() {
	assert_encode_uint(1_000_000, '\x1a\x00\x0f\x42\x40')
	assert_encode_uint(0xffffffff, '\x1a\xff\xff\xff\xff')
}

fn test_unsigned_eight_bytes() {
	assert_encode_uint(1_000_000_000_000, '\x1b\x00\x00\x00\xe8\xd4\xa5\x10\x00')
	assert_encode_uint(u64(0xffffffffffffffff), '\x1b\xff\xff\xff\xff\xff\xff\xff\xff')
}

// ---------------------------------------------------------------------
// Negative integers (major type 1)
// ---------------------------------------------------------------------

fn test_negative_small() {
	assert_encode_int(-1, '\x20')
	assert_encode_int(-10, '\x29')
}

fn test_negative_one_byte() {
	assert_encode_int(-100, '\x38\x63')
}

fn test_negative_two_bytes() {
	assert_encode_int(-1000, '\x39\x03\xe7')
}

fn test_negative_extreme() {
	// -2^63 still fits i64.
	assert_encode_int(-9_223_372_036_854_775_808, '\x3b\x7f\xff\xff\xff\xff\xff\xff\xff')
}

fn test_negative_lower_bound_via_packer() {
	expected := '\x3b\xff\xff\xff\xff\xff\xff\xff\xff'
	// -2^64 (lower bound of CBOR negative ints) requires the full u64
	// argument and can't be represented as an i64.
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: expected.len })
	p.pack_negative_arg(u64(0xffffffffffffffff))
	got := p.bytes()
	assert matches_wire(got, expected), 'got ${got.hex()}, want ${expected.bytes().hex()}'
}

// ---------------------------------------------------------------------
// Floats — preferred serialisation (RFC 8949 §4.2.2)
// ---------------------------------------------------------------------

fn assert_encode_float(v f64, expected string) {
	got := cbor.encode[f64](v, cbor.EncodeOpts{ initial_cap: expected.len }) or { panic(err) }
	if !matches_wire(got, expected) {
		panic('encode f64 ${v}: got ${got.hex()}, want ${expected.bytes().hex()}')
	}
}

fn test_float_zero() {
	assert_encode_float(0.0, '\xf9\x00\x00')
	// -0.0 — distinct bit pattern from +0.0.
	neg_zero := math.f64_from_bits(u64(0x8000000000000000))
	assert_encode_float(neg_zero, '\xf9\x80\x00')
}

fn test_float_simple_values() {
	assert_encode_float(1.0, '\xf9\x3c\x00')
	assert_encode_float(1.5, '\xf9\x3e\x00')
	assert_encode_float(65504.0, '\xf9\x7b\xff')
	assert_encode_float(-4.0, '\xf9\xc4\x00')
}

fn test_float_subnormal_half() {
	// 2^-24 — smallest positive half subnormal (preserved exactly in f32/f64).
	assert_encode_float(5.960464477539063e-08, '\xf9\x00\x01')
	// 2^-14 — smallest positive normal half.
	assert_encode_float(6.103515625e-05, '\xf9\x04\x00')
}

fn test_float_single() {
	assert_encode_float(100000.0, '\xfa\x47\xc3\x50\x00')
	assert_encode_float(3.4028234663852886e+38, '\xfa\x7f\x7f\xff\xff')
}

fn test_float_double() {
	assert_encode_float(1.1, '\xfb\x3f\xf1\x99\x99\x99\x99\x99\x9a')
	assert_encode_float(1.0e+300, '\xfb\x7e\x37\xe4\x3c\x88\x00\x75\x9c')
	assert_encode_float(-4.1, '\xfb\xc0\x10\x66\x66\x66\x66\x66\x66')
}

fn test_float_special_values() {
	assert_encode_float(math.inf(1), '\xf9\x7c\x00')
	assert_encode_float(math.inf(-1), '\xf9\xfc\x00')
	// NaN — encoder collapses to the canonical quiet NaN.
	expected := '\xf9\x7e\x00'
	got := cbor.encode[f64](math.nan(), cbor.EncodeOpts{ initial_cap: expected.len }) or {
		panic(err)
	}
	assert matches_wire(got, expected), 'NaN encoded as ${got.hex()}, want f97e00'
}

// ---------------------------------------------------------------------
// Booleans, null, undefined
// ---------------------------------------------------------------------

fn test_bool_false() {
	got := cbor.encode[bool](false, cbor.EncodeOpts{ initial_cap: 1 }) or { panic(err) }
	assert got.len == 1 && got[0] == 0xf4
}

fn test_bool_true() {
	got := cbor.encode[bool](true, cbor.EncodeOpts{ initial_cap: 1 }) or { panic(err) }
	assert got.len == 1 && got[0] == 0xf5
}

fn test_null_via_packer() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 1 })
	p.pack_null()
	got := p.bytes()
	assert got.len == 1 && got[0] == 0xf6
}

fn test_undefined_via_packer() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 1 })
	p.pack_undefined()
	got := p.bytes()
	assert got.len == 1 && got[0] == 0xf7
}

fn test_simple_values() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 2 })
	p.pack_simple(16) or { panic(err) }
	got := p.bytes()
	assert got.len == 1 && got[0] == 0xf0

	p.reset()
	p.pack_simple(255) or { panic(err) }
	extended := p.bytes()
	assert matches_wire(extended, '\xf8\xff'), 'got ${extended.hex()}, want f8ff'
}

const appendix_reserved_simple_wire = borrow_wire_bytes('\xf8\x18')

// RFC 8949 §3.3: encoder MUST NOT issue two-byte sequences starting
// with 0xf8 and continuing with a byte < 0x20. We refuse to emit such a
// value, and the decoder rejects them on input.
fn test_simple_values_rfc8949_strictness() {
	// Encoding side: pack_simple(24..31) returns an error.
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: appendix_reserved_simple_wire.len })
	if _ := p.pack_simple(24) {
		assert false, 'expected pack_simple(24) to fail'
	}
	if _ := p.pack_simple(31) {
		assert false, 'expected pack_simple(31) to fail'
	}
	// Decoder side: f818 (simple(24) two-byte form) is malformed.
	cbor.decode[cbor.Value](appendix_reserved_simple_wire, cbor.DecodeOpts{}) or {
		assert err.msg().contains('1-byte form'), 'unexpected: ${err.msg()}'
		return
	}
	assert false, 'expected decoder to reject simple(24) two-byte form'
}

// ---------------------------------------------------------------------
// Byte and text strings
// ---------------------------------------------------------------------

const appendix_empty_bytes = []u8{}

fn test_empty_byte_string() {
	got := cbor.encode[[]u8](appendix_empty_bytes, cbor.EncodeOpts{ initial_cap: 1 }) or { panic(err) }
	assert got.len == 1 && got[0] == 0x40
}

const appendix_byte_string_4_data = [u8(0x44), 0x01, 0x02, 0x03, 0x04]!
const appendix_byte_string_4_value_data = [u8(0x01), 0x02, 0x03, 0x04]!

// These tests only read the views of static byte arrays.
const appendix_byte_string_4_wire = unsafe { (&appendix_byte_string_4_data[0]).vbytes(appendix_byte_string_4_data.len) }
const appendix_byte_string_4_value = unsafe { (&appendix_byte_string_4_value_data[0]).vbytes(appendix_byte_string_4_value_data.len) }

fn test_byte_string_4() {
	got := cbor.encode[[]u8](appendix_byte_string_4_value, cbor.EncodeOpts{ initial_cap: appendix_byte_string_4_wire.len }) or { panic(err) }
	assert got == appendix_byte_string_4_wire
}

fn test_empty_text_string() {
	got := cbor.encode[string]('', cbor.EncodeOpts{ initial_cap: 1 }) or { panic(err) }
	assert got.len == 1 && got[0] == 0x60
}

const appendix_text_a_data = [u8(0x61), 0x61]!
const appendix_text_ietf_data = [u8(0x64), 0x49, 0x45, 0x54, 0x46]!
const appendix_text_escaped_data = [u8(0x62), 0x22, 0x5c]!
const appendix_text_utf8_2byte_data = [u8(0x62), 0xc3, 0xbc]!
const appendix_text_utf8_3byte_data = [u8(0x63), 0xe6, 0xb0, 0xb4]!
const appendix_text_utf8_4byte_data = [u8(0x64), 0xf0, 0x90, 0x85, 0x91]!

// These tests only read the views of static byte arrays.
const appendix_text_a_wire = unsafe { (&appendix_text_a_data[0]).vbytes(appendix_text_a_data.len) }
const appendix_text_ietf_wire = unsafe { (&appendix_text_ietf_data[0]).vbytes(appendix_text_ietf_data.len) }
const appendix_text_escaped_wire = unsafe { (&appendix_text_escaped_data[0]).vbytes(appendix_text_escaped_data.len) }
const appendix_text_utf8_2byte_wire = unsafe { (&appendix_text_utf8_2byte_data[0]).vbytes(appendix_text_utf8_2byte_data.len) }
const appendix_text_utf8_3byte_wire = unsafe { (&appendix_text_utf8_3byte_data[0]).vbytes(appendix_text_utf8_3byte_data.len) }
const appendix_text_utf8_4byte_wire = unsafe { (&appendix_text_utf8_4byte_data[0]).vbytes(appendix_text_utf8_4byte_data.len) }

fn test_text_a() {
	got := cbor.encode[string]('a', cbor.EncodeOpts{ initial_cap: appendix_text_a_wire.len }) or { panic(err) }
	assert got == appendix_text_a_wire
}

fn test_text_ietf() {
	got := cbor.encode[string]('IETF', cbor.EncodeOpts{ initial_cap: appendix_text_ietf_wire.len }) or { panic(err) }
	assert got == appendix_text_ietf_wire
}

fn test_text_escaped() {
	got := cbor.encode[string]('"\\', cbor.EncodeOpts{ initial_cap: appendix_text_escaped_wire.len }) or { panic(err) }
	assert got == appendix_text_escaped_wire
}

fn test_text_utf8_2byte() {
	got := cbor.encode[string]('ü', cbor.EncodeOpts{ initial_cap: appendix_text_utf8_2byte_wire.len }) or { panic(err) }
	assert got == appendix_text_utf8_2byte_wire
}

fn test_text_utf8_3byte() {
	got := cbor.encode[string]('水', cbor.EncodeOpts{ initial_cap: appendix_text_utf8_3byte_wire.len }) or { panic(err) }
	assert got == appendix_text_utf8_3byte_wire
}

fn test_text_utf8_4byte() {
	got := cbor.encode[string]('𐅑', cbor.EncodeOpts{ initial_cap: appendix_text_utf8_4byte_wire.len }) or { panic(err) }
	assert got == appendix_text_utf8_4byte_wire
}

// ---------------------------------------------------------------------
// Arrays
// ---------------------------------------------------------------------

const appendix_empty_ints = []int{}

fn test_empty_array() {
	got := cbor.encode[[]int](appendix_empty_ints, cbor.EncodeOpts{ initial_cap: 1 }) or { panic(err) }
	assert got.len == 1 && got[0] == 0x80
}

const appendix_array_3_wire = borrow_wire_bytes('\x83\x01\x02\x03')
const appendix_array_3_values = [1, 2, 3]

fn test_array_3() {
	got := cbor.encode[[]int](appendix_array_3_values, cbor.EncodeOpts{ initial_cap: appendix_array_3_wire.len }) or { panic(err) }
	assert got == appendix_array_3_wire
}

const appendix_nested_array_wire = [u8(0x83), 0x01, 0x82, 0x02, 0x03, 0x82, 0x04, 0x05]

const appendix_nested_array_value = cbor.Value(cbor.Array{
	elements: [
		cbor.Value(cbor.new_uint(1)),
		cbor.Value(cbor.Array{
			elements: [cbor.Value(cbor.new_uint(2)), cbor.Value(cbor.new_uint(3))]
		}),
		cbor.Value(cbor.Array{
			elements: [cbor.Value(cbor.new_uint(4)), cbor.Value(cbor.new_uint(5))]
		}),
	]
})

fn test_array_nested_via_value() {
	got := cbor.encode_value(appendix_nested_array_value, cbor.EncodeOpts{ initial_cap: appendix_nested_array_wire.len })!
	assert got == appendix_nested_array_wire
}

const appendix_array_25_wire = [u8(0x98), 0x19, 0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08,
	0x09, 0x0a, 0x0b, 0x0c, 0x0d, 0x0e, 0x0f, 0x10, 0x11, 0x12, 0x13, 0x14, 0x15, 0x16, 0x17, 0x18,
	0x18, 0x18, 0x19]

const appendix_array_25_elements = []u64{len: 25, init: u64(index + 1)}

fn test_array_25_items() {
	got := cbor.encode[[]u64](appendix_array_25_elements, cbor.EncodeOpts{ initial_cap: appendix_array_25_wire.len }) or { panic(err) }
	assert got == appendix_array_25_wire
}

// ---------------------------------------------------------------------
// Maps
// ---------------------------------------------------------------------

const appendix_empty_string_int_map = map[string]int{}

fn test_empty_map() {
	got := cbor.encode[map[string]int](appendix_empty_string_int_map, cbor.EncodeOpts{ initial_cap: 1 }) or { panic(err) }
	assert got.len == 1 && got[0] == 0xa0
}

fn test_int_key_map_via_packer() {
	expected := '\xa2\x01\x02\x03\x04'
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: expected.len })
	p.pack_map_header(2)
	p.pack_int(1)
	p.pack_int(2)
	p.pack_int(3)
	p.pack_int(4)
	got := p.bytes()
	assert matches_wire(got, expected), 'got ${got.hex()}, want ${expected.bytes().hex()}'
}

const appendix_map_with_array_value = cbor.Value(cbor.Map{
	pairs: [
		cbor.MapPair{
			key:   cbor.Value(cbor.Text{
				value: 'a'
			})
			value: cbor.Value(cbor.new_uint(1))
		},
		cbor.MapPair{
			key:   cbor.Value(cbor.Text{
				value: 'b'
			})
			value: cbor.Value(cbor.Array{
				elements: [cbor.Value(cbor.new_uint(2)), cbor.Value(cbor.new_uint(3))]
			})
		},
	]
})

fn test_string_key_map_with_array_value() {
	expected := '\xa2\x61\x61\x01\x61\x62\x82\x02\x03'
	got := cbor.encode_value(appendix_map_with_array_value, cbor.EncodeOpts{ initial_cap: expected.len })!
	assert matches_wire(got, expected), 'got ${got.hex()}, want ${expected.bytes().hex()}'
}

const appendix_array_with_map_value = cbor.Value(cbor.Array{
	elements: [
		cbor.Value(cbor.Text{
			value: 'a'
		}),
		cbor.Value(cbor.Map{
			pairs: [
				cbor.MapPair{
					key:   cbor.Value(cbor.Text{
						value: 'b'
					})
					value: cbor.Value(cbor.Text{
						value: 'c'
					})
				},
			]
		}),
	]
})

fn test_array_with_map_inside() {
	expected := '\x82\x61\x61\xa1\x61\x62\x61\x63'
	got := cbor.encode_value(appendix_array_with_map_value, cbor.EncodeOpts{ initial_cap: expected.len })!
	assert matches_wire(got, expected), 'got ${got.hex()}, want ${expected.bytes().hex()}'
}

// ---------------------------------------------------------------------
// Tags
// ---------------------------------------------------------------------

const appendix_tag_date_time_data = [u8(0xc0), 0x74, `2`, `0`, `1`, `3`, `-`, `0`, `3`, `-`, `2`,
	`1`, `T`, `2`, `0`, `:`, `0`, `4`, `:`, `0`, `0`, `Z`]!
const appendix_tag_epoch_int_data = [u8(0xc1), 0x1a, 0x51, 0x4b, 0x67, 0xb0]!
const appendix_tag_epoch_float_data = [u8(0xc1), 0xfb, 0x41, 0xd4, 0x52, 0xd9, 0xec, 0x20, 0x00,
	0x00]!
const appendix_tag_uri_data = [u8(0xd8), 0x20, 0x76, `h`, `t`, `t`, `p`, `:`, `/`, `/`, `w`, `w`,
	`w`, `.`, `e`, `x`, `a`, `m`, `p`, `l`, `e`, `.`, `c`, `o`, `m`]!
const appendix_tag_unsigned_bignum_data = [u8(0xc2), 0x49, 0x01, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x00, 0x00, 0x00]!
const appendix_unsigned_bignum_magnitude_data = [u8(0x01), 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x00, 0x00]!

// These tests only read the views of static byte arrays.
const appendix_tag_date_time_wire = unsafe { (&appendix_tag_date_time_data[0]).vbytes(appendix_tag_date_time_data.len) }
const appendix_tag_epoch_int_wire = unsafe { (&appendix_tag_epoch_int_data[0]).vbytes(appendix_tag_epoch_int_data.len) }
const appendix_tag_epoch_float_wire = unsafe { (&appendix_tag_epoch_float_data[0]).vbytes(appendix_tag_epoch_float_data.len) }
const appendix_tag_uri_wire = unsafe { (&appendix_tag_uri_data[0]).vbytes(appendix_tag_uri_data.len) }
const appendix_tag_unsigned_bignum_wire = unsafe { (&appendix_tag_unsigned_bignum_data[0]).vbytes(appendix_tag_unsigned_bignum_data.len) }
const appendix_unsigned_bignum_magnitude = unsafe { (&appendix_unsigned_bignum_magnitude_data[0]).vbytes(appendix_unsigned_bignum_magnitude_data.len) }

fn test_tag_date_time() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: appendix_tag_date_time_wire.len })
	p.pack_tag(0)
	p.pack_text('2013-03-21T20:04:00Z')
	assert p.bytes() == appendix_tag_date_time_wire
}

fn test_tag_epoch_int() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: appendix_tag_epoch_int_wire.len })
	p.pack_tag(1)
	p.pack_int(1363896240)
	assert p.bytes() == appendix_tag_epoch_int_wire
}

fn test_tag_epoch_float() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: appendix_tag_epoch_float_wire.len })
	p.pack_tag(1)
	p.pack_float64(1363896240.5)
	assert p.bytes() == appendix_tag_epoch_float_wire
}

fn test_tag_uri() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: appendix_tag_uri_wire.len })
	p.pack_tag(32)
	p.pack_text('http://www.example.com')
	assert p.bytes() == appendix_tag_uri_wire
}

fn test_tag_unsigned_bignum() {
	// Tag 2 + 9-byte big-endian magnitude for 18446744073709551616 = 2^64.
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: appendix_tag_unsigned_bignum_wire.len })
	p.pack_tag(2)
	p.pack_bytes(appendix_unsigned_bignum_magnitude)
	assert p.bytes() == appendix_tag_unsigned_bignum_wire
}

// ---------------------------------------------------------------------
// Indefinite-length items
// ---------------------------------------------------------------------

const appendix_indefinite_byte_string_data = [u8(0x5f), 0x42, 0x01, 0x02, 0x43, 0x03, 0x04, 0x05,
	0xff]!
const appendix_indefinite_byte_string_value_data = [u8(0x01), 0x02, 0x03, 0x04, 0x05]!

// These tests only read the views of static byte arrays.
const appendix_indefinite_byte_string_wire = unsafe { (&appendix_indefinite_byte_string_data[0]).vbytes(appendix_indefinite_byte_string_data.len) }
const appendix_indefinite_byte_string_value = unsafe { (&appendix_indefinite_byte_string_value_data[0]).vbytes(appendix_indefinite_byte_string_value_data.len) }

const appendix_indefinite_byte_chunks = [
	appendix_indefinite_byte_string_value[..2],
	appendix_indefinite_byte_string_value[2..],
]!

fn test_indefinite_byte_string() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: appendix_indefinite_byte_string_wire.len })
	p.pack_bytes_indef()!
	for chunk in appendix_indefinite_byte_chunks {
		p.pack_bytes(chunk)
	}
	p.pack_break()!
	assert p.bytes() == appendix_indefinite_byte_string_wire
}

const appendix_indefinite_text_string_wire = [u8(0x7f), 0x65, 0x73, 0x74, 0x72, 0x65, 0x61, 0x64,
	0x6d, 0x69, 0x6e, 0x67, 0xff]

fn test_indefinite_text_string() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: appendix_indefinite_text_string_wire.len })
	p.pack_text_indef()!
	p.pack_text('strea')
	p.pack_text('ming')
	p.pack_break()!
	assert p.bytes() == appendix_indefinite_text_string_wire
}

const appendix_indefinite_array_data = [u8(0x9f), 0xff]!
const appendix_indefinite_array_with_definite_inside_data = [u8(0x9f), 0x01, 0x82, 0x02, 0x03,
	0x9f, 0x04, 0x05, 0xff, 0xff]!
const appendix_indefinite_map_data = [u8(0xbf), 0x61, 0x61, 0x01, 0x61, 0x62, 0x9f, 0x02, 0x03,
	0xff, 0xff]!

// These tests only read the views of static byte arrays.
const appendix_indefinite_array_wire = unsafe { (&appendix_indefinite_array_data[0]).vbytes(appendix_indefinite_array_data.len) }
const appendix_indefinite_array_with_definite_inside_wire = unsafe { (&appendix_indefinite_array_with_definite_inside_data[0]).vbytes(appendix_indefinite_array_with_definite_inside_data.len) }
const appendix_indefinite_map_wire = unsafe { (&appendix_indefinite_map_data[0]).vbytes(appendix_indefinite_map_data.len) }

fn test_indefinite_array() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: appendix_indefinite_array_wire.len })
	p.pack_array_indef()!
	p.pack_break()!
	assert p.bytes() == appendix_indefinite_array_wire
}

fn test_indefinite_array_with_definite_inside() {
	// [_ 1, [2, 3], [_ 4, 5]]
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: appendix_indefinite_array_with_definite_inside_wire.len })
	p.pack_array_indef()!
	p.pack_int(1)
	p.pack_array_header(2)
	p.pack_int(2)
	p.pack_int(3)
	p.pack_array_indef()!
	p.pack_int(4)
	p.pack_int(5)
	p.pack_break()!
	p.pack_break()!
	assert p.bytes() == appendix_indefinite_array_with_definite_inside_wire
}

fn test_indefinite_map() {
	// {_ "a": 1, "b": [_ 2, 3]}
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: appendix_indefinite_map_wire.len })
	p.pack_map_indef()!
	p.pack_text('a')
	p.pack_int(1)
	p.pack_text('b')
	p.pack_array_indef()!
	p.pack_int(2)
	p.pack_int(3)
	p.pack_break()!
	p.pack_break()!
	assert p.bytes() == appendix_indefinite_map_wire
}

// ---------------------------------------------------------------------
// Decode side: every Appendix A vector decodes to the right value
// ---------------------------------------------------------------------

struct UintCase {
	data []u8
	val  u64
}

struct IntCase {
	data []u8
	val  i64
}

const appendix_decode_unsigned_cases = [
	UintCase{
		data: borrow_wire_bytes('\x00')
		val:  0
	},
	UintCase{
		data: borrow_wire_bytes('\x17')
		val:  23
	},
	UintCase{
		data: borrow_wire_bytes('\x18\x18')
		val:  24
	},
	UintCase{
		data: borrow_wire_bytes('\x18\x64')
		val:  100
	},
	UintCase{
		data: borrow_wire_bytes('\x19\x03\xe8')
		val:  1000
	},
	UintCase{
		data: borrow_wire_bytes('\x1a\x00\x0f\x42\x40')
		val:  1_000_000
	},
	UintCase{
		data: borrow_wire_bytes('\x1b\x00\x00\x00\xe8\xd4\xa5\x10\x00')
		val:  1_000_000_000_000
	},
	UintCase{
		data: borrow_wire_bytes('\x1b\xff\xff\xff\xff\xff\xff\xff\xff')
		val:  u64(0xffffffffffffffff)
	},
]!

fn test_decode_unsigned() {
	for pair in appendix_decode_unsigned_cases {
		v := cbor.decode[u64](pair.data, cbor.DecodeOpts{}) or {
			panic('decode ${pair.data.hex()}: ${err}')
		}
		assert v == pair.val, 'decoded ${pair.data.hex()}: got ${v}, want ${pair.val}'
	}
}

const appendix_decode_negative_cases = [
	IntCase{
		data: borrow_wire_bytes('\x20')
		val:  -1
	},
	IntCase{
		data: borrow_wire_bytes('\x29')
		val:  -10
	},
	IntCase{
		data: borrow_wire_bytes('\x38\x63')
		val:  -100
	},
	IntCase{
		data: borrow_wire_bytes('\x39\x03\xe7')
		val:  -1000
	},
	IntCase{
		data: borrow_wire_bytes('\x3b\x7f\xff\xff\xff\xff\xff\xff\xff')
		val:  i64(-9_223_372_036_854_775_808)
	},
]!

fn test_decode_negative() {
	for pair in appendix_decode_negative_cases {
		v := cbor.decode[i64](pair.data, cbor.DecodeOpts{}) or {
			panic('decode ${pair.data.hex()}: ${err}')
		}
		assert v == pair.val, 'decoded ${pair.data.hex()}: got ${v}, want ${pair.val}'
	}
}

const appendix_half_one_wire = borrow_wire_bytes('\xf9\x3c\x00')
const appendix_half_1_5_wire = borrow_wire_bytes('\xf9\x3e\x00')
const appendix_half_max_wire = borrow_wire_bytes('\xf9\x7b\xff')
const appendix_half_subnormal_wire = borrow_wire_bytes('\xf9\x00\x01')
const appendix_single_100000_wire = borrow_wire_bytes('\xfa\x47\xc3\x50\x00')
const appendix_double_1_1_wire = borrow_wire_bytes('\xfb\x3f\xf1\x99\x99\x99\x99\x99\x9a')
const appendix_half_inf_wire = borrow_wire_bytes('\xf9\x7c\x00')
const appendix_half_negative_inf_wire = borrow_wire_bytes('\xf9\xfc\x00')
const appendix_half_nan_wire = borrow_wire_bytes('\xf9\x7e\x00')
const appendix_wide_inf_wires = [borrow_wire_bytes('\xfa\x7f\x80\x00\x00'),
	borrow_wire_bytes('\xfb\x7f\xf0\x00\x00\x00\x00\x00\x00')]!
const appendix_wide_negative_inf_wires = [borrow_wire_bytes('\xfa\xff\x80\x00\x00'),
	borrow_wire_bytes('\xfb\xff\xf0\x00\x00\x00\x00\x00\x00')]!
const appendix_wide_nan_wires = [borrow_wire_bytes('\xfa\x7f\xc0\x00\x00'),
	borrow_wire_bytes('\xfb\x7f\xf8\x00\x00\x00\x00\x00\x00')]!

fn test_decode_floats() {
	// Half precision.
	v := cbor.decode[f64](appendix_half_one_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert v == 1.0
	v2 := cbor.decode[f64](appendix_half_1_5_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert v2 == 1.5
	v3 := cbor.decode[f64](appendix_half_max_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert v3 == 65504.0
	// Subnormal half.
	v4 := cbor.decode[f64](appendix_half_subnormal_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert v4 == 5.960464477539063e-08, 'subnormal half: ${v4}'
	// f32 / f64.
	v5 := cbor.decode[f64](appendix_single_100000_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert v5 == 100000.0
	v6 := cbor.decode[f64](appendix_double_1_1_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert v6 == 1.1
	// Inf / -Inf.
	v7 := cbor.decode[f64](appendix_half_inf_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert math.is_inf(v7, 1)
	v8 := cbor.decode[f64](appendix_half_negative_inf_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert math.is_inf(v8, -1)
	// NaN.
	v9 := cbor.decode[f64](appendix_half_nan_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert math.is_nan(v9)
	// Alternate non-canonical encodings (roundtrip=false but must decode).
	for wire in appendix_wide_inf_wires {
		val := cbor.decode[f64](wire, cbor.DecodeOpts{}) or { panic(err) }
		assert math.is_inf(val, 1), '${wire.hex()} → ${val}'
	}
	for wire in appendix_wide_negative_inf_wires {
		val := cbor.decode[f64](wire, cbor.DecodeOpts{}) or { panic(err) }
		assert math.is_inf(val, -1), '${wire.hex()} → ${val}'
	}
	for wire in appendix_wide_nan_wires {
		val := cbor.decode[f64](wire, cbor.DecodeOpts{}) or { panic(err) }
		assert math.is_nan(val), '${wire.hex()} → ${val}'
	}
}

const appendix_false_wire = borrow_wire_bytes('\xf4')
const appendix_true_wire = borrow_wire_bytes('\xf5')
const appendix_null_wire = borrow_wire_bytes('\xf6')
const appendix_undefined_wire = borrow_wire_bytes('\xf7')

fn test_decode_bool_null() {
	bf := cbor.decode[bool](appendix_false_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert bf == false
	bt := cbor.decode[bool](appendix_true_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert bt == true
	v := cbor.decode[cbor.Value](appendix_null_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert v.is_nil()
	u := cbor.decode[cbor.Value](appendix_undefined_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert u.is_undefined()
}

const appendix_simple_16_wire = borrow_wire_bytes('\xf0')
const appendix_simple_255_wire = borrow_wire_bytes('\xf8\xff')

fn test_decode_simple_extended() {
	// Inline form for simple(16).
	v0 := cbor.decode[cbor.Value](appendix_simple_16_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert v0 is cbor.Simple
	if v0 is cbor.Simple {
		assert v0.value == 16
	}
	// 1-byte form for simple(32) — first valid two-byte simple value.
	mut p := cbor.new_packer(cbor.EncodeOpts{})
	p.pack_simple(32) or { panic(err) }
	v32 := cbor.decode[cbor.Value](p.bytes(), cbor.DecodeOpts{}) or { panic(err) }
	assert v32 is cbor.Simple
	if v32 is cbor.Simple {
		assert v32.value == 32
	}
	// Top of the range.
	v2 := cbor.decode[cbor.Value](appendix_simple_255_wire, cbor.DecodeOpts{}) or { panic(err) }
	if v2 is cbor.Simple {
		assert v2.value == 255
	}
}

const appendix_empty_text_data = [u8(0x60)]!

// These tests only read the views of static byte arrays.
const appendix_empty_text_wire = unsafe { (&appendix_empty_text_data[0]).vbytes(appendix_empty_text_data.len) }

fn test_decode_strings() {
	a := cbor.decode[string](appendix_empty_text_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert a == ''
	b := cbor.decode[string](appendix_text_a_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert b == 'a'
	c := cbor.decode[string](appendix_text_ietf_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert c == 'IETF'
	d := cbor.decode[string](appendix_text_utf8_2byte_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert d == 'ü'
	e := cbor.decode[string](appendix_text_utf8_3byte_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert e == '水'
	f := cbor.decode[string](appendix_text_utf8_4byte_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert f == '𐅑'
}

fn test_decode_array() {
	v := cbor.decode[[]int](appendix_array_3_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert v == appendix_array_3_values
}

const appendix_map_with_array_value_data = [u8(0xa2), 0x61, 0x61, 0x01, 0x61, 0x62, 0x82, 0x02,
	0x03]!

// The decoder only reads this view of the static byte array.
const appendix_map_with_array_value_wire = unsafe { (&appendix_map_with_array_value_data[0]).vbytes(appendix_map_with_array_value_data.len) }

fn test_decode_map() {
	v := cbor.decode[map[string]int](appendix_map_with_array_value_wire, cbor.DecodeOpts{}) or {
		// This vector has b → [2,3], not int — so this decode should fail.
		assert err.msg().contains('mismatch') || err.msg().contains('overflow')
		return
	}
	_ = v
	assert false, 'expected type mismatch on map[string]int decode of array value'
}

fn test_decode_indefinite_text() {
	// "stream"+"ing"
	v := cbor.decode[string](appendix_indefinite_text_string_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert v == 'streaming'
}

const appendix_indefinite_array_25_data = [u8(0x9f), 0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07,
	0x08, 0x09, 0x0a, 0x0b, 0x0c, 0x0d, 0x0e, 0x0f, 0x10, 0x11, 0x12, 0x13, 0x14, 0x15, 0x16, 0x17,
	0x18, 0x18, 0x18, 0x19, 0xff]!

// These tests only read the views of static byte arrays.
const appendix_indefinite_array_25_wire = unsafe { (&appendix_indefinite_array_25_data[0]).vbytes(appendix_indefinite_array_25_data.len) }

const appendix_array_25_values = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18,
	19, 20, 21, 22, 23, 24, 25]

fn test_decode_indefinite_array() {
	v := cbor.decode[[]int](appendix_indefinite_array_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert v == []int{}
	v2 := cbor.decode[[]int](appendix_indefinite_array_25_wire, cbor.DecodeOpts{}) or {
		panic(err)
	}
	assert v2 == appendix_array_25_values
}

fn test_decode_indefinite_bytes() {
	v := cbor.decode[[]u8](appendix_indefinite_byte_string_wire, cbor.DecodeOpts{}) or { panic(err) }
	assert bytes_eq(v, appendix_indefinite_byte_string_value)
}

// ---------------------------------------------------------------------
// Round-trip for every roundtrip=true vector via the Value tree
// ---------------------------------------------------------------------

const roundtrip_wires = [
	borrow_wire_bytes('\x00'),
	borrow_wire_bytes('\x01'),
	borrow_wire_bytes('\x0a'),
	borrow_wire_bytes('\x17'),
	borrow_wire_bytes('\x18\x18'),
	borrow_wire_bytes('\x18\x19'),
	borrow_wire_bytes('\x18\x64'),
	borrow_wire_bytes('\x19\x03\xe8'),
	borrow_wire_bytes('\x1a\x00\x0f\x42\x40'),
	borrow_wire_bytes('\x1b\x00\x00\x00\xe8\xd4\xa5\x10\x00'),
	borrow_wire_bytes('\x1b\xff\xff\xff\xff\xff\xff\xff\xff'),
	borrow_wire_bytes('\x3b\xff\xff\xff\xff\xff\xff\xff\xff'),
	borrow_wire_bytes('\x20'),
	borrow_wire_bytes('\x29'),
	borrow_wire_bytes('\x38\x63'),
	borrow_wire_bytes('\x39\x03\xe7'),
	borrow_wire_bytes('\xf9\x00\x00'),
	borrow_wire_bytes('\xf9\x80\x00'),
	borrow_wire_bytes('\xf9\x3c\x00'),
	borrow_wire_bytes('\xfb\x3f\xf1\x99\x99\x99\x99\x99\x9a'),
	borrow_wire_bytes('\xf9\x3e\x00'),
	borrow_wire_bytes('\xf9\x7b\xff'),
	borrow_wire_bytes('\xfa\x47\xc3\x50\x00'),
	borrow_wire_bytes('\xfa\x7f\x7f\xff\xff'),
	borrow_wire_bytes('\xfb\x7e\x37\xe4\x3c\x88\x00\x75\x9c'),
	borrow_wire_bytes('\xf9\x00\x01'),
	borrow_wire_bytes('\xf9\x04\x00'),
	borrow_wire_bytes('\xf9\xc4\x00'),
	borrow_wire_bytes('\xfb\xc0\x10\x66\x66\x66\x66\x66\x66'),
	borrow_wire_bytes('\xf9\x7c\x00'),
	borrow_wire_bytes('\xf9\x7e\x00'),
	borrow_wire_bytes('\xf9\xfc\x00'),
	borrow_wire_bytes('\xf4'),
	borrow_wire_bytes('\xf5'),
	borrow_wire_bytes('\xf6'),
	borrow_wire_bytes('\xf7'),
	borrow_wire_bytes('\xf0'),
	borrow_wire_bytes('\xf8\xff'),
	borrow_wire_bytes('\x40'),
	borrow_wire_bytes('\x44\x01\x02\x03\x04'),
	borrow_wire_bytes('\x60'),
	borrow_wire_bytes('\x61\x61'),
	borrow_wire_bytes('\x64\x49\x45\x54\x46'),
	borrow_wire_bytes('\x62\x22\x5c'),
	borrow_wire_bytes('\x62\xc3\xbc'),
	borrow_wire_bytes('\x63\xe6\xb0\xb4'),
	borrow_wire_bytes('\x64\xf0\x90\x85\x91'),
	borrow_wire_bytes('\x80'),
	borrow_wire_bytes('\x83\x01\x02\x03'),
	borrow_wire_bytes('\x83\x01\x82\x02\x03\x82\x04\x05'),
	borrow_wire_bytes('\x98\x19\x01\x02\x03\x04\x05\x06\x07\x08\x09\x0a\x0b\x0c\x0d\x0e\x0f\x10\x11\x12\x13\x14\x15\x16\x17\x18\x18\x18\x19'),
	borrow_wire_bytes('\xa0'),
	borrow_wire_bytes('\xa2\x01\x02\x03\x04'),
	borrow_wire_bytes('\xa2\x61\x61\x01\x61\x62\x82\x02\x03'),
	borrow_wire_bytes('\x82\x61\x61\xa1\x61\x62\x61\x63'),
	borrow_wire_bytes('\xa5\x61\x61\x61\x41\x61\x62\x61\x42\x61\x63\x61\x43\x61\x64\x61\x44\x61\x65\x61\x45'),
]!

fn test_value_roundtrip_all_canonical_vectors() {
	for input in roundtrip_wires {
		decoded := cbor.decode[cbor.Value](input, cbor.DecodeOpts{}) or {
			panic('decode ${input.hex()}: ${err}')
		}
		got := cbor.encode_value(decoded, cbor.EncodeOpts{ initial_cap: input.len })!
		assert bytes_eq(got, input), 'roundtrip ${input.hex()}: got ${got.hex()}'
	}
}

// Tag-bearing vectors round-trip via the Value tree as well.
const tag_roundtrip_wires = [
	borrow_wire_bytes('\xc0\x74\x32\x30\x31\x33\x2d\x30\x33\x2d\x32\x31\x54\x32\x30\x3a\x30\x34\x3a\x30\x30\x5a'),
	borrow_wire_bytes('\xc1\x1a\x51\x4b\x67\xb0'),
	borrow_wire_bytes('\xc1\xfb\x41\xd4\x52\xd9\xec\x20\x00\x00'),
	borrow_wire_bytes('\xd7\x44\x01\x02\x03\x04'),
	borrow_wire_bytes('\xd8\x18\x45\x64\x49\x45\x54\x46'),
	borrow_wire_bytes('\xd8\x20\x76\x68\x74\x74\x70\x3a\x2f\x2f\x77\x77\x77\x2e\x65\x78\x61\x6d\x70\x6c\x65\x2e\x63\x6f\x6d'),
	borrow_wire_bytes('\xc2\x49\x01\x00\x00\x00\x00\x00\x00\x00\x00'),
	borrow_wire_bytes('\xc3\x49\x01\x00\x00\x00\x00\x00\x00\x00\x00'),
]!

fn test_value_roundtrip_tag_vectors() {
	for input in tag_roundtrip_wires {
		decoded := cbor.decode[cbor.Value](input, cbor.DecodeOpts{}) or {
			panic('decode ${input.hex()}: ${err}')
		}
		got := cbor.encode_value(decoded, cbor.EncodeOpts{ initial_cap: input.len })!
		assert bytes_eq(got, input), 'tag roundtrip ${input.hex()}: got ${got.hex()}'
	}
}
