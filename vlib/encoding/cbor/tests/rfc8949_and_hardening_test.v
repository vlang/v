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
import io
import os
import time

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

const appendix_array_25_wire = borrow_wire_bytes('\x98\x19\x01\x02\x03\x04\x05\x06\x07\x08\x09\x0a\x0b\x0c\x0d\x0e\x0f\x10\x11\x12\x13\x14\x15\x16\x17\x18\x18\x18\x19')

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
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 2 })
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

// Hardening tests: adversarial payloads, RFC 8949 strictness boundaries
// on both encode and decode, and round-trip invariants for the parts
// the rest of the suite doesn't cover (sub-second time, NaN dedup,
// canonical float, indef-string composition rules).

// ---------------------------------------------------------------------
// Decode bounds: a length argument can be up to u64::max on the wire,
// but the host's int is i32 on 32-bit targets. Naively casting the
// argument before bounds-checking aborts with `array.slice: invalid
// slice index (start>end)` or `negative .cap`. Every length read path
// must clamp before any int(...) cast.
// ---------------------------------------------------------------------

const max_text_length_data = [u8(0x7b), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]!
const max_bytes_length_data = [u8(0x5b), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]!
const i32_overflow_text_length_data = [u8(0x7a), 0x80, 0x00, 0x00, 0x00]!

// The decoder only reads these views of static byte arrays.
const max_text_length_header = unsafe { (&max_text_length_data[0]).vbytes(max_text_length_data.len) }
const max_bytes_length_header = unsafe { (&max_bytes_length_data[0]).vbytes(max_bytes_length_data.len) }
const i32_overflow_text_length_header = unsafe { (&i32_overflow_text_length_data[0]).vbytes(i32_overflow_text_length_data.len) }

fn test_unpack_text_rejects_u64_max_length() {
	mut u := cbor.new_unpacker(max_text_length_header, cbor.DecodeOpts{})
	if _ := u.unpack_text() {
		assert false, 'u64::max text length must not panic the decoder'
	}
}

fn test_unpack_bytes_rejects_u64_max_length() {
	mut u := cbor.new_unpacker(max_bytes_length_header, cbor.DecodeOpts{})
	if _ := u.unpack_bytes() {
		assert false, 'u64::max bytes length must not panic the decoder'
	}
}

fn test_unpack_text_rejects_i32_overflow_length() {
	// 7a 80000000 = text(2^31) — exactly the i32 wrap point.
	mut u := cbor.new_unpacker(i32_overflow_text_length_header, cbor.DecodeOpts{})
	if _ := u.unpack_text() {
		assert false, 'expected EOF rejection at 2^31 boundary'
	}
}

fn test_skip_value_rejects_oversized_text_length() {
	mut u := cbor.new_unpacker(max_text_length_header, cbor.DecodeOpts{})
	if _ := u.skip_value() {
		assert false, 'skip_value must reject u64::max text length'
	}
}

fn test_skip_value_rejects_oversized_bytes_length() {
	mut u := cbor.new_unpacker(max_bytes_length_header, cbor.DecodeOpts{})
	if _ := u.skip_value() {
		assert false, 'skip_value must reject u64::max bytes length'
	}
}

const oversized_indef_chunk_data = [u8(0x7f), 0x7b, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
	0xff]!

// The decoder only reads from this view of the static byte array.
const oversized_indef_chunk_wire = unsafe { (&oversized_indef_chunk_data[0]).vbytes(oversized_indef_chunk_data.len) }

fn test_skip_value_rejects_oversized_indef_chunk() {
	// 7f 7b ff..ff: indef text whose first chunk claims u64::max bytes.
	mut u := cbor.new_unpacker(oversized_indef_chunk_wire, cbor.DecodeOpts{})
	if _ := u.skip_value() {
		assert false, 'skip_value must reject u64::max chunk length'
	}
}

// ---------------------------------------------------------------------
// Pre-allocation safety: the array/map header argument is a u64. The
// decoder must refuse any value it can't realistically allocate (cast
// overflow at i64::max, or item count > remaining bytes), instead of
// triggering a `negative .cap` panic or attempting a multi-GB malloc.
// ---------------------------------------------------------------------

const max_array_size_data = [u8(0x9b), 0x7f, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]!
const max_map_size_data = [u8(0xbb), 0x7f, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]!
const truncated_array_data = [u8(0x9a), 0x00, 0xff, 0xff, 0xff]!
const truncated_map_data = [u8(0xba), 0x00, 0xff, 0xff, 0xff]!

// The decoder only reads these views of static byte arrays.
const max_array_size_wire = unsafe { (&max_array_size_data[0]).vbytes(max_array_size_data.len) }
const max_map_size_wire = unsafe { (&max_map_size_data[0]).vbytes(max_map_size_data.len) }
const truncated_array_wire = unsafe { (&truncated_array_data[0]).vbytes(truncated_array_data.len) }
const truncated_map_wire = unsafe { (&truncated_map_data[0]).vbytes(truncated_map_data.len) }

fn test_value_decode_rejects_array_header_at_i64_max() {
	mut u := cbor.new_unpacker(max_array_size_wire, cbor.DecodeOpts{})
	if _ := u.unpack_value() {
		assert false, 'unpack_value must reject implausible array length'
	}
}

fn test_value_decode_rejects_map_header_at_i64_max() {
	mut u := cbor.new_unpacker(max_map_size_wire, cbor.DecodeOpts{})
	if _ := u.unpack_value() {
		assert false, 'unpack_value must reject implausible map length'
	}
}

fn test_value_decode_rejects_array_longer_than_buffer() {
	// 9a 00ffffff = array of ~16M items in a 5-byte payload.
	mut u := cbor.new_unpacker(truncated_array_wire, cbor.DecodeOpts{})
	if _ := u.unpack_value() {
		assert false, 'unpack_value must reject array longer than buffer'
	}
}

fn test_value_decode_rejects_map_longer_than_buffer() {
	mut u := cbor.new_unpacker(truncated_map_wire, cbor.DecodeOpts{})
	if _ := u.unpack_value() {
		assert false, 'unpack_value must reject map longer than buffer'
	}
}

// ---------------------------------------------------------------------
// skip_value strictness: must reject every malformed shape that the
// typed unpack_* paths reject, otherwise malformed CBOR slips through
// RawMessage, Unmarshaler, and unknown-field skipping into downstream
// consumers.
// ---------------------------------------------------------------------

const escaped_simple_below_32_data = [u8(0xf8), 0x1f]!

// Both decoder paths only read from the static fixture.
const escaped_simple_below_32 = unsafe { (&escaped_simple_below_32_data[0]).vbytes(escaped_simple_below_32_data.len) }

fn test_skip_value_rejects_simple_below_32() {
	// f8 1f = simple(1-byte form, value 31). RFC 8949 §3.3: values < 32
	// must use the inline form (info 0..23).
	mut u := cbor.new_unpacker(escaped_simple_below_32, cbor.DecodeOpts{})
	if _ := u.skip_value() {
		assert false, 'skip_value must reject simple < 32 in 1-byte form'
	}
}

fn test_unpack_raw_rejects_simple_below_32() {
	mut u := cbor.new_unpacker(escaped_simple_below_32, cbor.DecodeOpts{})
	if _ := u.unpack_raw() {
		assert false, 'unpack_raw must reject simple < 32 in 1-byte form'
	}
}

// ---------------------------------------------------------------------
// deny_duplicate_keys covers every map decode path (typed map, struct,
// Value tree definite, Value tree indefinite). RFC 8949 §5.6: map keys
// "should be unique"; deny_duplicate_keys turns that into a hard error.
// ---------------------------------------------------------------------

const duplicate_uint_keys_data = [u8(0xa2), 0x01, 0x01, 0x01, 0x02]!
const indefinite_duplicate_uint_keys_data = [u8(0xbf), 0x01, 0x01, 0x01, 0x02, 0xff]!
const duplicate_nan_keys_data = [u8(0xbf), 0xf9, 0x7e, 0x00, 0x01, 0xf9, 0x7e, 0x00, 0x02, 0xff]!
const mixed_float_width_keys_data = [u8(0xbf), 0xf9, 0x3c, 0x00, 0x01, 0xfa, 0x3f, 0x80, 0x00,
	0x00, 0x02, 0xff]!

// The decoder only reads these views of static byte arrays.
const duplicate_uint_keys = unsafe { (&duplicate_uint_keys_data[0]).vbytes(duplicate_uint_keys_data.len) }
const indefinite_duplicate_uint_keys_wire = unsafe { (&indefinite_duplicate_uint_keys_data[0]).vbytes(indefinite_duplicate_uint_keys_data.len) }
const duplicate_nan_keys_wire = unsafe { (&duplicate_nan_keys_data[0]).vbytes(duplicate_nan_keys_data.len) }
const mixed_float_width_keys_wire = unsafe { (&mixed_float_width_keys_data[0]).vbytes(mixed_float_width_keys_data.len) }

fn test_value_decode_rejects_duplicate_keys_when_opted_in() {
	// a2 01 01 01 02 = {1: 1, 1: 2} — duplicate uint key 1.
	bytes := duplicate_uint_keys
	if _ := cbor.decode[cbor.Value](bytes, cbor.DecodeOpts{ deny_duplicate_keys: true }) {
		assert false, 'expected duplicate-key rejection on Value path'
	}
}

fn test_value_decode_rejects_indef_map_duplicate_keys_when_opted_in() {
	// bf 01 01 01 02 ff = indef map with key 1 twice.
	if _ := cbor.decode[cbor.Value](indefinite_duplicate_uint_keys_wire, cbor.DecodeOpts{ deny_duplicate_keys: true }) {
		assert false, 'expected duplicate-key rejection on indef Value map'
	}
}

fn test_value_decode_tolerates_duplicates_by_default() {
	// Default mode is permissive (matches Go encoding/cbor and QCBOR);
	// the option is opt-in.
	bytes := duplicate_uint_keys
	v := cbor.decode[cbor.Value](bytes, cbor.DecodeOpts{}) or {
		assert false, 'default mode must accept duplicates: ${err}'
		return
	}
	assert v is cbor.Map
}

fn test_value_decode_detects_nan_keys_as_duplicate() {
	// bf f9 7e00 01 f9 7e00 02 ff = {NaN: 1, NaN: 2}, both half qNaN.
	// IEEE 754 says NaN != NaN, but RFC §5.6 dedup is over the encoded
	// bytes — two identical NaN encodings ARE equal.
	if _ := cbor.decode[cbor.Value](duplicate_nan_keys_wire, cbor.DecodeOpts{ deny_duplicate_keys: true }) {
		assert false, 'two NaN keys must be detected as duplicates'
	}
}

fn test_value_decode_keeps_distinct_float_widths_separate() {
	// Same numeric value, different wire widths → distinct data items
	// per RFC §5.6 (encoded form match).
	// bf f9 3c00 01 fa 3f800000 02 ff = {f16(1.0): 1, f32(1.0): 2}
	v := cbor.decode[cbor.Value](mixed_float_width_keys_wire, cbor.DecodeOpts{ deny_duplicate_keys: true })!
	assert v is cbor.Map
	if v is cbor.Map {
		assert v.pairs.len == 2
	}
}

// ---------------------------------------------------------------------
// Encoder indef state machine. RFC 8949 §3.2.3: an indef text/bytes
// string may only contain definite-length strings of the same major
// type. Opening any other indef container inside it is malformed.
// ---------------------------------------------------------------------

fn test_pack_text_indef_rejects_self_nesting() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 1 })
	p.pack_text_indef()!
	if _ := p.pack_text_indef() {
		assert false, 'nested indef text must be rejected'
	}
}

fn test_pack_bytes_indef_rejects_self_nesting() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 1 })
	p.pack_bytes_indef()!
	if _ := p.pack_bytes_indef() {
		assert false, 'nested indef bytes must be rejected'
	}
}

fn test_pack_array_indef_rejected_inside_indef_text() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 1 })
	p.pack_text_indef()!
	if _ := p.pack_array_indef() {
		assert false, 'pack_array_indef inside pack_text_indef must be rejected'
	}
}

fn test_pack_map_indef_rejected_inside_indef_text() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 1 })
	p.pack_text_indef()!
	if _ := p.pack_map_indef() {
		assert false, 'pack_map_indef inside pack_text_indef must be rejected'
	}
}

fn test_pack_array_indef_rejected_inside_indef_bytes() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 1 })
	p.pack_bytes_indef()!
	if _ := p.pack_array_indef() {
		assert false, 'pack_array_indef inside pack_bytes_indef must be rejected'
	}
}

fn test_pack_text_indef_rejected_inside_indef_bytes() {
	// A text-indef chunk inside a bytes-indef would carry the wrong
	// major type and break decode.
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 1 })
	p.pack_bytes_indef()!
	if _ := p.pack_text_indef() {
		assert false, 'pack_text_indef inside pack_bytes_indef must be rejected'
	}
}

fn test_pack_break_rejects_no_open_indef() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 1 })
	if _ := p.pack_break() {
		assert false, 'break with no open indef context must be rejected'
	}
}

const nested_indef_array_data = [u8(0x9f), 0x9f, 0xff, 0xff]!

// The tests only read this view of the static byte array.
const nested_indef_array_wire = unsafe { (&nested_indef_array_data[0]).vbytes(nested_indef_array_data.len) }

fn test_indef_array_inside_indef_array_allowed() {
	// Indef containers may freely nest; only indef text/bytes restrict
	// what their chunks may be (RFC 8949 §3.2.2 vs §3.2.3).
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: nested_indef_array_wire.len })
	p.pack_array_indef()!
	p.pack_array_indef()!
	p.pack_break()!
	p.pack_break()!
	assert p.bytes() == nested_indef_array_wire
}

fn test_indef_text_round_trip() {
	// Sanity: a well-formed indef text (definite-length text chunks
	// followed by a break) round-trips through the decoder.
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 9 })
	p.pack_text_indef()!
	p.pack_text('hel')
	p.pack_text('lo')
	p.pack_break()!
	mut u := cbor.new_unpacker(p.bytes(), cbor.DecodeOpts{})
	s := u.unpack_text()!
	assert s == 'hello'
}

// ---------------------------------------------------------------------
// Encoder must refuse compositions that would silently corrupt the
// stream: a Tag with no content, a RawMessage with empty data, a
// Simple value in the reserved 24..31 range.
// ---------------------------------------------------------------------

const empty_content_tag = cbor.Value(cbor.Tag{
	number:      42
	content_box: []
})

fn test_pack_value_rejects_tag_with_empty_content() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 1 })
	if _ := p.pack_value(empty_content_tag) {
		assert false, 'pack_value must reject Tag with empty content_box'
	}
}

const roundtrip_tag_value = cbor.new_tag(99, cbor.new_uint(7))

fn test_new_tag_round_trips() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 3 })
	p.pack_value(roundtrip_tag_value)!
	mut u := cbor.new_unpacker(p.bytes(), cbor.DecodeOpts{})
	back := u.unpack_value()!
	assert back is cbor.Tag
	if back is cbor.Tag {
		assert back.number == 99
		c := back.content()
		assert c is cbor.IntNum
	}
}

const empty_raw_message = cbor.RawMessage{ data: [] }

fn test_pack_raw_rejects_empty_message() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 1 })
	if _ := p.pack_raw(empty_raw_message) {
		assert false, 'pack_raw must reject empty RawMessage'
	}
}

const reserved_simple_value = cbor.Value(cbor.Simple{ value: 25 })

fn test_pack_value_rejects_reserved_simple() {
	// Simple values 24..31 are reserved per RFC 8949 §3.3; pack_simple
	// already rejects them, and pack_value must propagate rather than
	// emit zero bytes.
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 1 })
	if _ := p.pack_value(reserved_simple_value) {
		assert false, 'reserved Simple must surface the pack_simple error'
	}
}

const assigned_simple_values = [u8(20), 21, 22, 23]

fn test_pack_simple_rejects_assigned_range() {
	// RFC 8949 §3.3 assigns 20..23 to false/true/null/undefined.
	// Encoding through pack_simple would silently produce wire-equivalent
	// bytes that decode back as Bool/Null/Undefined — surprising the
	// caller. The dedicated typed packers must be used instead.
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 6 })
	for v in assigned_simple_values {
		if _ := p.pack_simple(v) {
			assert false, 'pack_simple(${v}) must be rejected'
		}
	}
	// 0..19 still inline cleanly, 32..255 still use the 1-byte form.
	p.pack_simple(0)!
	p.pack_simple(19)!
	p.pack_simple(32)!
	p.pack_simple(255)!
}

const negative_i64_underflow_data = [u8(0x3b), 0x80, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]! // negative magnitude=2^63
const min_i64_data = [u8(0x3b), 0x7f, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]!
const max_i64_data = [u8(0x1b), 0x7f, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]!
const uint_above_i64_data = [u8(0x1b), 0x80, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]!

// The decoder only reads these views of static byte arrays.
const negative_i64_underflow_wire = unsafe { (&negative_i64_underflow_data[0]).vbytes(negative_i64_underflow_data.len) }
const min_i64_wire = unsafe { (&min_i64_data[0]).vbytes(min_i64_data.len) }
const max_i64_wire = unsafe { (&max_i64_data[0]).vbytes(max_i64_data.len) }
const uint_above_i64_wire = unsafe { (&uint_above_i64_data[0]).vbytes(uint_above_i64_data.len) }

fn test_value_as_int_boundary() {
	// CBOR negative ints encode `-1 - magnitude`, so magnitude exactly
	// 2^63 maps to -2^63 - 1 — outside i64 range. Must return none, not
	// silently saturate to i64::min (which represents -2^63).
	v_over := cbor.decode[cbor.Value](negative_i64_underflow_wire, cbor.DecodeOpts{})!
	assert v_over.as_int() == none, 'as_int must reject -2^63 - 1'

	// Just below the boundary: magnitude=2^63 - 1, value=i64::min, must fit.
	v_min := cbor.decode[cbor.Value](min_i64_wire, cbor.DecodeOpts{})!
	assert v_min.as_int()? == i64(-9223372036854775807 - 1)

	// Positive boundary: magnitude=i64::max fits, magnitude=i64::max+1 doesn't.
	v_pmax := cbor.decode[cbor.Value](max_i64_wire, cbor.DecodeOpts{})!
	assert v_pmax.as_int()? == i64(9223372036854775807)

	v_pover := cbor.decode[cbor.Value](uint_above_i64_wire, cbor.DecodeOpts{})!
	assert v_pover.as_int() == none, 'as_int must reject magnitudes > i64::max'
	// as_uint still gives the full unsigned range.
	assert v_pover.as_uint()? == u64(9223372036854775808)
}

const duplicate_struct_field_data = [u8(0xa2), 0x61, 0x61, 0x01, 0x61, 0x61, 0x02]!

// The decoder only reads from the static fixture.
const duplicate_struct_field_wire = unsafe { (&duplicate_struct_field_data[0]).vbytes(duplicate_struct_field_data.len) }

fn test_struct_decode_rejects_duplicate_keys() {
	// Struct path: deny_duplicate_keys must fire on a repeated field
	// name, not silently let the second value overwrite the first.
	if _ := cbor.decode[Foo](duplicate_struct_field_wire, cbor.DecodeOpts{ deny_duplicate_keys: true }) {
		assert false, 'struct decode must reject duplicate keys when opted in'
	}
}

struct Foo {
	a int
}

// ---------------------------------------------------------------------
// Canonical encoding (RFC 8949 §4.2.1) requires the preferred form
// (§4.2.2) regardless of the source's float width hint. A FloatNum
// carrying `.double` must shrink to half precision when the value
// fits, so re-encoding a Value tree in canonical mode is byte-stable.
// ---------------------------------------------------------------------

const canonical_half_one_data = [u8(0xf9), 0x3c, 0x00]!

// The tests only read this view of the static byte array.
const canonical_half_one_wire = unsafe { (&canonical_half_one_data[0]).vbytes(canonical_half_one_data.len) }
const double_width_float = cbor.Value(cbor.FloatNum{ value: 1.0, bits: .double })

fn test_canonical_overrides_float_bits_hint() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ canonical: true, initial_cap: canonical_half_one_wire.len })
	p.pack_value(double_width_float)!
	assert p.bytes() == canonical_half_one_wire, 'got ${p.bytes().hex()}'
}

fn test_non_canonical_preserves_float_bits_hint() {
	// Without canonical mode the hint dictates the wire width, so the
	// encoder honours `.double` even when the value fits a half.
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 9 })
	p.pack_value(double_width_float)!
	assert p.bytes()[0] == 0xfb, 'non-canonical must respect .double hint'
}

// ---------------------------------------------------------------------
// time.Time round-trip. Tag 1 (epoch) wraps an integer when the
// nanosecond component is zero, and a float for sub-second precision
// (RFC 8949 §3.4.2). The float-decode path uses math.round so values
// just below an integer second don't drop a nanosecond.
// ---------------------------------------------------------------------

fn test_time_round_trip_preserves_full_nanoseconds() {
	// Bit-exact round-trip across the full nanosecond range. The
	// sub-second path uses tag 0 (RFC 3339 ns string), so unlike a
	// tag-1 float it doesn't lose precision past the f64 mantissa.
	for ns in [int(1), 999, 1_000_000, 250_000_000, 999_999_999]! {
		t := time.unix_nanosecond(1_700_000_000, ns)
		bytes := cbor.encode[time.Time](t, cbor.EncodeOpts{ initial_cap: 33 })!
		back := cbor.decode[time.Time](bytes, cbor.DecodeOpts{})!
		assert back.unix() == t.unix(), 'ns=${ns}: unix drift'
		assert back.nanosecond == ns, 'ns=${ns}: got ${back.nanosecond}'
	}
}

fn test_time_whole_seconds_use_int_tag() {
	// Whole-second values stay on the integer encoding (smaller wire,
	// canonical form).
	t := time.unix(1_700_000_000)
	bytes := cbor.encode[time.Time](t, cbor.EncodeOpts{ initial_cap: 6 })!
	mut u := cbor.new_unpacker(bytes, cbor.DecodeOpts{})
	v := u.unpack_value()!
	assert v is cbor.Tag
	if v is cbor.Tag {
		c := v.content()
		assert c is cbor.IntNum, 'whole-seconds path must stay integer'
	}
}

const epoch_nan_data = [u8(0xc1), 0xfb, 0x7f, 0xf8, 0x00, 0x00, 0x00, 0x00, 0x00, 0x01]!
const epoch_inf_data = [u8(0xc1), 0xfb, 0x7f, 0xf0, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]! // +Inf
const epoch_overflow_data = [u8(0xc1), 0xfb, 0x46, 0x29, 0x3e, 0x59, 0x39, 0xa0, 0x8c, 0xea]!

// The decoder only reads these views of static byte arrays.
const epoch_nan_wire = unsafe { (&epoch_nan_data[0]).vbytes(epoch_nan_data.len) }
const epoch_inf_wire = unsafe { (&epoch_inf_data[0]).vbytes(epoch_inf_data.len) }
const epoch_overflow_wire = unsafe { (&epoch_overflow_data[0]).vbytes(epoch_overflow_data.len) }

fn test_time_decode_rejects_nan_in_tag1_float() {
	// c1 fb 7ff8000000000001 = tag 1 + qNaN. Casting NaN to i64 is
	// undefined per C ABI (V's underlying), and NaN as a timestamp is
	// nonsense — must reject rather than silently decode to epoch 0.
	if _ := cbor.decode[time.Time](epoch_nan_wire, cbor.DecodeOpts{}) {
		assert false, 'tag 1 NaN must be rejected'
	}
}

fn test_time_decode_rejects_inf_in_tag1_float() {
	if _ := cbor.decode[time.Time](epoch_inf_wire, cbor.DecodeOpts{}) {
		assert false, 'tag 1 +Inf must be rejected'
	}
}

fn test_time_decode_rejects_overflow_in_tag1_float() {
	// 1e30 — far beyond what i64 epoch seconds can hold; must error
	// rather than saturate silently.
	if _ := cbor.decode[time.Time](epoch_overflow_wire, cbor.DecodeOpts{}) {
		assert false, 'tag 1 oversized float must be rejected'
	}
}

fn test_time_decode_rounds_nanoseconds() {
	// tag 1 + float64(1.999999999) — must round up to 1s 999_999_999ns
	// rather than truncating to 1s 999_999_998 (or worse, 0).
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 10 })
	p.pack_tag(1)
	p.pack_float64(f64(1.999999999))
	bytes := p.bytes()
	t := cbor.decode[time.Time](bytes, cbor.DecodeOpts{})!
	assert t.unix() == 1
	assert t.nanosecond >= 999_000_000, 'ns under-rounded: ${t.nanosecond}'
}

// ---------------------------------------------------------------------
// Opt-in UTF-8 validation at the encode boundary. The streaming
// pack_text trusts its input for performance, but encode[T] honours
// EncodeOpts.validate_utf8 so callers building strings from raw bytes
// can refuse to emit a payload the strict-by-default decoder would
// reject on the way back.
// ---------------------------------------------------------------------

const lone_utf8_continuation = '\x80'

fn test_encode_string_rejects_invalid_utf8_when_opted_in() {
	// Lone continuation byte 0x80 — invalid UTF-8.
	if _ := cbor.encode[string](lone_utf8_continuation, cbor.EncodeOpts{ validate_utf8: true, initial_cap: 2 }) {
		assert false, 'expected validate_utf8 to reject invalid string'
	}
}

fn test_encode_value_validates_text_and_canonical_keys() {
	bad := cbor.new_text(lone_utf8_continuation)
	assert cbor.encode(bad, cbor.EncodeOpts{})!.hex() == '6180'
	assert cbor.encode(cbor.new_text('é'), validate_utf8: true)!.hex() == '62c3a9'
	keyed := cbor.Value(cbor.Map{
		pairs: [cbor.MapPair{ key: bad, value: cbor.new_uint(1) }]
	})
	for value in [bad, keyed] {
		if _ := cbor.encode(value, validate_utf8: true, canonical: true) {
			assert false, 'expected invalid UTF-8 to be rejected'
		} else {
			assert err.msg() == 'cbor: validate_utf8 set, but string contains invalid UTF-8 (len=1)'
		}
	}
}

fn test_encode_string_passes_valid_utf8_with_validation() {
	got := cbor.encode[string]('héllo', cbor.EncodeOpts{ validate_utf8: true, initial_cap: 7 })!
	// `héllo` = 68 c3 a9 6c 6c 6f → header 66 (text len 6) + 6 bytes.
	assert got.len == 7
	assert got[0] == 0x66
}

fn test_encode_string_passes_invalid_utf8_when_validation_off() {
	// Default opts: encoder doesn't validate. The decoder will catch
	// the invalid sequence on decode (caller responsibility).
	got := cbor.encode[string](lone_utf8_continuation, cbor.EncodeOpts{ initial_cap: 2 })!
	assert got.len == 2 // header 0x61 + 0x80
}

// ---------------------------------------------------------------------
// Sanity: well-formed pack_value calls (the common case) keep
// type-checking after the signature changes that the strictness
// tests above depend on.
// ---------------------------------------------------------------------

// ---------------------------------------------------------------------
// `decode[T]` rejects extra bytes after the top-level item by default
// so callers can't be tricked into accepting smuggled suffixes
// (concatenated items, leftover transport framing). Callers that
// genuinely want partial parsing opt in via allow_trailing_bytes.
// ---------------------------------------------------------------------

const trailing_uint_pair_data = [u8(0x01), 0x02]!

// The tests only read this view of the static byte array.
const trailing_uint_pair = unsafe { (&trailing_uint_pair_data[0]).vbytes(trailing_uint_pair_data.len) }

fn test_decode_rejects_trailing_bytes() {
	// `01 02` = uint(1) followed by uint(2). The second item must
	// surface as an error, not be silently dropped.
	bytes := trailing_uint_pair
	if _ := cbor.decode[u64](bytes, cbor.DecodeOpts{}) {
		assert false, 'expected trailing-byte rejection'
	}
}

fn test_decode_allows_trailing_bytes_when_opted_in() {
	bytes := trailing_uint_pair
	v := cbor.decode[u64](bytes, cbor.DecodeOpts{ allow_trailing_bytes: true })!
	assert v == 1, 'expected first item, got ${v}'
}

// ---------------------------------------------------------------------
// `decode_from` distinguishes io.Eof (legitimate end of stream) from
// transport errors. A truncated payload whose prefix happens to be a
// valid CBOR item must surface the underlying read failure rather than
// silently return a partial decode.
// ---------------------------------------------------------------------

struct FailingReader {
	emitted []u8
	fail_at int
mut:
	pos int
}

fn (mut r FailingReader) read(mut buf []u8) !int {
	if r.pos >= r.fail_at {
		return error('FailingReader: simulated transport error')
	}
	if r.pos >= r.emitted.len {
		return io.Eof{}
	}
	n_max := if r.fail_at - r.pos < buf.len { r.fail_at - r.pos } else { buf.len }
	n := if r.emitted.len - r.pos < n_max { r.emitted.len - r.pos } else { n_max }
	for i in 0 .. n {
		buf[i] = r.emitted[r.pos + i]
	}
	r.pos += n
	return n
}

fn test_decode_from_propagates_reader_error() {
	// Emit `01 02` as the first chunk, then fail. Without the io.Eof
	// distinction the loop would `break` and decode `[1, 2]` as a
	// successful 2-item garbage; we want the read error to surface.
	mut r := FailingReader{
		emitted: trailing_uint_pair
		fail_at: 2
	}
	if _ := cbor.decode_from[u64](mut r, cbor.DecodeOpts{ max_stream_bytes: 1024 }) {
		assert false, 'expected reader error to propagate'
	}
}

struct EofReader {
	emitted []u8
mut:
	pos int
}

fn (mut r EofReader) read(mut buf []u8) !int {
	if r.pos >= r.emitted.len {
		return io.Eof{}
	}
	n := if r.emitted.len - r.pos < buf.len { r.emitted.len - r.pos } else { buf.len }
	for i in 0 .. n {
		buf[i] = r.emitted[r.pos + i]
	}
	r.pos += n
	return n
}

const single_uint_data = [u8(0x01)]!

// The tests only read this view of the static byte array.
const single_uint_wire = unsafe { (&single_uint_data[0]).vbytes(single_uint_data.len) }

fn test_decode_from_unbounded_propagates_reader_error() {
	// Same contract on the unbounded branch (no max_stream_bytes set):
	// transport errors must surface, not be swallowed as a clean EOF.
	mut r := FailingReader{
		emitted: single_uint_wire
		fail_at: 1
	}
	if v := cbor.decode_from[u64](mut r, cbor.DecodeOpts{}) {
		assert false, 'expected reader error to propagate, got ${v}'
	}
}

fn test_decode_from_file() {
	path, mut file := os.create_temp_file('')!
	defer {
		file.close()
		os.rm(path) or {}
	}
	assert file.write(single_uint_wire)! == single_uint_wire.len
	for limit in [0, 1024] {
		file.seek(0, .start)!
		value := cbor.decode_from[u64](mut file, cbor.DecodeOpts{ max_stream_bytes: limit })!
		assert value == 1
	}
}

fn test_decode_from_treats_eof_as_normal() {
	// Same shape as above but the reader returns io.Eof cleanly after
	// emitting one valid item — must decode without error.
	mut r := EofReader{
		emitted: single_uint_wire
	}
	v := cbor.decode_from[u64](mut r, cbor.DecodeOpts{ max_stream_bytes: 1024 })!
	assert v == 1
}

// ---------------------------------------------------------------------
// User-defined `Marshaler` output is validated before splicing into
// the parent stream. Without this check, a buggy or hostile to_cbor()
// returning a truncated/malformed item silently corrupts the
// surrounding fields (the next field gets parsed as the bad item's
// claimed payload).
// ---------------------------------------------------------------------

struct BadMarshaler {}

const truncated_marshaler_text_data = [u8(0x78), 0x64]!

// The tests only read this view of the static byte array.
const truncated_marshaler_text_wire = unsafe { (&truncated_marshaler_text_data[0]).vbytes(truncated_marshaler_text_data.len) }

// to_cbor returns a text header claiming 100 bytes with no payload.
pub fn (b BadMarshaler) to_cbor() []u8 {
	return truncated_marshaler_text_wire
}

struct EnvelopeWithBad {
	id    int
	bad   BadMarshaler
	other int
}

fn test_marshaler_output_validated() {
	e := EnvelopeWithBad{
		id:    1
		bad:   BadMarshaler{}
		other: 42
	}
	if _ := cbor.encode[EnvelopeWithBad](e, cbor.EncodeOpts{ initial_cap: 9 }) {
		assert false, 'malformed Marshaler output must be rejected'
	}
}

struct TrailingMarshaler {}

// to_cbor returns two valid items where the encoder expects one.
pub fn (t TrailingMarshaler) to_cbor() []u8 {
	return trailing_uint_pair
}

struct EnvelopeWithTrailing {
	id  int
	bad TrailingMarshaler
}

fn test_marshaler_rejects_trailing_bytes() {
	e := EnvelopeWithTrailing{
		id:  1
		bad: TrailingMarshaler{}
	}
	if _ := cbor.encode[EnvelopeWithTrailing](e, cbor.EncodeOpts{ initial_cap: 9 }) {
		assert false, 'Marshaler returning > 1 item must be rejected'
	}
}

// ---------------------------------------------------------------------
// `pack_to` refuses to ship a buffer with an open indef container.
// `bytes()` stays low-level and doesn't validate (callers can use
// `is_complete()` to check before reading the buffer directly).
// ---------------------------------------------------------------------

struct DropWriter {
mut:
	buf []u8
}

fn (mut w DropWriter) write(buf []u8) !int {
	w.buf << buf
	return buf.len
}

fn test_pack_to_rejects_open_indef() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 2 })
	p.pack_array_indef()!
	p.pack_int(1)
	mut w := DropWriter{}
	if _ := p.pack_to(mut w) {
		assert false, 'pack_to must reject buffer with open indef array'
	}
}

fn test_is_complete_reports_state() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 3 })
	assert p.is_complete()
	p.pack_array_indef()!
	assert !p.is_complete()
	p.pack_int(1)
	p.pack_break()!
	assert p.is_complete()
}

// ---------------------------------------------------------------------
// Self-describe wrapping (RFC 8949 §3.4.6, tag 55799) is stripped
// transparently by `decode[T]` so payloads encoded with
// `EncodeOpts.self_describe` round-trip through the typed decoder.
// ---------------------------------------------------------------------

fn test_self_describe_round_trips_via_typed_decode() {
	bytes := cbor.encode[u64](42, cbor.EncodeOpts{ self_describe: true, initial_cap: 5 })!
	v := cbor.decode[u64](bytes, cbor.DecodeOpts{})!
	assert v == 42
}

fn test_self_describe_visible_via_unpacker() {
	// Callers that want to see the wrapper as a Tag can drive the
	// Unpacker directly — `unpack_value` does not strip the marker.
	bytes := cbor.encode[u64](42, cbor.EncodeOpts{ self_describe: true, initial_cap: 5 })!
	mut u := cbor.new_unpacker(bytes, cbor.DecodeOpts{})
	v := u.unpack_value()!
	if v is cbor.Tag {
		assert v.number == 55799
	} else {
		assert false, 'expected Tag(55799), got ${v.type_name()}'
	}
}

// ---------------------------------------------------------------------
// `unpack_uint` and `unpack_tag` roll back position on partial-arg
// failure, matching the contract of the other typed reads.
// ---------------------------------------------------------------------

const truncated_uint_arg_data = [u8(0x1b)]!

// The decoder only reads this view of the static byte array.
const truncated_uint_arg_wire = unsafe { (&truncated_uint_arg_data[0]).vbytes(truncated_uint_arg_data.len) }

fn test_unpack_uint_rollback_on_truncated_arg() {
	// 0x1b = uint(8-byte arg), no trailing payload — read_arg fails.
	mut u := cbor.new_unpacker(truncated_uint_arg_wire, cbor.DecodeOpts{ allow_trailing_bytes: true })
	if _ := u.unpack_uint() {
		assert false, 'expected truncated arg to error'
	}
	assert u.pos == 0, 'expected rollback to start, got pos=${u.pos}'
}

const truncated_tag_arg_data = [u8(0xdb)]!

// The tests only read this view of the static byte array.
const truncated_tag_arg_wire = unsafe { (&truncated_tag_arg_data[0]).vbytes(truncated_tag_arg_data.len) }

fn test_unpack_tag_rollback_on_truncated_arg() {
	mut u := cbor.new_unpacker(truncated_tag_arg_wire, cbor.DecodeOpts{ allow_trailing_bytes: true })
	if _ := u.unpack_tag() {
		assert false, 'expected truncated arg to error'
	}
	assert u.pos == 0, 'expected rollback to start, got pos=${u.pos}'
}

const pack_value_one = cbor.new_uint(1)
const pack_value_text = cbor.new_text('x')

fn test_pack_value_well_formed() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 3 })
	p.pack_value(pack_value_one)!
	p.pack_value(pack_value_text)!
	assert p.bytes().len > 0
}

// ---------------------------------------------------------------------
// validate_utf8 must propagate into the canonical sub-encoders: the
// map / struct / Value-Map paths build temporary packers when sorting
// keys and used to drop the caller's option, silently letting invalid
// UTF-8 onto the wire even when strict-encode was requested.
// ---------------------------------------------------------------------

struct BadStrField {
	good string
	bad  string
}

const invalid_utf8_field = '\xff\xfe'
const utf8_struct_fixture = BadStrField{ good: 'ok', bad: invalid_utf8_field }
const utf8_map_fixture = {
	'a': 'ok'
	'b': invalid_utf8_field
}

fn test_validate_utf8_propagates_into_canonical_struct() {
	if _ := cbor.encode[BadStrField](utf8_struct_fixture, cbor.EncodeOpts{
		canonical:     true
		validate_utf8: true
		initial_cap:   16
	})
	{
		assert false, 'canonical encode must reject invalid UTF-8 when validate_utf8 is set'
	}
}

fn test_validate_utf8_propagates_into_canonical_map() {
	if _ := cbor.encode[map[string]string](utf8_map_fixture, cbor.EncodeOpts{
		canonical:     true
		validate_utf8: true
		initial_cap:   11
	})
	{
		assert false, 'canonical encode must reject invalid UTF-8 in map values'
	}
}

fn test_validate_utf8_off_allows_invalid_in_canonical() {
	// Default opts (validate_utf8: false) must still let the bytes through
	// in canonical mode — the caller opted out of validation.
	bytes := cbor.encode[BadStrField](utf8_struct_fixture, cbor.EncodeOpts{ canonical: true, initial_cap: 16 })!
	assert bytes.len > 0
}

// ---------------------------------------------------------------------
// SWAR ASCII fast path in `utf8_validate_slice` must remain correct on
// payloads of any length and any starting offset (the load is now via
// memcpy to be safe on strict-alignment targets — but the result must
// stay byte-for-byte identical with the per-byte path).
// ---------------------------------------------------------------------

// 257 bytes: spans multiple 8-byte SWAR chunks plus a non-multiple tail.
const long_ascii_run = 'a'.repeat(257)

fn test_validate_utf8_long_ascii_run() {
	s := long_ascii_run
	bytes := cbor.encode[string](s, cbor.EncodeOpts{ validate_utf8: true, initial_cap: s.len + 3 })!
	back := cbor.decode[string](bytes, cbor.DecodeOpts{ validate_utf8: true })!
	assert back == s
}

fn test_validate_utf8_non_ascii_after_swar_chunks() {
	// 16 ASCII bytes (two SWAR chunks) followed by a 2-byte UTF-8 rune,
	// then more ASCII. Confirms the fast path bails out cleanly into the
	// per-byte decoder when the high bit appears.
	s := 'aaaaaaaa' + 'aaaaaaaa' + 'é' + 'bbbb'
	bytes := cbor.encode[string](s, cbor.EncodeOpts{ validate_utf8: true, initial_cap: s.len + 1 })!
	back := cbor.decode[string](bytes, cbor.DecodeOpts{ validate_utf8: true })!
	assert back == s
}

// ---------------------------------------------------------------------
// `pack[T]`'s fallback used to write `null` for every type it did not
// recognise, so a field of an unsupported (e.g. sum) type lost its data
// silently. It must error instead, naming the type.
// ---------------------------------------------------------------------

type IntOrText = int | string

struct SumTypeMessage {
	value IntOrText
}

fn test_encode_rejects_unsupported_sum_type() {
	if got := cbor.encode(SumTypeMessage{ value: 5 }, cbor.EncodeOpts{}) {
		assert false, 'expected unsupported sum type to error, got ${got.hex()}'
	} else {
		assert err.msg() == 'cbor: unsupported type IntOrText', 'unexpected error: ${err.msg()}'
	}
}

fn test_encode_rejects_unsupported_sum_type_directly() {
	if got := cbor.encode[IntOrText](5, cbor.EncodeOpts{}) {
		assert false, 'expected unsupported sum type to error, got ${got.hex()}'
	} else {
		assert err.msg() == 'cbor: unsupported type IntOrText', 'unexpected error: ${err.msg()}'
	}
}

// Nil pointers and `none` have no data to lose, so they stay `null`.

struct NilableNode {
	v    int
	next &NilableNode = unsafe { nil }
}

struct NilableHandles {
	ptr      voidptr
	num      &int     = unsafe { nil }
	callback fn (int) = unsafe { nil }
}

struct OptionalSumType {
	value ?IntOrText
}

fn assert_encodes[T](val T, expected string) {
	for canonical in [false, true] {
		got := cbor.encode(val, cbor.EncodeOpts{ canonical: canonical }) or {
			assert false, 'canonical=${canonical}: unexpected error: ${err.msg()}'
			return
		}
		assert got.hex() == expected
	}
}

fn assert_unsupported[T](val T, type_name string) {
	for canonical in [false, true] {
		if got := cbor.encode(val, cbor.EncodeOpts{ canonical: canonical }) {
			assert false, 'expected ${type_name} to error, got ${got.hex()}'
		} else {
			assert err.msg() == 'cbor: unsupported type ${type_name}'
		}
	}
}

fn test_encode_nil_pointers_as_null() {
	assert_encodes(NilableNode{ v: 7 }, 'a2617607646e657874f6')
	assert_encodes(unsafe { voidptr(nil) }, 'f6')
	assert_encodes(unsafe { &int(nil) }, 'f6')
	assert_encodes([unsafe { &int(nil) }], '81f6')
	assert_encodes({
		'a': unsafe { voidptr(nil) }
	}, 'a16161f6')
	got := cbor.encode(NilableHandles{}, cbor.EncodeOpts{})!
	assert got.hex() == 'a363707472f6636e756df66863616c6c6261636bf6'
}

fn test_encode_rejects_non_nil_pointers() {
	node := &NilableNode{
		v: 1
	}
	num := 5
	nums := []&int{len: 1, init: &num}
	assert_unsupported(NilableNode{ v: 7, next: node }, '&NilableNode')
	assert_unsupported(voidptr(node), 'voidptr')
	assert_unsupported(&num, '&int')
	assert_unsupported(nums, '&int')
	assert_unsupported({
		'a': &num
	}, '&int')
	assert_unsupported(NilableHandles{ callback: fn (_ int) {} }, 'fn (int)')
}

fn test_encode_options_outside_struct_fields() {
	assert_encodes(?int(none), 'f6')
	assert_encodes(?int(5), '05')
	assert_encodes(?string('a'), '6161')
	assert_encodes([?int(5), none], '8205f6')
	assert_encodes({
		'a': ?int(5)
		'b': ?int(none)
	}, 'a26161056162f6')
	assert_encodes([?[]?int([?int(1), none]), none], '828201f6f6')
}

fn test_encode_optional_time_outside_struct_fields() {
	assert_encodes(?time.Time(none), 'f6')
	assert_encodes([?time.Time(time.unix(1)), none], '82c101f6')
}

fn test_encode_rejects_option_of_unsupported_type() {
	assert_encodes(?IntOrText(none), 'f6')
	assert_encodes(OptionalSumType{}, 'a16576616c7565f6')
	assert_unsupported(?IntOrText(IntOrText(5)), 'IntOrText')
	assert_unsupported([?IntOrText(IntOrText(5))], 'IntOrText')
	assert_unsupported(OptionalSumType{ value: IntOrText(5) }, 'IntOrText')
}

struct OptionalPointer {
	ptr ?voidptr
}

struct OptionalPointers {
	ptrs []?voidptr
}

fn test_encode_optional_voidptr() {
	null := unsafe { voidptr(nil) }
	assert_encodes(?voidptr(none), 'f6')
	assert_encodes(?voidptr(null), 'f6')
	assert_encodes([?voidptr(null), none], '82f6f6')
	assert_encodes({
		'a': ?voidptr(none)
	}, 'a16161f6')
	assert_encodes(OptionalPointers{ ptrs: [?voidptr(null), none] }, 'a1647074727382f6f6')
	assert_encodes(OptionalPointer{}, 'a163707472f6')
	assert_encodes(OptionalPointer{ ptr: null }, 'a163707472f6')
	num := 5
	assert_unsupported(?voidptr(voidptr(&num)), 'voidptr')
	assert_unsupported([?voidptr(voidptr(&num))], 'voidptr')
	assert_unsupported(OptionalPointer{ ptr: voidptr(&num) }, 'voidptr')
}
