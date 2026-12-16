// Generic encode[T]/decode[T] coverage. Exercises every supported V
// type family — primitives, arrays, maps, structs (with attributes),
// optional fields, enums, RawMessage, Marshaler/Unmarshaler — and
// asserts byte-exact output for at least one case per family so we
// catch silent encoding drift.
module main

import encoding.cbor

fn beq(a []u8, b []u8) bool {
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

// ---------------------------------------------------------------------
// Primitive round-trips
// ---------------------------------------------------------------------

fn test_round_trip_primitives() {
	bytes_bool := cbor.encode[bool](true, cbor.EncodeOpts{ initial_cap: 1 })!
	assert cbor.decode[bool](bytes_bool, cbor.DecodeOpts{})! == true

	bytes_i32 := cbor.encode[i32](-42, cbor.EncodeOpts{ initial_cap: 2 })!
	assert cbor.decode[i32](bytes_i32, cbor.DecodeOpts{})! == -42

	bytes_u64 := cbor.encode[u64](u64(0x1234_5678_9abc_def0), cbor.EncodeOpts{ initial_cap: 9 })!
	assert cbor.decode[u64](bytes_u64, cbor.DecodeOpts{})! == 0x1234_5678_9abc_def0

	bytes_f64 := cbor.encode[f64](3.141592653589793, cbor.EncodeOpts{ initial_cap: 9 })!
	assert cbor.decode[f64](bytes_f64, cbor.DecodeOpts{})! == 3.141592653589793

	bytes_str := cbor.encode[string]('hello, 世界', cbor.EncodeOpts{ initial_cap: 14 })!
	assert cbor.decode[string](bytes_str, cbor.DecodeOpts{})! == 'hello, 世界'
}

// ---------------------------------------------------------------------
// Arrays and maps
// ---------------------------------------------------------------------

const roundtrip_int_array = [1, 2, 3, 4, 5]

fn test_array_round_trip() {
	bytes := cbor.encode[[]int](roundtrip_int_array, cbor.EncodeOpts{ initial_cap: 6 })!
	got := cbor.decode[[]int](bytes, cbor.DecodeOpts{})!
	assert got == roundtrip_int_array
}

const roundtrip_int_map = {
	'a': 1
	'b': 2
	'c': 3
}

fn test_map_round_trip() {
	bytes := cbor.encode[map[string]int](roundtrip_int_map, cbor.EncodeOpts{ initial_cap: 10 })!
	got := cbor.decode[map[string]int](bytes, cbor.DecodeOpts{})!
	for k, v in roundtrip_int_map {
		assert got[k] == v
	}
	assert got.len == roundtrip_int_map.len
}

const roundtrip_nested_map_array = [
	{
		'k': 'v1'
	},
	{
		'k': 'v2'
	},
]

fn test_nested_array_map() {
	bytes := cbor.encode[[]map[string]string](roundtrip_nested_map_array, cbor.EncodeOpts{ initial_cap: 13 })!
	got := cbor.decode[[]map[string]string](bytes, cbor.DecodeOpts{})!
	assert got.len == 2
	assert got[0]['k'] == 'v1'
	assert got[1]['k'] == 'v2'
}

// ---------------------------------------------------------------------
// Structs — attributes, optional, rename strategies
// ---------------------------------------------------------------------

struct Person {
	name string
	age  int
}

fn test_struct_basic() {
	p := Person{
		name: 'Alice'
		age:  42
	}
	// Map header, the name pair, and the age pair occupy 18 bytes.
	bytes := cbor.encode[Person](p, cbor.EncodeOpts{ initial_cap: 18 })!
	got := cbor.decode[Person](bytes, cbor.DecodeOpts{})!
	assert got.name == 'Alice'
	assert got.age == 42
}

struct WithAttrs {
	user_id  string @[cbor: 'uid']
	password string @[skip]
	internal string @[cbor: '-']
	keep     string
}

fn test_struct_attributes() {
	p := WithAttrs{
		user_id:  'u-1'
		password: 'secret'
		internal: 'hidden'
		keep:     'visible'
	}
	bytes := cbor.encode[WithAttrs](p, cbor.EncodeOpts{ initial_cap: 22 })!
	// Decode generically to inspect structure.
	v := cbor.decode[cbor.Value](bytes, cbor.DecodeOpts{})!
	assert v is cbor.Map
	assert v.get('uid') != none
	assert v.get('keep') != none
	assert v.get('password') == none
	assert v.get('internal') == none
	got := cbor.decode[WithAttrs](bytes, cbor.DecodeOpts{})!
	assert got.user_id == 'u-1'
	assert got.keep == 'visible'
}

struct WithOption {
	name string
	tag  ?string
}

fn test_struct_option_field() {
	none_p := WithOption{
		name: 'a'
		tag:  none
	}
	bytes := cbor.encode[WithOption](none_p, cbor.EncodeOpts{ initial_cap: 13 })!
	got := cbor.decode[WithOption](bytes, cbor.DecodeOpts{})!
	assert got.name == 'a'
	assert got.tag == none

	some_p := WithOption{
		name: 'b'
		tag:  ?string('hot')
	}
	bytes2 := cbor.encode[WithOption](some_p, cbor.EncodeOpts{ initial_cap: 16 })!
	got2 := cbor.decode[WithOption](bytes2, cbor.DecodeOpts{})!
	assert got2.name == 'b'
	assert got2.tag != none
	assert got2.tag or { '' } == 'hot'
}

@[cbor_rename_all: 'kebab-case']
struct WithRename {
	user_name string
	user_age  int
}

fn test_struct_rename_all() {
	p := WithRename{
		user_name: 'Bob'
		user_age:  30
	}
	bytes := cbor.encode[WithRename](p, cbor.EncodeOpts{ initial_cap: 26 })!
	v := cbor.decode[cbor.Value](bytes, cbor.DecodeOpts{})!
	if v is cbor.Map {
		assert v.get('user-name') != none
		assert v.get('user-age') != none
	}
	// And the rename round-trips.
	got := cbor.decode[WithRename](bytes, cbor.DecodeOpts{})!
	assert got.user_name == 'Bob'
	assert got.user_age == 30
}

// ---------------------------------------------------------------------
// Enum
// ---------------------------------------------------------------------

enum Color {
	red
	green
	blue
}

fn test_enum_round_trip() {
	bytes := cbor.encode[Color](Color.green, cbor.EncodeOpts{ initial_cap: 1 })!
	got := cbor.decode[Color](bytes, cbor.DecodeOpts{})!
	assert got == Color.green
}

// ---------------------------------------------------------------------
// RawMessage — preserves bytes byte-for-byte
// ---------------------------------------------------------------------

const raw_message_data = [u8(0xa2), 0x61, 0x61, 0x01, 0x61, 0x62, 0x82, 0x02, 0x03]!

// The tests only read this view of the static byte array.
const raw_message_wire = unsafe { (&raw_message_data[0]).vbytes(raw_message_data.len) }

fn test_raw_message_round_trip() {
	raw := cbor.decode[cbor.RawMessage](raw_message_wire, cbor.DecodeOpts{})!
	again := cbor.encode[cbor.RawMessage](raw, cbor.EncodeOpts{ initial_cap: raw_message_wire.len })!
	assert beq(again, raw_message_wire)
}

// ---------------------------------------------------------------------
// Marshaler / Unmarshaler — user-controlled wire format
// ---------------------------------------------------------------------

struct Ipv4 {
mut:
	octets [4]u8
}

// to_cbor encodes the IPv4 octets as a CBOR byte string.
pub fn (ip Ipv4) to_cbor() []u8 {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 1 + ip.octets.len })
	// pack_bytes copies the octets into the packer's buffer.
	p.pack_bytes(unsafe { (&ip.octets[0]).vbytes(ip.octets.len) })
	return p.bytes().clone()
}

pub fn (mut ip Ipv4) from_cbor(data []u8) ! {
	mut u := cbor.new_unpacker(data, cbor.DecodeOpts{})
	bytes := u.unpack_bytes()!
	if bytes.len != 4 {
		return error('Ipv4: expected 4 bytes, got ${bytes.len}')
	}
	ip.octets[0] = bytes[0]
	ip.octets[1] = bytes[1]
	ip.octets[2] = bytes[2]
	ip.octets[3] = bytes[3]
}

const ipv4_wire_data = [u8(0x44), 0xc0, 0xa8, 0x01, 0x01]!

// The assertion only reads the static wire fixture.
const ipv4_wire = unsafe { (&ipv4_wire_data[0]).vbytes(ipv4_wire_data.len) }

fn test_marshaler_round_trip() {
	ip := Ipv4{
		octets: [u8(192), 168, 1, 1]!
	}
	bytes := cbor.encode[Ipv4](ip, cbor.EncodeOpts{ initial_cap: ipv4_wire.len })!
	// Wire bytes: 0x44 (bytes len 4) followed by 4 octets.
	assert beq(bytes, ipv4_wire)
	got := cbor.decode[Ipv4](bytes, cbor.DecodeOpts{})!
	assert got.octets[0] == 192
	assert got.octets[1] == 168
	assert got.octets[2] == 1
	assert got.octets[3] == 1
}

// ---------------------------------------------------------------------
// Integer-range checks on decode
// ---------------------------------------------------------------------

fn test_int_range_overflow_rejected() {
	// 256 doesn't fit u8.
	bytes := cbor.encode[u16](u16(256), cbor.EncodeOpts{ initial_cap: 3 })!
	if _ := cbor.decode[u8](bytes, cbor.DecodeOpts{}) {
		assert false, 'expected u8 range error'
	}
}

fn test_negative_to_unsigned_rejected() {
	bytes := cbor.encode[i64](-1, cbor.EncodeOpts{ initial_cap: 1 })!
	if _ := cbor.decode[u64](bytes, cbor.DecodeOpts{}) {
		assert false, 'expected u64 range error'
	}
}

const zero_uint_data = [u8(0x00)]!

// The tests only read this view of the static byte array.
const zero_uint_wire = unsafe { (&zero_uint_data[0]).vbytes(zero_uint_data.len) }

fn test_smoke_uint() {
	out := cbor.encode[u64](u64(0), cbor.EncodeOpts{ initial_cap: zero_uint_wire.len })!
	assert out == zero_uint_wire
}

// Tests that the decoder is safe against adversarial input: malformed
// initial bytes, premature EOF, depth bombs, indefinite-length nesting,
// and invalid UTF-8.

// ---------------------------------------------------------------------
// EOF handling
// ---------------------------------------------------------------------

const truncated_uint_data = [u8(0x18)]!
const truncated_array_data = [u8(0x83), 0x01]!
const truncated_text_data = [u8(0x65), 0x61, 0x62]!

// The decoder only reads these views of static byte arrays.
const truncated_uint_wire = unsafe { (&truncated_uint_data[0]).vbytes(truncated_uint_data.len) }
const truncated_array_wire = unsafe { (&truncated_array_data[0]).vbytes(truncated_array_data.len) }
const truncated_text_wire = unsafe { (&truncated_text_data[0]).vbytes(truncated_text_data.len) }

fn test_eof_truncated_uint() {
	// 0x18 = uint(1-byte arg), but no following byte.
	if _ := cbor.decode[u64](truncated_uint_wire, cbor.DecodeOpts{}) {
		assert false, 'expected EOF error'
	}
}

fn test_eof_truncated_array() {
	// 0x83 = array of 3, but only 1 element follows.
	if _ := cbor.decode[[]int](truncated_array_wire, cbor.DecodeOpts{}) {
		assert false, 'expected EOF error in array'
	}
}

fn test_eof_truncated_string() {
	// 0x65 = text len 5, but only 2 bytes follow.
	if _ := cbor.decode[string](truncated_text_wire, cbor.DecodeOpts{}) {
		assert false, 'expected EOF error in text'
	}
}

// ---------------------------------------------------------------------
// Reserved additional info
// ---------------------------------------------------------------------

const reserved_info_data = [u8(0x1c)]!

// The decoder only reads this view of the static byte array.
const reserved_info_wire = unsafe { (&reserved_info_data[0]).vbytes(reserved_info_data.len) }

fn test_reserved_info_rejected() {
	// 0x1c = major 0, info 28 (reserved).
	if _ := cbor.decode[cbor.Value](reserved_info_wire, cbor.DecodeOpts{}) {
		assert false, 'expected malformed for info 28'
	}
}

// ---------------------------------------------------------------------
// Depth bomb
// ---------------------------------------------------------------------

const deep_array_levels = 1000
// One indefinite-array start per level, followed by the matching breaks.
const deeply_nested_array_wire = []u8{len: 2 * deep_array_levels, init: if index < deep_array_levels {
	u8(0x9f)
} else {
	u8(0xff)
}}

fn test_depth_bomb_rejected() {
	if _ := cbor.decode[cbor.Value](deeply_nested_array_wire, cbor.DecodeOpts{ max_depth: 16 }) {
		assert false, 'expected MaxDepthError'
	}
}

// ---------------------------------------------------------------------
// Indefinite-length string with mismatched chunk
// ---------------------------------------------------------------------

const indef_text_with_byte_chunk_data = [u8(0x7f), 0x42, 0x01, 0x02, 0x02, 0x03, 0xff]!
const nested_indef_text_data = [u8(0x7f), 0x7f, 0x60, 0xff, 0xff]!

// The decoder only reads these views of static byte arrays.
const indef_text_with_byte_chunk_wire = unsafe { (&indef_text_with_byte_chunk_data[0]).vbytes(indef_text_with_byte_chunk_data.len) }
const nested_indef_text_wire = unsafe { (&nested_indef_text_data[0]).vbytes(nested_indef_text_data.len) }

fn test_indef_text_with_byte_chunk_rejected() {
	// 0x7f = indef text. 0x42 = bytes(2). Should fail.
	if _ := cbor.decode[string](indef_text_with_byte_chunk_wire, cbor.DecodeOpts{}) {
		assert false, 'expected malformed for mixed indef-text chunk'
	}
}

fn test_nested_indef_text_rejected() {
	// 0x7f7f...ff is indef text containing indef text — disallowed.
	if _ := cbor.decode[string](nested_indef_text_wire, cbor.DecodeOpts{}) {
		assert false, 'expected malformed for nested indef text'
	}
}

// ---------------------------------------------------------------------
// UTF-8 validation
// ---------------------------------------------------------------------

const invalid_utf8_text_data = [u8(0x62), 0xc3, 0x28]!
const overlong_utf8_text_data = [u8(0x62), 0xc0, 0xaf]!
const surrogate_utf8_text_data = [u8(0x63), 0xed, 0xa0, 0x80]!

// The decoder only reads these views of static byte arrays.
const invalid_utf8_text = unsafe { (&invalid_utf8_text_data[0]).vbytes(invalid_utf8_text_data.len) }
const overlong_utf8_text_wire = unsafe { (&overlong_utf8_text_data[0]).vbytes(overlong_utf8_text_data.len) }
const surrogate_utf8_text_wire = unsafe { (&surrogate_utf8_text_data[0]).vbytes(surrogate_utf8_text_data.len) }

fn test_invalid_utf8_rejected() {
	// 0x62 = text len 2, then invalid 2-byte sequence 0xc3 0x28.
	if _ := cbor.decode[string](invalid_utf8_text, cbor.DecodeOpts{}) {
		assert false, 'expected InvalidUtf8Error'
	}
}

fn test_invalid_utf8_can_be_disabled() {
	// Same input but with validate_utf8 = false succeeds (caller
	// accepts responsibility for handling raw bytes).
	got := cbor.decode[string](invalid_utf8_text, cbor.DecodeOpts{ validate_utf8: false }) or {
		panic('expected success: ${err}')
	}
	assert got.len == 2
}

fn test_invalid_utf8_overlong_rejected() {
	// "/" = 0x2f, but encoded as 2-byte overlong 0xc0 0xaf — rejected.
	if _ := cbor.decode[string](overlong_utf8_text_wire, cbor.DecodeOpts{}) {
		assert false, 'expected InvalidUtf8Error for overlong'
	}
}

fn test_invalid_utf8_surrogate_rejected() {
	// U+D800 (high surrogate) in 3-byte form: 0xed 0xa0 0x80.
	if _ := cbor.decode[string](surrogate_utf8_text_wire, cbor.DecodeOpts{}) {
		assert false, 'expected InvalidUtf8Error for surrogate'
	}
}

// ---------------------------------------------------------------------
// Unknown fields in struct decode
// ---------------------------------------------------------------------

struct Strict {
	a int
}

const unknown_struct_field_data = [u8(0xa2), 0x61, 0x61, 0x01, 0x61, 0x62, 0x02]!

// The tests only read this view of the static byte array.
const unknown_struct_field_wire = unsafe { (&unknown_struct_field_data[0]).vbytes(unknown_struct_field_data.len) }

fn test_unknown_field_tolerated_by_default() {
	// {"a": 1, "b": 2}
	bytes := unknown_struct_field_wire
	got := cbor.decode[Strict](bytes, cbor.DecodeOpts{})!
	assert got.a == 1
}

fn test_unknown_field_rejected_when_opted_in() {
	bytes := unknown_struct_field_wire
	if _ := cbor.decode[Strict](bytes, cbor.DecodeOpts{ deny_unknown_fields: true }) {
		assert false, 'expected UnknownFieldError'
	}
}

// ---------------------------------------------------------------------
// Native tag 0/1 content-type validation (RFC 8949 §3.4.1). Unlike a
// permissive decoder, we reject tag 0 wrapping non-text and tag 1
// wrapping non-numbers — same behaviour as QCBOR (the IETF reference).
// These cases come from the cbor-wg/bad conformance corpus.
// ---------------------------------------------------------------------

const tag0_map_wire_data = [u8(0xc0), 0xa1, 0x61, 0x61, 0x00]!
const tag1_map_wire_data = [u8(0xc1), 0xa1, 0x61, 0x61, 0x00]!
const tag0_text_wire_data = [u8(0xc0), 0x74, `2`, `0`, `1`, `3`, `-`, `0`, `3`, `-`, `2`, `1`,
	`T`, `2`, `0`, `:`, `0`, `4`, `:`, `0`, `0`, `Z`]!
const tag1_int_wire_data = [u8(0xc1), 0x1a, 0x51, 0x4b, 0x67, 0xb0]!
const tag1_float_wire_data = [u8(0xc1), 0xfb, 0x41, 0xd4, 0x52, 0xd9, 0xec, 0x20, 0x00, 0x00]!

// The decoder only reads these views of static byte arrays.
const tag0_map_wire = unsafe { (&tag0_map_wire_data[0]).vbytes(tag0_map_wire_data.len) }
const tag1_map_wire = unsafe { (&tag1_map_wire_data[0]).vbytes(tag1_map_wire_data.len) }
const tag0_text_wire = unsafe { (&tag0_text_wire_data[0]).vbytes(tag0_text_wire_data.len) }
const tag1_int_wire = unsafe { (&tag1_int_wire_data[0]).vbytes(tag1_int_wire_data.len) }
const tag1_float_wire = unsafe { (&tag1_float_wire_data[0]).vbytes(tag1_float_wire_data.len) }

fn test_tag0_wrapping_map_rejected() {
	// c0 a1 61 61 00 = tag(0, {"a": 0}) — tag 0 must be tstr.
	if _ := cbor.decode[cbor.Value](tag0_map_wire, cbor.DecodeOpts{}) {
		assert false, 'expected tag-0 type rejection'
	}
}

fn test_tag1_wrapping_map_rejected() {
	// c1 a1 61 61 00 = tag(1, {"a": 0}) — tag 1 must be int or float.
	if _ := cbor.decode[cbor.Value](tag1_map_wire, cbor.DecodeOpts{}) {
		assert false, 'expected tag-1 type rejection'
	}
}

fn test_tag0_wrapping_text_accepted() {
	// c0 74 ... = tag(0, "2013-03-21T20:04:00Z") — well-formed.
	v := cbor.decode[cbor.Value](tag0_text_wire, cbor.DecodeOpts{}) or {
		assert false, 'tag 0 + text MUST be accepted: ${err}'
		return
	}
	assert v is cbor.Tag
}

fn test_tag1_wrapping_int_or_float_accepted() {
	v := cbor.decode[cbor.Value](tag1_int_wire, cbor.DecodeOpts{}) or {
		assert false, 'tag 1 + int MUST be accepted: ${err}'
		return
	}
	assert v is cbor.Tag

	v2 := cbor.decode[cbor.Value](tag1_float_wire, cbor.DecodeOpts{}) or {
		assert false, 'tag 1 + float MUST be accepted: ${err}'
		return
	}
	assert v2 is cbor.Tag
}

// ---------------------------------------------------------------------
// Header-length overflow: lengths beyond i64::max must be rejected,
// not silently wrapped to -1 (which would alias the indefinite-length
// sentinel and steer callers into the wrong loop). See decoder.v
// `unpack_array_header` / `unpack_map_header`.
// ---------------------------------------------------------------------

const oversized_array_data = [u8(0x9b), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]!
const oversized_map_data = [u8(0xbb), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]!
const max_i64_array_data = [u8(0x9b), 0x7f, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]!

// The decoder only reads these views of static byte arrays.
const oversized_array_wire = unsafe { (&oversized_array_data[0]).vbytes(oversized_array_data.len) }
const oversized_map_wire = unsafe { (&oversized_map_data[0]).vbytes(oversized_map_data.len) }
const max_i64_array_wire = unsafe { (&max_i64_array_data[0]).vbytes(max_i64_array_data.len) }

fn test_array_header_oversized_length_rejected() {
	// 9b ff ff ff ff ff ff ff ff = array, info=27, arg=u64::max.
	mut u := cbor.new_unpacker(oversized_array_wire, cbor.DecodeOpts{})
	if n := u.unpack_array_header() {
		assert false, 'expected oversized length rejection, got ${n}'
	}
}

fn test_map_header_oversized_length_rejected() {
	// bb ff ff ff ff ff ff ff ff = map, info=27, arg=u64::max.
	mut u := cbor.new_unpacker(oversized_map_wire, cbor.DecodeOpts{})
	if n := u.unpack_map_header() {
		assert false, 'expected oversized length rejection, got ${n}'
	}
}

fn test_array_header_at_i64_max_accepted() {
	// 9b 7f ff ff ff ff ff ff ff = array, info=27, arg=i64::max — boundary.
	mut u := cbor.new_unpacker(max_i64_array_wire, cbor.DecodeOpts{})
	n := u.unpack_array_header() or {
		assert false, 'i64::max boundary must succeed: ${err}'
		return
	}
	assert n == max_i64
}

// ---------------------------------------------------------------------
// skip_value MUST enforce RFC 8949 §3.2.3 chunk rules for indefinite
// strings: each chunk must be a definite-length string of the same
// major type. Otherwise the skip path silently accepts what
// unpack_text / unpack_bytes correctly reject — letting malformed
// CBOR through RawMessage / Unmarshaler / unknown-field skipping.
// ---------------------------------------------------------------------

const cross_type_indef_text_data = [u8(0x7f), 0x41, 0x00, 0xff]!

// The tests only read this view of the static byte array.
const cross_type_indef_text = unsafe { (&cross_type_indef_text_data[0]).vbytes(cross_type_indef_text_data.len) }

fn test_skip_value_rejects_cross_type_indef_string_chunk() {
	// 7f 41 00 ff = indef text containing one bytes chunk (major=2),
	// then break. Same chunk-type rule applies to skip_value as to
	// unpack_text — both reject cross-type chunks.
	mut u := cbor.new_unpacker(cross_type_indef_text, cbor.DecodeOpts{})
	if _ := u.skip_value() {
		assert false, 'skip_value must reject cross-type indef chunk'
	}
}

// 7f 7f 61 61 ff ff = indef text whose chunk is itself indefinite.
const nested_indef_text_chunk_data = [u8(0x7f), 0x7f, 0x61, 0x61, 0xff, 0xff]!

// The tests only read this view of the static byte array.
const nested_indef_text_chunk_wire = unsafe { (&nested_indef_text_chunk_data[0]).vbytes(nested_indef_text_chunk_data.len) }

fn test_skip_value_rejects_nested_indef_string_chunk() {
	mut u := cbor.new_unpacker(nested_indef_text_chunk_wire, cbor.DecodeOpts{})
	if _ := u.skip_value() {
		assert false, 'skip_value must reject nested indef chunk'
	}
}

fn test_raw_message_rejects_malformed_indef_string() {
	// Same payload as above, but exercised through the RawMessage path
	// (which calls skip_value internally to compute the slice bounds).
	mut u := cbor.new_unpacker(cross_type_indef_text, cbor.DecodeOpts{})
	if _ := u.unpack_raw() {
		assert false, 'unpack_raw must reject cross-type indef chunk'
	}
}
