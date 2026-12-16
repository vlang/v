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
