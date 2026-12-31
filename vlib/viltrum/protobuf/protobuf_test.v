module protobuf

import math

// Byte strings are the examples of protobuf's encoding guide
// (https://protobuf.dev/programming-guides/encoding/).

struct Test1 {
	a int // field 1: the first field
}

struct Test2 {
	b string @[pb: 2]
}

struct Test3 {
	c Test1 @[pb: 3]
}

struct Test4 {
	d []int @[pb: 4]
}

enum Kind {
	zero
	one
	two
}

// numbered 1 to 14 by position
struct All {
	i     int
	l     i64
	u     u32
	ul    u64
	ok    bool
	f     f32
	d     f64
	s     string
	raw   []u8
	kind  Kind
	inner Test1
	names []string
	subs  []Test1
	fs    []f64
}

struct Gaps {
	a    int
	note string @[pb: '-'] // not on the wire, and takes no number
	b    int // 2
	c    int @[pb: 7]
	d    int // 8
	e    int @[pb] // 9: no number given
	f    int @['pb: 12']
}

fn enc[T](v T) []u8 {
	mut out := []u8{}
	encode_into(mut out, v)
	return out
}

fn test_guide_examples_encode() {
	assert enc(Test1{ a: 150 }) == [u8(0x08), 0x96, 0x01]
	assert enc(Test2{ b: 'testing' }) == [u8(0x12), 0x07, 0x74, 0x65, 0x73, 0x74, 0x69, 0x6e, 0x67]
	assert enc(Test3{
		c: Test1{
			a: 150
		}
	}) == [u8(0x1a), 0x03, 0x08, 0x96, 0x01]
	assert enc(Test4{ d: [3, 270, 86942] }) == [u8(0x22), 0x06, 0x03, 0x8e, 0x02, 0x9e, 0xa7, 0x05]
}

fn test_guide_examples_decode() {
	mut t1 := Test1{}
	assert decode([u8(0x08), 0x96, 0x01], mut t1)
	assert t1.a == 150
	mut t2 := Test2{}
	assert decode([u8(0x12), 0x07, 0x74, 0x65, 0x73, 0x74, 0x69, 0x6e, 0x67], mut t2)
	assert t2.b == 'testing'
	mut t3 := Test3{}
	assert decode([u8(0x1a), 0x03, 0x08, 0x96, 0x01], mut t3)
	assert t3.c.a == 150
	mut t4 := Test4{}
	assert decode([u8(0x22), 0x06, 0x03, 0x8e, 0x02, 0x9e, 0xa7, 0x05], mut t4)
	assert t4.d == [3, 270, 86942]
	// unpacked items of a packable field are accepted too
	mut u4 := Test4{}
	assert decode([u8(0x20), 0x03, 0x20, 0x8e, 0x02], mut u4)
	assert u4.d == [3, 270]
}

fn test_defaults_are_left_out() {
	assert enc(Test1{}) == []u8{}
	assert enc(Test2{}) == []u8{}
	assert enc(All{}) == [u8(0x5a), 0x00] // only the message field (11)
}

fn test_numbers_follow_position_and_attributes() {
	g := Gaps{
		a:    1
		note: 'x'
		b:    2
		c:    3
		d:    4
		e:    5
		f:    6
	}
	b := enc(g)
	assert b == [u8(0x08), 1, 0x10, 2, 0x38, 3, 0x40, 4, 0x48, 5, 0x60, 6]
	mut got := Gaps{}
	assert decode(b, mut got)
	assert got == Gaps{
		...g
		note: ''
	}
}

fn test_negative_int32_is_ten_bytes() {
	b := enc(Test1{ a: -1 })
	assert b == [u8(0x08), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x01]
	mut t := Test1{}
	assert decode(b, mut t)
	assert t.a == -1
}

fn test_round_trip_every_type() {
	long := 'x'.repeat(300)
	a := All{
		i:     -42
		l:     -1099511627776
		u:     4000000000
		ul:    u64(1) << 63
		ok:    true
		f:     1.5
		d:     -2.25
		s:     long
		raw:   [u8(0), 1, 2]
		kind:  .two
		inner: Test1{
			a: 7
		}
		names: ['', 'b']
		subs:  [Test1{
			a: 1
		}, Test1{}]
		fs:    [0.5, 0.0]
	}
	b := enc(a)
	mut got := All{}
	assert decode(b, mut got)
	assert got == a
}

fn test_long_nested_message_length() {
	t := Test3{
		c: Test1{
			a: 1
		}
	}
	assert enc(t).len == 4
	n := Nest{
		t: Test2{
			b: 'y'.repeat(200)
		}
	}
	b := enc(n)
	assert b[0] == 0x0a && b[1] == 0xcb && b[2] == 0x01 // 203 = 2-byte varint
	mut got := Nest{}
	assert decode(b, mut got)
	assert got.t.b == n.t.b
}

struct Nest {
	t Test2 @[pb: 1]
}

fn test_unknown_fields_are_skipped() {
	// field 9 varint, field 10 fixed64, field 11 bytes, field 12 fixed32, then a = 5
	b := [u8(0x48), 0x01, 0x51, 1, 2, 3, 4, 5, 6, 7, 8, 0x5a, 0x02, 0xaa, 0xbb, 0x65, 1, 2, 3,
		4, 0x08, 0x05]
	mut t := Test1{}
	assert decode(b, mut t)
	assert t.a == 5
}

fn test_malformed_input_is_refused() {
	mut t := Test1{}
	assert !decode([u8(0x08)], mut t) // value missing
	assert !decode([u8(0x08), 0x80], mut t) // varint runs past the end
	assert !decode([u8(0x00), 0x01], mut t) // field number 0
	assert !decode([u8(0x0a), 0x01, 0x00], mut t) // field a sent length-delimited
	assert !decode([u8(0x12), 0x05, 0x61], mut t) // unknown bytes field longer than the input
	assert !decode([u8(0x0b)], mut t) // group start
	mut t3 := Test3{}
	assert !decode([u8(0x1a), 0x02, 0x08], mut t3) // inner message cut short
}

fn test_strings_are_views() {
	b := [u8(0x12), 0x02, `h`, `i`]
	mut t := Test2{}
	assert decode(b, mut t)
	assert t.b == 'hi'
	assert voidptr(t.b.str) == voidptr(&b[2])
}

struct NegZero {
	d f64 @[pb: 1]
	f f32 @[pb: 2]
}

// proto3 omits +0.0 but keeps -0.0: its sign is a value of its own.
fn test_negative_zero_floats_are_encoded() {
	assert enc(NegZero{ d: math.copysign(0.0, -1.0) }) == [u8(0x09), 0, 0, 0, 0, 0, 0, 0, 0x80]
	assert enc(NegZero{ f: f32(math.copysign(0.0, -1.0)) }) == [u8(0x15), 0, 0, 0, 0x80]
	assert enc(NegZero{}) == []u8{}
	assert enc(NegZero{ d: 0.0, f: 0.0 }) == []u8{}
	mut got := NegZero{}
	assert decode([u8(0x09), 0, 0, 0, 0, 0, 0, 0, 0x80], mut got)
	assert math.signbit(got.d)
}

fn test_scalars_allocate_nothing() {
	a := All{
		i:     -42
		s:     'hello'
		raw:   [u8(1)]
		inner: Test1{
			a: 300
		}
		kind:  .one
		d:     3.5
	}
	mut out := []u8{cap: 256}
	encode_into(mut out, a)
	b := out.clone()
	mut got := All{}
	before := u64(gc_heap_usage().total_bytes)
	for _ in 0 .. 10000 {
		unsafe {
			out.len = 0
		}
		encode_into(mut out, a)
		got = All{}
		_ = decode(b, mut got)
	}
	assert u64(gc_heap_usage().total_bytes) - before == 0
	assert got.inner.a == 300
}

struct DeepNode {
	children []DeepNode @[pb: 1]
}

fn nested_pb_message(depth int) []u8 {
	mut b := []u8{}
	for _ in 0 .. depth {
		mut next := [u8(0x0a)] // field 1, wire_len
		mut n := b.len
		for n >= 0x80 {
			next << u8(n) | 0x80
			n >>= 7
		}
		next << u8(n)
		for x in b {
			next << x
		}
		b = next.clone()
	}
	return b
}

// Deeply nested length-delimited messages must fail rather than exhaust the stack.
fn test_deeply_nested_message_is_refused() {
	b := nested_pb_message(500)
	mut node := DeepNode{}
	assert !decode(b, mut node)
}
