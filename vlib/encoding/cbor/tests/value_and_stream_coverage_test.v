// Coverage for the parts of the cbor API that the rest of the suite does not
// touch: the `Value` sumtype accessors and constructors, the decoder's
// type-dispatched reads, and the Packer's float widths and buffer controls.
//
// Everything here is deterministic and pure -- no clocks, no filesystem, no
// network. Assertions are on measured behaviour, not on what the RFC suggests
// the behaviour ought to be.
module main

import encoding.cbor
import math

fn hx(bs []u8) string {
	return bs.hex()
}

// ---------------------------------------------------------------------
// Value: constructors and the integer accessors
// ---------------------------------------------------------------------

fn test_new_int_covers_both_signs() {
	assert cbor.new_int(0).as_int() or { panic('new_int(0) must be readable') } == 0
	assert cbor.new_int(1).as_int() or { panic('new_int(1)') } == 1
	assert cbor.new_int(-1).as_int() or { panic('new_int(-1)') } == -1
	assert cbor.new_int(i64(-9223372036854775808)).as_int() or { panic('i64::min') } == i64(-9223372036854775808)
	assert cbor.new_int(i64(9223372036854775807)).as_int() or { panic('i64::max') } == i64(9223372036854775807)
}

fn test_new_negative_uses_the_encoded_argument() {
	// new_negative(x) means the integer -1 - x, so 0 is -1.
	assert cbor.new_negative(0).as_int() or { panic('new_negative(0)') } == -1
	assert cbor.new_negative(1).as_int() or { panic('new_negative(1)') } == -2
	// i64::min is representable as magnitude i64::max, since -1 - max is min.
	assert cbor.new_negative(u64(9223372036854775807)).as_int() or { panic('magnitude i64::max') } == i64(-9223372036854775808)
}

const accessor_above_i64_max = cbor.new_uint(u64(9223372036854775808))
const accessor_negative_max_magnitude = cbor.new_negative(u64(18446744073709551615))
const accessor_max_uint = cbor.new_uint(u64(18446744073709551615))
const accessor_negative_one = cbor.new_int(-1)
const accessor_one = cbor.new_int(1)

fn test_as_int_returns_none_outside_i64_range() {
	// 2^63 does not fit i64 as an unsigned value.
	if _ := accessor_above_i64_max.as_int() {
		assert false, 'unsigned magnitude above i64::max must not be coerced'
	}
	// -1 - (2^64-1) is far below i64::min.
	if _ := accessor_negative_max_magnitude.as_int() {
		assert false, 'negative magnitude u64::max must not be coerced'
	}
}

fn test_as_uint_rejects_negative_values() {
	if _ := accessor_negative_one.as_uint() {
		assert false, 'a negative integer has no unsigned reading'
	}
	if _ := accessor_negative_max_magnitude.as_uint() {
		assert false, 'new_negative is negative by construction'
	}
	assert accessor_max_uint.as_uint() or { panic('u64::max') } == u64(18446744073709551615)
}

fn test_new_text_new_bytes_and_new_tag_constructors() {
	assert cbor.new_text('abc').as_string() or { panic('text') } == 'abc'
	assert cbor.new_bytes([u8(1), 2, 3]).as_bytes() or { panic('bytes') } == [u8(1), 2, 3]
	number, content := cbor.new_tag(3, cbor.new_int(7)).as_tag() or { panic('tag') }
	assert number == u64(3)
	assert content.as_int() or { panic('tag content') } == 7
}

// ---------------------------------------------------------------------
// Value: is_nil / is_undefined
// ---------------------------------------------------------------------

const accessor_null_value = cbor.Value(cbor.Null{})
const accessor_undefined_value = cbor.Value(cbor.Undefined{})
const accessor_zero = cbor.new_int(0)
const accessor_null_text = cbor.new_text('null')

fn test_is_nil_and_is_undefined_only_match_their_own_variant() {
	assert accessor_null_value.is_nil()
	assert accessor_null_value.is_undefined() == false
	assert accessor_undefined_value.is_undefined()
	assert accessor_undefined_value.is_nil() == false
	assert accessor_zero.is_nil() == false
	assert accessor_null_text.is_undefined() == false
}

// ---------------------------------------------------------------------
// Value: len
// ---------------------------------------------------------------------

const length_array_value = cbor.Value(cbor.Array{
	elements: [cbor.new_int(1), cbor.new_int(2), cbor.new_int(3)]
})
const length_map_value = cbor.Value(cbor.Map{
	pairs: [
		cbor.MapPair{
			key:   cbor.new_text('a')
			value: cbor.new_int(1)
		},
		cbor.MapPair{
			key:   cbor.new_text('b')
			value: cbor.new_int(2)
		},
	]
})
const length_byte_string_value = cbor.new_bytes([u8(1), 2])
const length_text_value = cbor.new_text('abcd')

fn test_len_counts_the_content_of_container_and_string_variants() {
	assert length_array_value.len() == 3
	assert length_map_value.len() == 2
	assert length_text_value.len() == 4
	assert length_byte_string_value.len() == 2
}

const accessor_true_value = cbor.Value(cbor.Bool{ value: true })
const accessor_float_value = cbor.new_float(2.5)
const accessor_int_42 = cbor.new_int(42)

fn test_len_is_zero_for_scalar_variants() {
	assert accessor_int_42.len() == 0
	assert accessor_float_value.len() == 0
	assert accessor_null_value.len() == 0
	assert accessor_undefined_value.len() == 0
	assert accessor_true_value.len() == 0
}

// ---------------------------------------------------------------------
// Value: at and get
// ---------------------------------------------------------------------

const indexed_array_value = cbor.Value(cbor.Array{
	elements: [cbor.new_int(10), cbor.new_int(20), cbor.new_int(30)]
})
const non_array_text_value = cbor.new_text('not an array')

fn test_at_indexes_arrays_and_reports_misses() {
	assert indexed_array_value.at(0) or { panic('at(0)') }.as_int() or { panic('at(0) int') } == 10
	assert indexed_array_value.at(2) or { panic('at(2)') }.as_int() or { panic('at(2) int') } == 30
	if _ := indexed_array_value.at(3) {
		assert false, 'index == len is out of range'
	}
	if _ := indexed_array_value.at(-1) {
		assert false, 'a negative index is out of range'
	}
	if _ := non_array_text_value.at(0) {
		assert false, 'at must not read from a Text value'
	}
}

const mixed_key_map_value = cbor.Value(cbor.Map{
	pairs: [
		cbor.MapPair{
			key:   cbor.new_text('a')
			value: cbor.new_int(1)
		},
		cbor.MapPair{
			key:   cbor.new_text('b')
			value: cbor.new_text('two')
		},
		cbor.MapPair{
			key:   cbor.new_int(9)
			value: cbor.new_int(3)
		},
	]
})

fn test_get_looks_up_string_keys_only() {
	assert mixed_key_map_value.get('a') or { panic('get(a)') }.as_int() or { panic('get(a) int') } == 1
	assert mixed_key_map_value.get('b') or { panic('get(b)') }.as_string() or { panic('get(b) text') } == 'two'
	if _ := mixed_key_map_value.get('missing') {
		assert false, 'an absent key must read as none'
	}
	// A non-Text key is never compared against a string, even when the
	// integer would format to it.
	if _ := mixed_key_map_value.get('9') {
		assert false, 'an integer key must not match the string "9"'
	}
	if _ := accessor_one.get('a') {
		assert false, 'get must not read from a non-Map value'
	}
}

const single_element_array_value = cbor.Value(cbor.Array{
	elements: [cbor.new_int(1)]
})
const single_entry_map_value = cbor.Value(cbor.Map{
	pairs: [cbor.MapPair{
		key:   cbor.new_text('k')
		value: cbor.new_int(1)
	}]
})
const accessor_text_x = cbor.new_text('x')

fn test_as_array_and_as_map_return_none_on_the_wrong_variant() {
	assert single_element_array_value.as_array() or { panic('as_array') }.len == 1
	assert single_entry_map_value.as_map() or { panic('as_map') }.len == 1
	if _ := accessor_text_x.as_array() {
		assert false, 'a Text value is not an Array'
	}
	if _ := accessor_one.as_map() {
		assert false, 'an IntNum value is not a Map'
	}
}

// ---------------------------------------------------------------------
// Value: as_bool / as_float / as_string / as_bytes / as_tag
// ---------------------------------------------------------------------

const accessor_false_value = cbor.Value(cbor.Bool{
	value: false
})
const accessor_byte_string_value = cbor.new_bytes([u8(0xde), 0xad])
const accessor_single_byte_value = cbor.new_bytes([u8(1)])
const accessor_expected_bytes = [u8(0xde), 0xad]
const accessor_hi_text = cbor.new_text('hi')
const accessor_text_a = cbor.new_text('a')

fn test_as_bool_as_float_as_string_as_bytes_match_only_their_variant() {
	assert accessor_true_value.as_bool() or { panic('as_bool') }
	assert accessor_false_value.as_bool() or { panic('as_bool false') } == false
	assert accessor_float_value.as_float() or { panic('as_float') } == 2.5
	assert accessor_hi_text.as_string() or { panic('as_string') } == 'hi'
	assert accessor_byte_string_value.as_bytes() or { panic('as_bytes') } == accessor_expected_bytes

	if _ := accessor_one.as_bool() {
		assert false, 'an integer is not a CBOR bool'
	}
	if _ := accessor_one.as_float() {
		assert false, 'an integer is not a CBOR float'
	}
	if _ := accessor_single_byte_value.as_string() {
		assert false, 'a byte string is not a text string'
	}
	if _ := accessor_text_a.as_bytes() {
		assert false, 'a text string is not a byte string'
	}
}

const accessor_int_tag = cbor.new_tag(1, cbor.new_int(5))
const accessor_empty_tag = cbor.Value(cbor.Tag{
	number: u64(7)
})

fn test_as_tag_reads_number_and_content_and_none_elsewhere() {
	number, content := accessor_int_tag.as_tag() or { panic('as_tag') }
	assert number == u64(1)
	assert content.as_int() or { panic('tag content') } == 5
	// A Tag with no stored content reads as Null rather than panicking.
	enum2, empty_content := accessor_empty_tag.as_tag() or { panic('empty as_tag') }
	assert enum2 == u64(7)
	assert empty_content.is_nil()
	if _, _ := accessor_one.as_tag() {
		assert false, 'a non-Tag value must read as none'
	}
}

const direct_content_bytes = borrow_wire_bytes('\x07')

const direct_content_tag = cbor.Tag{
	number:      u64(4)
	content_box: [cbor.new_bytes(direct_content_bytes)]
}
const accessor_bytes_tag = cbor.new_tag(4, cbor.new_bytes(direct_content_bytes))

fn test_tag_content_direct_accessor_matches_as_tag() {
	// The doc-comment path: read the stored box directly rather than through
	// the sumtype accessor.
	direct := direct_content_tag.content().as_bytes() or { panic('Tag.content') }
	assert direct.len == 1 && direct[0] == 7
	// An empty box reads as Null rather than panicking.
	empty := cbor.Tag{
		number: u64(9)
	}
	assert empty.content().is_nil()

	_, content := accessor_bytes_tag.as_tag() or { panic('as_tag') }
	tagged := content.as_bytes() or { panic('tag bytes') }
	assert tagged.len == 1 && tagged[0] == 7
}

// ---------------------------------------------------------------------
// Value: encode/decode round trips
// ---------------------------------------------------------------------

const roundtrip_values = [
	cbor.new_int(0),
	cbor.new_int(42),
	cbor.new_int(-42),
	cbor.new_text('hello'),
	cbor.new_bytes(borrow_wire_bytes('\x01\x02\x03')),
	cbor.Value(cbor.Bool{ value: true }),
	cbor.Value(cbor.Bool{ value: false }),
	cbor.Value(cbor.Null{}),
	cbor.Value(cbor.Undefined{}),
	cbor.new_tag(1, cbor.new_int(5)),
	cbor.Value(cbor.Array{
		elements: [cbor.new_int(1), cbor.new_text('two'), cbor.Value(cbor.Bool{ value: false })]
	}),
]!

fn test_value_round_trip_preserves_the_data_item() {
	for v in roundtrip_values {
		enc := cbor.encode[cbor.Value](v, cbor.EncodeOpts{}) or { panic('encode') }
		back := cbor.decode[cbor.Value](enc, cbor.DecodeOpts{}) or { panic('decode') }
		// NOTE: `new_float` sets bits=.@none while a decoded float records the
		// width it arrived at, so floats are compared by value below rather
		// than with `==` on the whole sumtype.
		if x := v.as_float() {
			assert back.as_float() or { panic('float round trip') } == x
			continue
		}
		assert back == v, '${v.type_name()} did not survive a round trip'
	}
}

// ---------------------------------------------------------------------
// Unpacker: position bookkeeping and peek_kind
// ---------------------------------------------------------------------

@[inline]
fn borrow_wire_bytes(wire string) []u8 {
	// The fixtures are static string literals, and the unpacker only reads them.
	return unsafe { wire.str.vbytes(wire.len) }
}

const cursor_two_uints_wire = borrow_wire_bytes('\x01\x02')

fn test_remaining_and_done_track_the_cursor() {
	mut u := cbor.new_unpacker(cursor_two_uints_wire, cbor.DecodeOpts{})
	assert u.remaining() == 2
	assert u.done() == false
	u.unpack_uint() or { panic('first uint') }
	assert u.remaining() == 1
	u.unpack_uint() or { panic('second uint') }
	assert u.remaining() == 0
	assert u.done()
}

struct KindCase {
	data []u8
	kind cbor.Kind
}

const peek_kind_cases = [
	KindCase{borrow_wire_bytes('\x00'), .unsigned}, // major 0, immediate
	KindCase{borrow_wire_bytes('\x17'), .unsigned},
	KindCase{borrow_wire_bytes('\x18\xff'), .unsigned}, // major 0, 1-byte argument follows
	KindCase{borrow_wire_bytes('\x20'), .negative}, // major 1
	KindCase{borrow_wire_bytes('\x37'), .negative},
	KindCase{borrow_wire_bytes('\x40'), .bytes}, // major 2, definite
	KindCase{borrow_wire_bytes('\x5f'), .bytes}, // major 2, indefinite
	KindCase{borrow_wire_bytes('\x60'), .text}, // major 3, definite
	KindCase{borrow_wire_bytes('\x7f'), .text}, // major 3, indefinite
	KindCase{borrow_wire_bytes('\x80'), .array_val},
	KindCase{borrow_wire_bytes('\x9f'), .array_val},
	KindCase{borrow_wire_bytes('\xa0'), .map_val},
	KindCase{borrow_wire_bytes('\xbf'), .map_val},
	KindCase{borrow_wire_bytes('\xc0'), .tag_val},
	KindCase{borrow_wire_bytes('\xc6'), .tag_val}, // tag 6
	KindCase{borrow_wire_bytes('\xd7'), .tag_val},
	KindCase{borrow_wire_bytes('\xe0'), .simple_val},
	KindCase{borrow_wire_bytes('\xf3'), .simple_val},
	KindCase{borrow_wire_bytes('\xf8\x20'), .simple_val},
	KindCase{borrow_wire_bytes('\xf4'), .bool_val}, // false
	KindCase{borrow_wire_bytes('\xf5'), .bool_val}, // true
	KindCase{borrow_wire_bytes('\xf6'), .null_val},
	KindCase{borrow_wire_bytes('\xf7'), .undefined},
	KindCase{borrow_wire_bytes('\xf9\x3c\x00'), .float_val}, // half
	KindCase{borrow_wire_bytes('\xfa\x3f\x80\x00\x00'), .float_val}, // single
	KindCase{borrow_wire_bytes('\xfb\x3f\xf0\x00\x00\x00\x00\x00\x00'), .float_val}, // double
	KindCase{borrow_wire_bytes('\xff'), .break_code},
]!

fn test_peek_kind_classifies_every_major_type_without_consuming() {
	for c in peek_kind_cases {
		mut u := cbor.new_unpacker(c.data, cbor.DecodeOpts{})
		got := u.peek_kind() or { panic('peek_kind(${c.data.hex()})') }
		assert got == c.kind, 'peek_kind(${c.data.hex()}): got ${got}, want ${c.kind}'
		assert u.pos == 0, 'peek_kind(${c.data.hex()}) must not advance the cursor'
	}
}

fn test_peek_kind_at_end_of_input_is_an_error() {
	mut u := cbor.new_unpacker([]u8{}, cbor.DecodeOpts{})
	if _ := u.peek_kind() {
		assert false, 'peek_kind on empty input must error'
	}
}

// ---------------------------------------------------------------------
// Unpacker: unpack_bool / unpack_null
// ---------------------------------------------------------------------

const unpack_bool_wire = borrow_wire_bytes('\xf4\xf5')

fn test_unpack_bool_reads_both_values() {
	mut u := cbor.new_unpacker(unpack_bool_wire, cbor.DecodeOpts{})
	assert u.unpack_bool() or { panic('f4') } == false
	assert u.unpack_bool() or { panic('f5') }
}

const unpack_two_integers_data = [u8(0x01), 0x00]!
const unpack_two_nulls_data = [u8(0xf6), 0xf6]!

// These tests only read the views of static byte arrays.
const unpack_two_integers_wire = unsafe { (&unpack_two_integers_data[0]).vbytes(unpack_two_integers_data.len) }
const unpack_two_nulls_wire = unsafe { (&unpack_two_nulls_data[0]).vbytes(unpack_two_nulls_data.len) }

fn test_unpack_bool_rolls_back_on_a_type_mismatch() {
	mut u := cbor.new_unpacker(unpack_two_integers_wire, cbor.DecodeOpts{})
	if _ := u.unpack_bool() {
		assert false, '0x01 is not a CBOR bool'
	}
	assert u.pos == 0, 'a mismatch must leave the cursor where it was'
	// The rolled-back cursor makes the documented branch-then-read pattern work.
	assert u.unpack_uint() or { panic('uint after bool mismatch') } == 1
}

fn test_unpack_null_reads_and_rolls_back() {
	mut ok := cbor.new_unpacker(unpack_two_nulls_wire, cbor.DecodeOpts{})
	ok.unpack_null() or { panic('f6 must read as null') }
	assert ok.remaining() == 1

	mut bad := cbor.new_unpacker(unpack_two_integers_wire, cbor.DecodeOpts{})
	if _ := bad.unpack_null() {
		assert false, '0x01 is not null'
	}
	assert bad.pos == 0, 'a mismatch must leave the cursor where it was'
	assert bad.unpack_uint() or { panic('uint after null mismatch') } == 1
}

// ---------------------------------------------------------------------
// Unpacker: unpack_float
// ---------------------------------------------------------------------

const unpack_half_one_data = [u8(0xf9), 0x3c, 0x00]!
const unpack_half_one_and_a_half_data = [u8(0xf9), 0x3e, 0x00]!
const unpack_single_one_data = [u8(0xfa), 0x3f, 0x80, 0x00, 0x00]!
const unpack_double_one_data = [u8(0xfb), 0x3f, 0xf0, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]!
const unpack_half_negative_inf_data = [u8(0xf9), 0xfc, 0x00]!
const unpack_double_positive_inf_data = [u8(0xfb), 0x7f, 0xf0, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]!
const unpack_double_nan_data = [u8(0xfb), 0x7f, 0xf8, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]!
const unpack_uint_one_data = [u8(0x01)]!

// These tests only read the views of static byte arrays.
const unpack_half_one_wire = unsafe { (&unpack_half_one_data[0]).vbytes(unpack_half_one_data.len) }
const unpack_half_one_and_a_half_wire = unsafe { (&unpack_half_one_and_a_half_data[0]).vbytes(unpack_half_one_and_a_half_data.len) }
const unpack_single_one_wire = unsafe { (&unpack_single_one_data[0]).vbytes(unpack_single_one_data.len) }
const unpack_double_one_wire = unsafe { (&unpack_double_one_data[0]).vbytes(unpack_double_one_data.len) }
const unpack_half_negative_inf_wire = unsafe { (&unpack_half_negative_inf_data[0]).vbytes(unpack_half_negative_inf_data.len) }
const unpack_double_positive_inf_wire = unsafe { (&unpack_double_positive_inf_data[0]).vbytes(unpack_double_positive_inf_data.len) }
const unpack_double_nan_wire = unsafe { (&unpack_double_nan_data[0]).vbytes(unpack_double_nan_data.len) }
const unpack_uint_one_wire = unsafe { (&unpack_uint_one_data[0]).vbytes(unpack_uint_one_data.len) }

fn test_unpack_float_accepts_every_ieee_width() {
	mut half := cbor.new_unpacker(unpack_half_one_wire, cbor.DecodeOpts{})
	assert half.unpack_float() or { panic('half 1.0') } == 1.0
	mut half2 := cbor.new_unpacker(unpack_half_one_and_a_half_wire, cbor.DecodeOpts{})
	assert half2.unpack_float() or { panic('half 1.5') } == 1.5

	mut single := cbor.new_unpacker(unpack_single_one_wire, cbor.DecodeOpts{})
	assert single.unpack_float() or { panic('single 1.0') } == 1.0

	mut double := cbor.new_unpacker(unpack_double_one_wire, cbor.DecodeOpts{})
	assert double.unpack_float() or { panic('double 1.0') } == 1.0
}

fn test_unpack_float_reads_specials() {
	mut ninf := cbor.new_unpacker(unpack_half_negative_inf_wire, cbor.DecodeOpts{})
	neg := ninf.unpack_float() or { panic('half -inf') }
	assert neg == f64(math.inf(-1)), 'half -inf must read as negative infinity'

	mut pinf := cbor.new_unpacker(unpack_double_positive_inf_wire, cbor.DecodeOpts{})
	pos := pinf.unpack_float() or { panic('double +inf') }
	assert pos == f64(math.inf(1)), 'double +inf must read as positive infinity'

	mut dnan := cbor.new_unpacker(unpack_double_nan_wire, cbor.DecodeOpts{})
	qnan := dnan.unpack_float() or { panic('double nan') }
	assert qnan != qnan, 'a quiet NaN is not equal to itself'
}

fn test_unpack_float_rolls_back_on_a_type_mismatch() {
	mut u := cbor.new_unpacker(unpack_uint_one_wire, cbor.DecodeOpts{})
	if _ := u.unpack_float() {
		assert false, '0x01 is not a float'
	}
	assert u.pos == 0, 'a mismatch must leave the cursor where it was'
	assert u.unpack_uint() or { panic('uint after float mismatch') } == 1
}

// ---------------------------------------------------------------------
// Unpacker: unpack_simple
// ---------------------------------------------------------------------

struct SimpleCase {
	data []u8
	want u8
}

const unpack_simple_20_to_23_cases = [SimpleCase{borrow_wire_bytes('\xf4'), 20},
	SimpleCase{borrow_wire_bytes('\xf5'), 21}, SimpleCase{borrow_wire_bytes('\xf6'), 22},
	SimpleCase{borrow_wire_bytes('\xf7'), 23}]!
const unpack_simple_zero_data = [u8(0xe0)]!
const unpack_simple_19_data = [u8(0xf3)]!
const unpack_simple_32_data = [u8(0xf8), 0x20]!
const unpack_simple_255_data = [u8(0xf8), 0xff]!
const unpack_invalid_simple_31_data = [u8(0xf8), 0x1f]!

// These tests only read the views of static byte arrays.
const unpack_simple_zero_wire = unsafe { (&unpack_simple_zero_data[0]).vbytes(unpack_simple_zero_data.len) }
const unpack_simple_19_wire = unsafe { (&unpack_simple_19_data[0]).vbytes(unpack_simple_19_data.len) }
const unpack_simple_32_wire = unsafe { (&unpack_simple_32_data[0]).vbytes(unpack_simple_32_data.len) }
const unpack_simple_255_wire = unsafe { (&unpack_simple_255_data[0]).vbytes(unpack_simple_255_data.len) }
const unpack_invalid_simple_31_wire = unsafe { (&unpack_invalid_simple_31_data[0]).vbytes(unpack_invalid_simple_31_data.len) }

fn test_unpack_simple_reads_the_immediate_and_escaped_forms() {
	// Major type 7 with additional info 0..23 carries the value directly.
	mut e0 := cbor.new_unpacker(unpack_simple_zero_wire, cbor.DecodeOpts{})
	assert e0.unpack_simple() or { panic('e0') } == 0
	mut f3 := cbor.new_unpacker(unpack_simple_19_wire, cbor.DecodeOpts{})
	assert f3.unpack_simple() or { panic('f3') } == 19
	// The four decoded simple values report their own numbers.
	for c in unpack_simple_20_to_23_cases {
		mut u := cbor.new_unpacker(c.data, cbor.DecodeOpts{})
		assert u.unpack_simple() or { panic('${c.data.hex()}') } == c.want, c.data.hex()
	}
	// The one-byte escaped form covers 32..255.
	mut f820 := cbor.new_unpacker(unpack_simple_32_wire, cbor.DecodeOpts{})
	assert f820.unpack_simple() or { panic('f820') } == 32
	mut f8ff := cbor.new_unpacker(unpack_simple_255_wire, cbor.DecodeOpts{})
	assert f8ff.unpack_simple() or { panic('f8ff') } == 255
}

fn test_unpack_simple_rejects_values_below_32_in_escaped_form() {
	// RFC 8949: 0..19 must use the immediate form, so f8 1f is malformed.
	mut u := cbor.new_unpacker(unpack_invalid_simple_31_wire, cbor.DecodeOpts{})
	if _ := u.unpack_simple() {
		assert false, 'f81f must be rejected'
	}
}

fn test_unpack_simple_rejects_a_float_initial_byte() {
	mut u := cbor.new_unpacker(unpack_half_one_wire, cbor.DecodeOpts{})
	if _ := u.unpack_simple() {
		assert false, 'a half-float header is not a simple value'
	}
	assert u.pos == 0, 'a mismatch must leave the cursor where it was'
}

// ---------------------------------------------------------------------
// Unpacker: unpack_int / unpack_int_full
// ---------------------------------------------------------------------

struct IntExpect {
	data []u8
	want i64
}

const unpack_int_cases = [
	IntExpect{borrow_wire_bytes('\x00'), 0},
	IntExpect{borrow_wire_bytes('\x01'), 1},
	IntExpect{borrow_wire_bytes('\x17'), 23},
	IntExpect{borrow_wire_bytes('\x18\x18'), 24}, // 1-byte argument
	IntExpect{borrow_wire_bytes('\x18\xff'), 255},
	IntExpect{borrow_wire_bytes('\x19\x01\x00'), 256}, // 2-byte argument
	IntExpect{borrow_wire_bytes('\x1a\xff\xff\xff\xff'), 4294967295}, // 4-byte argument
	IntExpect{borrow_wire_bytes('\x1b\x00\x00\x00\x01\x00\x00\x00\x00'), 4294967296}, // 8-byte argument
]!

fn test_unpack_int_reads_both_integer_major_types() {
	for c in unpack_int_cases {
		mut u := cbor.new_unpacker(c.data, cbor.DecodeOpts{})
		got := u.unpack_int() or { panic('unpack_int(${c.data.hex()})') }
		assert got == c.want, 'unpack_int(${c.data.hex()}): got ${got}, want ${c.want}'
	}
}

const unpack_negative_int_cases = [IntExpect{borrow_wire_bytes('\x20'), -1},
	IntExpect{borrow_wire_bytes('\x37'), -24}, IntExpect{borrow_wire_bytes('\x38\x63'), -100}]!

fn test_unpack_int_negatives_are_minus_one_minus_the_argument() {
	for c in unpack_negative_int_cases {
		mut u := cbor.new_unpacker(c.data, cbor.DecodeOpts{})
		got := u.unpack_int() or { panic('unpack_int(${c.data.hex()})') }
		assert got == c.want, 'unpack_int(${c.data.hex()}): got ${got}, want ${c.want}'
	}
}

struct IntCase {
	data      []u8
	negative  bool
	magnitude u64
}

const unpack_int_full_cases = [
	IntCase{borrow_wire_bytes('\x00'), false, 0},
	IntCase{borrow_wire_bytes('\x01'), false, 1},
	IntCase{borrow_wire_bytes('\x1b\xff\xff\xff\xff\xff\xff\xff\xff'), false, u64(18446744073709551615)},
	IntCase{borrow_wire_bytes('\x20'), true, 0},
	IntCase{borrow_wire_bytes('\x37'), true, 23},
	IntCase{borrow_wire_bytes('\x3b\xff\xff\xff\xff\xff\xff\xff\xff'), true, u64(18446744073709551615)},
]!

fn test_unpack_int_full_splits_sign_and_magnitude() {
	for c in unpack_int_full_cases {
		mut u := cbor.new_unpacker(c.data, cbor.DecodeOpts{})
		negative, magnitude := u.unpack_int_full() or { panic('unpack_int_full(${c.data.hex()})') }
		assert negative == c.negative, 'sign for ${c.data.hex()}'
		assert magnitude == c.magnitude, 'magnitude for ${c.data.hex()}'
	}
}

const unpack_null_wire = borrow_wire_bytes('\xf6')

fn test_unpack_int_rejects_a_non_integer_initial_byte() {
	mut u := cbor.new_unpacker(unpack_null_wire, cbor.DecodeOpts{})
	if _ := u.unpack_int() {
		assert false, 'null is not an integer'
	}
	assert u.pos == 0, 'a mismatch must leave the cursor where it was'
}

// ---------------------------------------------------------------------
// Unpacker: break codes
// ---------------------------------------------------------------------

const unpack_break_wire = borrow_wire_bytes('\xff')
const unpack_uint_zero_wire = borrow_wire_bytes('\x00')

fn test_peek_break_looks_without_consuming() {
	mut u := cbor.new_unpacker(unpack_break_wire, cbor.DecodeOpts{})
	assert u.peek_break()
	assert u.pos == 0, 'peek_break must not advance the cursor'

	mut other := cbor.new_unpacker(unpack_uint_zero_wire, cbor.DecodeOpts{})
	assert other.peek_break() == false
	assert other.pos == 0

	empty := cbor.new_unpacker([]u8{}, cbor.DecodeOpts{})
	assert empty.peek_break() == false
}

fn test_expect_break_consumes_a_break_and_errors_otherwise() {
	mut ok := cbor.new_unpacker(unpack_break_wire, cbor.DecodeOpts{})
	ok.expect_break() or { panic('0xff must be accepted') }
	assert ok.done()

	mut bad := cbor.new_unpacker(unpack_uint_zero_wire, cbor.DecodeOpts{})
	if _ := bad.expect_break() {
		assert false, '0x00 is not a break code'
	}
	// NOTE: expect_break reads the byte before rejecting it, so unlike
	// unpack_bool it does not roll the cursor back.
	assert bad.pos == 1
}

// ---------------------------------------------------------------------
// Packer: booleans, floats and buffer controls
// ---------------------------------------------------------------------

fn test_pack_bool_emits_the_two_simple_value_bytes() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 2 })
	p.pack_bool(false)
	got_false := p.bytes()
	assert got_false.len == 1 && got_false[0] == 0xf4
	p.pack_bool(true)
	both := p.bytes()
	assert both.len == 2 && both[0] == 0xf4 && both[1] == 0xf5
}

const pack_half_max_wire = borrow_wire_bytes('\xf9\x7b\xff')
const pack_double_0_1_wire = borrow_wire_bytes('\xfb\x3f\xb9\x99\x99\x99\x99\x99\x9a')
const pack_half_inf_wire = borrow_wire_bytes('\xf9\x7c\x00')
const pack_half_nan_wire = borrow_wire_bytes('\xf9\x7e\x00')

fn test_pack_float_picks_the_shortest_preserving_width() {
	// Values exactly representable as half collapse to 3 bytes.
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 9 })
	p.pack_float(1.0)
	assert p.bytes() == unpack_half_one_wire, '1.0 must encode as a half'
	p.reset()
	p.pack_float(1.5)
	assert p.bytes() == unpack_half_one_and_a_half_wire, '1.5 must encode as a half'
	p.reset()
	p.pack_float(65504.0) // the largest finite half
	assert p.bytes() == pack_half_max_wire, '65504.0 is still a half'

	// A value with no half reading falls to single, then to double.
	p.reset()
	p.pack_float(0.1)
	assert p.bytes() == pack_double_0_1_wire, '0.1 must encode as a double'

	// Specials always collapse to a half, including NaN, which is normalised
	// to the quiet NaN rather than reproducing the input payload.
	p.reset()
	p.pack_float(f64(math.inf(1)))
	assert p.bytes() == pack_half_inf_wire
	p.reset()
	p.pack_float(f64(math.inf(-1)))
	assert p.bytes() == unpack_half_negative_inf_wire
	p.reset()
	p.pack_float(f64(math.nan()))
	assert p.bytes() == pack_half_nan_wire
}

fn test_pack_float32_and_float16_bits_are_width_faithful() {
	mut p := cbor.new_packer(cbor.EncodeOpts{ initial_cap: 5 })
	p.pack_float32(f32(1.0))
	assert p.bytes() == unpack_single_one_wire
	p.reset()
	p.pack_float16_bits(u16(0x3c00))
	assert p.bytes() == unpack_half_one_wire
}

fn test_reset_empties_the_buffer() {
	mut p := cbor.new_packer(cbor.EncodeOpts{})
	p.pack_bool(true)
	p.pack_uint(7)
	assert p.bytes().len == 2
	p.reset()
	assert p.bytes().len == 0
	// The packer is reusable afterwards.
	p.pack_bool(false)
	got := p.bytes()
	assert got.len == 1 && got[0] == 0xf4
}

fn test_reserve_allocates_without_emitting_bytes() {
	mut p := cbor.new_packer(cbor.EncodeOpts{})
	assert p.bytes().len == 0
	p.reserve(0)
	assert p.bytes().len == 0
	p.reserve(-1)
	assert p.bytes().len == 0
	p.reserve(4096)
	assert p.bytes().len == 0, 'reserve must not write anything'
	// A large write straight after a reserve still produces correct bytes.
	p.pack_bool(true)
	assert hx(p.bytes()) == 'f5'
	p.reset()
	for i in 0 .. 200 {
		p.pack_uint(u64(i))
	}
	assert p.bytes().len > 100, 'many writes must still accumulate'
}
