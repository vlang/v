module json2

import math
import time

enum AppendKind {
	first
	second
}

struct AppendRecord {
	text     string @[json: 'body']
	number   u64
	items    []int
	optional ?string
	kind     AppendKind
	created  time.Time
	raw      string @[raw]
}

fn append_matches[T](value T, options EncoderOptions) {
	expected := encode(value, options)
	prefix := 'prefix:'
	expected_len := prefix.len + expected.len
	mut output := prefix.bytes()
	encode_append(value, mut output, options)
	retained := output.bytestr()
	assert retained.len == expected_len && retained.starts_with(prefix) && retained.ends_with(expected)
	output.clear()
	encode_append(value, mut output, options)
	assert append_output_matches(output, expected)
	assert retained.len == expected_len && retained.starts_with(prefix) && retained.ends_with(expected)
}

fn test_encode_append_preserves_options_and_values() {
	for text in ['', 'plain ASCII', '"\\\n\r\t\b\f\x00', 'مرحبا é 😀', 'x'.repeat(8193)]! {
		value := AppendRecord{
			text:     text
			number:   u64(18446744073709551615)
			items:    [1, -2, 3]
			optional: 'present'
			kind:     .second
			created:  time.unix(1700000000)
			raw:      '{"nested":[true,null]}'
		}
		append_matches(value, EncoderOptions{})
		append_matches(value, EncoderOptions{ escape_unicode: true, time_as_unix: true })
		append_matches(value, EncoderOptions{ prettify: true, indent_string: '--', newline_string: '\r\n' })
		append_matches(value, EncoderOptions{ prettify: true, legacy_layout: true, enum_as_int: true })
	}
	append_matches([1, 2, 3]!, EncoderOptions{})
	append_matches({
		'empty':   []string{}
		'unicode': ['é', '😀']
	}, EncoderOptions{ escape_unicode: true })
	append_matches(null, EncoderOptions{})
}

fn append_output_matches(output []u8, expected string) bool {
	if output.len != expected.len {
		return false
	}
	// The matching lengths bound the read from both buffers.
	return output.len == 0 || unsafe { vmemcmp(output.data, expected.str, output.len) == 0 }
}

fn append_output_matches_parts(output []u8, parts []string) bool {
	mut offset := 0
	for part in parts {
		if part.len > output.len - offset {
			return false
		}
		// Compare the bounded range without taking a slice of the buffer before appending again.
		if part.len > 0 && unsafe { vmemcmp(&u8(output.data) + offset, part.str, part.len) != 0 } {
			return false
		}
		offset += part.len
	}
	return offset == output.len
}

fn test_encode_append_reuses_capacity_and_grows_without_corrupting_prefix() {
	mut output := []u8{cap: 32768}
	initial := output.data
	for i in 0 .. 100 {
		output.clear()
		encode_append('message ${i}', mut output)
		assert append_output_matches(output, encode('message ${i}'))
		assert output.data == initial
	}
	output.clear()
	prefix := 'kept:'
	output << prefix.bytes()
	block := 'é😀"\\'.repeat(100)
	large := block.repeat(100)
	encode_append(large, mut output, escape_unicode: true)
	expected := encode(large, escape_unicode: true)
	assert append_output_matches_parts(output, [prefix, expected])
	encode_append(42, mut output)
	assert append_output_matches_parts(output, [prefix, expected, '42'])
}

type SortedStringMap = map[string]int
type SortedIntegerKey = int
type SortedStringKey = string

enum SortedEnumKey {
	zebra
	apple
}

struct SortedMapHolder {
	values map[string]int
}

fn test_encode_map_sorts_string_keys() {
	value := {
		'b': 1
		'a': 2
	}
	expected := '{"a":2,"b":1}'
	assert encode(value) == expected
	assert encode({
		'a': 2
		'b': 1
	}) == expected
	assert encode(SortedStringMap(value)) == expected
	assert encode(SortedMapHolder{value}) == '{"values":${expected}}'
	assert encode([value]) == '[${expected}]'
	assert encode(&value) == expected
	mut output := 'prefix:'.bytes()
	encode_append(value, mut output)
	assert output.bytestr() == 'prefix:' + expected
	mut encoder := Encoder{}
	encoder.encode_map(value)
	assert encoder.output.bytestr() == expected
	assert encode(map[string]int{}) == '{}'
}

fn test_encode_map_sorts_converted_keys_lexically() {
	assert encode({
		2:  'two'
		10: 'ten'
		-1: 'minus'
	}) == '{"-1":"minus","10":"ten","2":"two"}'
	assert encode({
		u64(2):  2
		u64(10): 10
	}) == '{"10":10,"2":2}'
	assert encode({
		SortedIntegerKey(2):  2
		SortedIntegerKey(10): 10
	}) == '{"10":10,"2":2}'
	assert encode({
		SortedStringKey('z'): 1
		SortedStringKey('a'): 2
	}) == '{"a":2,"z":1}'
	assert encode({
		SortedEnumKey.zebra: 1
		SortedEnumKey.apple: 2
	}) == '{"apple":2,"zebra":1}'
}

fn test_encode_any_and_nested_maps_sort_keys() {
	value := Any({
		'b': Any(1)
		'a': Any(2)
	})
	assert encode(value) == '{"a":2,"b":1}'
	assert value.json_str() == '{"a":2,"b":1}'
	assert encode({
		'z': {
			'b': 1
			'a': 2
		}
		'a': {
			'd': 3
			'c': 4
		}
	}) == '{"a":{"c":4,"d":3},"z":{"a":2,"b":1}}'
	assert encode(Any({
		'z': value
		'a': Any({
			'd': Any(3)
			'c': Any(4)
		})
	})) == '{"a":{"c":4,"d":3},"z":{"a":2,"b":1}}'
}

fn test_encode_map_sorts_before_escaping_keys() {
	value := {
		'a':  1
		'\n': 2
		'"':  3
		'é':  4
	}
	assert encode(value) == r'{"\n":2,"\"":3,"a":1,"é":4}'
	assert encode(value, escape_unicode: true) == r'{"\n":2,"\"":3,"a":1,"\u00e9":4}'
	assert encode({
		'b': 1
		'a': 2
	}, prettify: true, indent_string: '  ') == '{\n  "a": 2,\n  "b": 1\n}'
	assert encode({
		'b': 1
		'a': 2
	}, prettify: true, legacy_layout: true) == '{\n\t"a":\t2,\n\t"b":\t1\n}'
}

fn test_encode_map_preserves_owned_keys_after_reuse() {
	first := 'a'.repeat(64) + '1'
	second := 'b'.repeat(64) + '2'
	third := 'c'.repeat(64) + '3'
	mut values := map[string]int{}
	values[first] = 0
	values[second] = 20
	for i in 0 .. 32 {
		assert encode(values) == '{"${first}":${i},"${second}":20}'
		assert values[first] == i
		assert values[second] == 20
		values[first] = i + 1
	}
	values.delete(second)
	values[third] = 30
	assert encode(values) == '{"${first}":32,"${third}":30}'
	assert values[first] == 32
	assert values[third] == 30
	values.clear()
	values[second] = 99
	assert encode(values) == '{"${second}":99}'
	assert values[second] == 99
}

struct KeyPlain {
	name     string @[json: 'n']
	count    int
	unused   string @[skip]
	optional ?string
	blank    string @[omitempty]
}

struct KeyNested {
	item  KeyPlain
	items []KeyPlain
}

struct KeyBase {
	name string
	x    int
}

struct KeyMiddle {
	KeyBase
	name string
}

struct KeyOuter {
	KeyMiddle
	x    int
	name string
}

type KeyVariant = KeyPlain | KeyOuter

struct KeyDuplicate {
	a int @[json: 'same']
	b int @[json: 'same']
}

fn test_key_tracking_plain_nested_and_renamed_fields() {
	value := KeyPlain{ name: 'hello', count: 42, unused: 'hidden' }
	assert encode(value) == '{"n":"hello","count":42}'
	assert encode(KeyNested{ item: value, items: [value] }) == '{"item":{"n":"hello","count":42},"items":[{"n":"hello","count":42}]}'
	assert encode(value, prettify: true) == '{\n    "n": "hello",\n    "count": 42\n}'
	assert encode(value, prettify: true, legacy_layout: true) == '{\n\t"n":\t"hello",\n\t"count":\t42\n}'
	assert encode(KeyDuplicate{ a: 1, b: 2 }) == '{"same":1,"same":2}'
}

fn test_key_tracking_embedded_collision_and_sum_variants() {
	value := KeyOuter{
		KeyMiddle: KeyMiddle{ KeyBase: KeyBase{ name: 'base', x: 1 }, name: 'middle' }
		x:         2
		name:      'outer'
	}
	expected := '{"KeyMiddle.KeyBase.name":"base","KeyMiddle.KeyBase.x":1,"KeyMiddle.name":"middle","x":2,"name":"outer"}'
	assert encode(value) == expected
	assert decode[KeyOuter](expected)! == value
	variant := KeyVariant(value)
	assert encode(variant) == expected[..expected.len - 1] + ',"_type":"KeyOuter"}'
	plain := KeyVariant(KeyPlain{ name: 'v', count: 3 })
	assert encode(plain) == '{"n":"v","count":3,"_type":"KeyPlain"}'
}

type FormatFloatAlias = f64

struct FormatFloatHolder {
	value f64
}

fn assert_float_encoding[T](value T, expected string) {
	assert encode(value) == expected
	assert encode(Any(value)) == expected
	mut output := 'prefix:'.bytes()
	encode_append(value, mut output)
	assert output.bytestr() == 'prefix:' + expected
}

fn test_float_notation_cutoffs() {
	for value, expected in {
		f64(0):               '0'
		1e-7:                 '1e-7'
		1e-6:                 '0.000001'
		1e-5:                 '0.00001'
		1e-4:                 '0.0001'
		1e6:                  '1000000'
		1.234567890123456e10: '12345678901.23456'
		1e20:                 '100000000000000000000'
		1e21:                 '1e+21'
		1e100:                '1e+100'
		1e-100:               '1e-100'
	} {
		assert_float_encoding(value, expected)
		if value != 0 {
			assert_float_encoding(-value, '-' + expected)
		}
	}
	assert encode(FormatFloatAlias(1e20)) == '100000000000000000000'
	assert encode(FormatFloatHolder{1e6}) == '{"value":1000000}'
	assert encode([f64(1e-6), 1e-7, 1e20, 1e21]) == '[0.000001,1e-7,100000000000000000000,1e+21]'
}

fn test_f32_notation_cutoffs() {
	for value, expected in {
		f32(0):    '0'
		f32(1e-7): '1e-7'
		f32(1e-6): '0.000001'
		f32(1e6):  '1000000'
		f32(1e20): '100000000000000000000'
		f32(1e21): '1e+21'
	} {
		assert_float_encoding(value, expected)
		if value != 0 {
			assert_float_encoding(-value, '-' + expected)
		}
	}
}

fn test_float_notation_preserves_round_trip_and_special_values() {
	for value in [math.nextafter(1e-6, 0), 1e-6, math.nextafter(1e-6, 1), math.nextafter(1e21, 0),
		1e21, math.nextafter(1e21, math.inf(1)), math.f64_from_bits(1),
		math.f64_from_bits(0x7fefffffffffffff)] {
		text := encode(value)
		assert math.f64_bits(decode[f64](text)!) == math.f64_bits(value)
	}
	assert encode(math.f64_from_bits(0x8000000000000000)) == '-0'
	assert encode(math.f32_from_bits(0x80000000)) == '-0'
	assert encode(math.nan()) == 'null'
	assert encode(math.inf(1)) == 'null'
	assert encode(math.inf(-1)) == 'null'
	// JSON formatting does not change ordinary float display.
	assert f64(1e6).str() == '1e+06'
	assert f32(1e-7).str() == '1e-07'
}
