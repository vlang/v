module json2

import math
import strings as strutil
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
type LargeSortedStringKey = string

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

fn test_encode_map_sorts_large_maps_and_option_values() {
	mut string_values := map[string]int{}
	mut alias_values := map[LargeSortedStringKey]int{}
	mut option_values := map[int]?int{}
	for i in 0 .. 128 {
		string_values['k${128 - i:03}'] = i
		option_values[i * 3] = if i % 2 == 0 { ?int(none) } else { ?int(i) }
	}
	for i in 0 .. 64 {
		alias_values[LargeSortedStringKey('${63 - i:03}')] = i
	}
	mut expected_string := '{'
	mut string_names := string_values.keys()
	string_names.sort()
	for i, name in string_names {
		if i > 0 {
			expected_string += ','
		}
		expected_string += '"${name}":${string_values[name]}'
	}
	expected_string += '}'
	mut expected_alias := '{'
	for i in 0 .. 64 {
		if i > 0 {
			expected_alias += ','
		}
		expected_alias += '"${i:03}":${63 - i}'
	}
	expected_alias += '}'
	mut expected_option := '{'
	mut option_names := []string{cap: option_values.len}
	for key in option_values.keys() {
		option_names << '${key}'
	}
	option_names.sort()
	for i, name in option_names {
		if i > 0 {
			expected_option += ','
		}
		if value := option_values[name.int()] {
			expected_option += '"${name}":${value}'
		} else {
			expected_option += '"${name}":null'
		}
	}
	expected_option += '}'
	for _ in 0 .. 3 {
		assert encode(string_values) == expected_string
		assert encode(alias_values) == expected_alias
		assert encode(option_values) == expected_option
	}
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
		math.f64_from_bits(0x7fefffffffffffff)]! {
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

const truncated_nested_inputs = ['[0', '[12', '[true', '[false', '[null', '["text"', '[[1]', '[[]',
	'[{}', '{"a":0', '{"a":12', '{"a":true', '{"a":null', '{"a":"text"', '{"a":{}', '{"a":[1]',
	'{"a":{"b":2}', '[{"a":[1]}']!

fn test_truncated_nested_values_require_their_parent_delimiters() {
	for input in truncated_nested_inputs {
		mut rejected := false
		decode[Any](input) or { rejected = true }
		assert rejected, input
	}
}

const complete_nested_inputs = ['[0]', '[12]', '[true]', '[false]', '[null]', '["text"]', '[[1]]',
	'[[]]', '[{}]', '{"a":0}', '{"a":12}', '{"a":true}', '{"a":null}', '{"a":"text"}', '{"a":{}}',
	'{"a":[1]}', '{"a":{"b":2}}', '[{"a":[1]}]']!

fn test_nested_values_with_distinct_parent_delimiters_remain_valid() ! {
	for input in complete_nested_inputs {
		_ := decode[Any](input)!
	}
}

const diagnostic_prefixes = ['', '\n', 'previous line\n', 'long previous line '.repeat(4) + '\n']!
const diagnostic_tabs = ['\t'.repeat(7), '\t'.repeat(8), '\t'.repeat(16), '\t'.repeat(64)]!

const unescaped_control_char_inputs = ['"a\tb"', '"a\nb"', '"a\rb"', '"a\x00b"', '"a\x1fb"']!

fn test_decode_rejects_unescaped_control_characters_in_strings() {
	for i, input in unescaped_control_char_inputs {
		mut err_msg := ''
		_ := decode[string](input) or {
			err_msg = err.msg()
			''
		}
		assert err_msg.contains('unescaped control character in string'), 'input ${i}: ${err_msg}'
	}
	assert decode[string]('"a\\tb"')! == 'a\tb'
}

fn test_tab_expansion_cannot_make_syntax_error_context_start_negative() {
	for prefix in diagnostic_prefixes {
		for tabs in diagnostic_tabs {
			input := prefix + '"' + tabs
			mut decoder := Decoder{ json: input, checker_idx: prefix.len }
			mut rejected := false
			decoder.check_string() or {
				rejected = true
				if err is JsonDecodeError {
					assert err.message == 'Syntax: unescaped control character in string'
					assert err.line == if prefix == '' { 1 } else { 2 }
					assert !err.context.contains('previous line')
				}
			}
			assert rejected
		}
	}
}

const tab_error_prefixes = ['', '\n']!

fn test_decode_returns_errors_for_tab_heavy_malformed_and_mismatched_input() {
	tabs := '\t'.repeat(8)
	for prefix in tab_error_prefixes {
		mut syntax_rejected := false
		decode[Any](prefix + '"' + tabs) or { syntax_rejected = true }
		assert syntax_rejected
		mut type_rejected := false
		decode[int](prefix + tabs + '{}') or { type_rejected = true }
		assert type_rejected
	}
}

fn test_tab_expansion_cannot_make_decode_error_context_start_negative() {
	for prefix in diagnostic_prefixes {
		// Leading non-whitespace would be a syntax error; position the decoder directly
		// after it to exercise the decoding diagnostic independently.
		for tabs in diagnostic_tabs {
			input := prefix + tabs + '{}'
			mut decoder := Decoder{
				json:        input
				values_info: [ValueInfo{ position: input.len - 2, length: 2, value_kind: .object }]
			}
			mut rejected := false
			decoder.decode_error('expected number') or {
				rejected = true
				if err is JsonDecodeError {
					assert err.line == if prefix == '' { 1 } else { 2 }
					assert !err.context.contains('previous line')
				}
			}
			assert rejected
		}
	}
}

// These tests guard against a regression to the stack-overflow abort of the
// checker pass: before max_nesting_depth, deeply nested input killed the
// whole process (`V panic: stack overflow`) at a few thousand `[`/`{` in a
// row instead of returning an error.

fn assert_parser_accepts_typed_input(text string) {
	if _ := decode[int](text, DecoderOptions{}) {
		assert false, 'container input must not decode as a number'
	} else {
		assert err is JsonDecodeError
		assert !err.msg().contains('maximum nesting depth')
	}
}

fn assert_standard_parser_depth_error(text string, character int) {
	if _ := decode[int](text, DecoderOptions{}) {
		assert false, 'expected standard JSON over the parser limit to return an error'
	} else {
		assert err is JsonDecodeError
		decode_error := err as JsonDecodeError
		assert decode_error.line == 1
		assert decode_error.character == character
	}
}

const over_limit_array = strutil.repeat(`[`, max_nesting_depth + 1) + strutil.repeat(`]`, max_nesting_depth + 1)

fn test_nesting_at_max_nesting_depth_still_parses() {
	arr := '['.repeat(max_nesting_depth) + ']'.repeat(max_nesting_depth)
	assert_parser_accepts_typed_input(arr)

	obj := '{"a":'.repeat(max_nesting_depth) + '0' + '}'.repeat(max_nesting_depth)
	assert_parser_accepts_typed_input(obj)
}

fn test_nesting_over_max_nesting_depth_errors_instead_of_crashing() {
	assert_standard_parser_depth_error(over_limit_array, max_nesting_depth + 1)

	obj_bad := '{"a":'.repeat(max_nesting_depth + 1) + '0' + strutil.repeat(`}`, max_nesting_depth + 1)
	if _ := decode[int](obj_bad, DecoderOptions{}) {
		assert false
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
}

// nested values inside a document guarded on either side, deepest last
fn test_deeply_nested_value_inside_a_document_is_rejected() {
	prefix := '{"key": [1, 2, '
	suffix := ', 3]}'
	doc := prefix + over_limit_array + suffix
	if _ := decode[int](doc, DecoderOptions{}) {
		assert false
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
}

// mixed_nesting_string alternates array and object containers so the shared
// counter counts both forms in one chain.
fn mixed_nesting_string(levels int, object_start string) string {
	if levels <= 0 {
		return '0'
	}
	// Each pair wraps an object in an array. An odd level adds an innermost array.
	pairs := levels / 2
	center := if levels % 2 == 0 { '0' } else { '[0]' }
	return ('[' + object_start).repeat(pairs) + center + '}]'.repeat(pairs)
}

fn test_mixed_array_and_object_nesting_at_both_boundaries() {
	assert_parser_accepts_typed_input(mixed_nesting_string(max_nesting_depth, '{"k":'))

	if _ := decode[int](mixed_nesting_string(max_nesting_depth + 1, '{"k":'), DecoderOptions{}) {
		assert false
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
}

// sibling containers sit at the same level: the deferred decrements must return
// the counter between siblings, or every sibling after the first would be
// rejected. Each of the three reaches exactly max_nesting_depth.
fn test_sibling_containers_do_not_accumulate_depth() {
	sub := strutil.repeat(`[`, max_nesting_depth - 1) + '0' + strutil.repeat(`]`, max_nesting_depth - 1)
	assert_parser_accepts_typed_input('[${sub},${sub},${sub}]')
}

// a bounded nesting error must not poison the reused buffer of decode_reuse
fn test_decode_reuse_recovers_after_a_depth_error() {
	mut buffer := DecodeBuffer{}
	over := mixed_nesting_string(max_nesting_depth + 1, '{"k":')
	if _ := decode_reuse[int](over, mut buffer, DecoderOptions{}) {
		assert false
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
	shallow := '{"a":[1,{"b":[0]}]}'
	norm := decode_reuse[Any](shallow, mut buffer, DecoderOptions{}) or {
		panic('a reused buffer must recover after a bounded error: ${err.msg()}')
	}
	assert norm.str().replace(' ', '') == shallow
}

fn nested_any_array(levels int) string {
	return strutil.repeat(`[`, levels) + '0' + strutil.repeat(`]`, levels)
}

fn nested_any_object(levels int) string {
	return '{"key":'.repeat(levels) + '0' + strutil.repeat(`}`, levels)
}

const over_any_limit_array = nested_any_array(max_any_nesting_depth + 1)

fn commented_any_array(levels int) string {
	return '[/* nested */'.repeat(levels) + '0' + ',]'.repeat(levels)
}

fn assert_any_depth_error[T](text string, options DecoderOptions, character int) {
	if _ := decode[T](text, options) {
		assert false, 'expected dynamic Any nesting over the limit to return an error'
	} else {
		assert err is JsonDecodeError
		decode_error := err as JsonDecodeError
		assert decode_error.message.contains('maximum nesting depth for dynamic Any values')
		assert decode_error.line == 1
		assert decode_error.character == character
	}
}

fn assert_any_depth_error_json5[T](text string, character int) {
	if _ := decode_json5[T](text) {
		assert false, 'expected dynamic Any nesting over the limit to return an error'
	} else {
		assert err is JsonDecodeError
		decode_error := err as JsonDecodeError
		assert decode_error.message.contains('maximum nesting depth for dynamic Any values')
		assert decode_error.line == 1
		assert decode_error.character == character
	}
}

fn test_dynamic_any_nesting_at_max_depth_is_accepted() {
	arrays := nested_any_array(max_any_nesting_depth)
	assert decode[Any](arrays)! is []Any
	assert decode_json5[Any](arrays)! is []Any
	objects := nested_any_object(max_any_nesting_depth)
	assert decode[Any](objects)! is map[string]Any
	assert decode_json5[Any](objects)! is map[string]Any
	mixed := mixed_nesting_string(max_any_nesting_depth, '{"key":')
	assert decode[Any](mixed)! is []Any
	assert decode_json5[Any](mixed)! is []Any
}

fn test_dynamic_any_nesting_over_max_depth_returns_positioned_error() {
	depth := max_any_nesting_depth + 1
	assert_any_depth_error[Any](over_any_limit_array, DecoderOptions{}, depth)
	assert_any_depth_error_json5[Any](over_any_limit_array, depth)
	objects := nested_any_object(depth)
	object_error_character := max_any_nesting_depth * '{"key":'.len + 1
	assert_any_depth_error[Any](objects, DecoderOptions{}, object_error_character)
	assert_any_depth_error_json5[Any](objects, object_error_character)
	mixed := mixed_nesting_string(depth, '{"key":')
	mixed_error_character := max_any_nesting_depth / 2 * ('['.len + '{"key":'.len) + 1
	assert_any_depth_error[Any](mixed, DecoderOptions{}, mixed_error_character)
	assert_any_depth_error_json5[Any](mixed, mixed_error_character)
}

fn test_sibling_dynamic_any_containers_do_not_accumulate_depth() {
	sub := nested_any_array(max_any_nesting_depth - 1)
	text := '[${sub}, ${sub}]'
	assert decode[Any](text)! is []Any
	assert decode_json5[Any](text)! is []Any
}

fn test_dynamic_any_depth_is_shared_by_any_elements_and_parser_entrypoints() {
	// The typed outer array is outside the Any subtree; its Any element can contain
	// up to max_any_nesting_depth additional containers.
	decoded := decode_json5[[]Any](over_any_limit_array)!
	assert decoded.len == 1
	assert_any_depth_error_json5[[]Any](nested_any_array(max_any_nesting_depth + 2),
		max_any_nesting_depth + 2)

	max_input := nested_any_array(max_any_nesting_depth)
	assert parse(max_input, json5: true)! is []Any
	assert parse_text(max_input, json5: true)!.root is []Any

	too_deep := over_any_limit_array
	if _ := parse(too_deep, json5: true) {
		assert false, 'expected parse to reject deep dynamic Any values'
	} else {
		assert err is JsonDecodeError
		decode_error := err as JsonDecodeError
		assert decode_error.character == max_any_nesting_depth + 1
	}
	if _ := parse_text(too_deep, json5: true) {
		assert false, 'expected parse_text to reject deep dynamic Any values'
	} else {
		assert err is JsonDecodeError
		decode_error := err as JsonDecodeError
		assert decode_error.character == max_any_nesting_depth + 1
	}
}

fn test_dynamic_any_depth_comments_do_not_change_the_container_limit() {
	text := commented_any_array(max_any_nesting_depth)
	assert decode_json5[Any](text)! is []Any

	too_deep := commented_any_array(max_any_nesting_depth + 1)
	if _ := decode_json5[Any](too_deep) {
		assert false, 'expected comments not to bypass the dynamic Any depth limit'
	} else {
		assert err is JsonDecodeError
		decode_error := err as JsonDecodeError
		expected_character := max_any_nesting_depth * ('['.len + '/* nested */'.len) + 1
		assert decode_error.character == expected_character
	}
}

fn test_dynamic_any_depth_error_does_not_poison_reused_buffer() {
	mut buffer := DecodeBuffer{}
	too_deep := over_any_limit_array
	if _ := decode_reuse[Any](too_deep, mut buffer, json5: true) {
		assert false, 'expected reused decode to reject deep dynamic Any values'
	} else {
		assert err is JsonDecodeError
		decode_error := err as JsonDecodeError
		assert decode_error.character == max_any_nesting_depth + 1
	}
	value := decode_reuse[Any]('{key: [1]}', mut buffer, json5: true)!
	assert value is map[string]Any
}

const scratch_array_sizes = [0, 1, 7, 8, 9, 31, 32, 33, 1024]!

fn test_decode_scratch_storage_spills_and_releases_on_errors() {
	for count in scratch_array_sizes {
		values := []string{len: count, init: '"entry"'}
		source := '[' + values.join(',') + ']'
		decoded := decode[[]string](source)!
		assert decoded == []string{len: count, init: 'entry'}
		invalid := source[..source.len - 1] + ',]'
		if _ := decode[[]string](invalid) {
			assert false, invalid
		}
		assert decode[string]('"after error"')! == 'after error'
	}
}

fn repeated_json_array(value string, count int) string {
	if count == 0 {
		return '[]'
	}
	remaining := ',${value}'.repeat(count - 1)
	return '[${value}${remaining}]'
}

fn test_flat_metadata_survives_growth_and_tracks_nested_spans() {
	document_count := 2048
	document := '{"name":"entry","items":[true,false,null]}'
	source := repeated_json_array(document, document_count)
	mut decoder := Decoder{ json: source }
	decoder.check_json_format()!
	assert decoder.values_info.len == 1 + 8 * document_count
	assert decoder.values_info[0].length == source.len
	assert decoder.values_info[1].length == document.len
	assert decoder.next_value(1) == 9
	assert decoder.next_value(5) == 9
	assert decoder.next_value(0) == decoder.values_info.len
	expected := [
		ValueKind.array,
		.object,
		.string,
		.string,
		.string,
		.array,
		.boolean,
		.boolean,
		.null,
	]
	for index, kind in expected {
		assert decoder.values_info[index].value_kind == kind
	}
	for value in decoder.values_info {
		assert value.length > 0
		assert value.position + value.length <= source.len
	}
	decoded := decode[Any](source)!
	// Encoding sorts object names lexically; metadata still follows input order.
	canonical := '{"items":[true,false,null],"name":"entry"}'
	assert encode(decoded) == repeated_json_array(canonical, document_count)
}

fn test_flat_metadata_discriminator_skips_nested_values() {
	source := '{"nested":{"_type":"Wrong"},"_type":"Right"}'
	mut decoder := Decoder{ json: source }
	decoder.check_json_format()!
	index := decoder.get_sumtype_type_field_idx(0)
	assert index < decoder.values_info.len
	assert decoder.decode_string_value(decoder.values_info[index])! == 'Right'
	decoder.skip_current_value()
	assert decoder.current_idx == decoder.values_info.len
}

fn test_decoded_values_own_borrowed_input_fragments() {
	mut source := '{"key":42,"escaped\\tkey":"a\\tb","plain":"text"}'.clone()
	decoded := decode[map[string]Any](source)!
	unsafe { source.free() }
	assert (decoded['key'] or { panic('missing key') }) == Any(f64(42))
	assert (decoded['escaped\tkey'] or { panic('missing key') }) == Any('a\tb')
	assert (decoded['plain'] or { panic('missing key') }) == Any('text')
}

fn test_escaped_strings_survive_scratch_release() {
	inputs := ['"plain"', '"line\\nend"', '"\\u4e16\\u754c"', '"\\uD83D\\uDE00"']
	expected := ['plain', 'line\nend', '世界', '😀']
	mut actual := []string{}
	for input in inputs {
		mut source := input.clone()
		actual << decode[string](source)!
		unsafe { source.free() }
	}
	for _ in 0 .. 100 {
		assert decode[string]('"replacement\\ntext"')! == 'replacement\ntext'
	}
	assert actual == expected
}

fn test_encoded_output_survives_builder_release_and_reuse() {
	item := 'text\n世界'.repeat(1024)
	values := [item, item, item]
	first := encode(values)
	other := ['other'.repeat(8192)]
	second := encode(other)
	assert decode[[]string](first)! == values
	assert decode[[]string](second)! == other
}

fn test_integer_encoding_preserves_signed_and_unsigned_limits() {
	signed := [i64(-9223372036854775807) - 1, -1, 0, 9223372036854775807]
	unsigned := [u64(0), 9223372036854775808, 18446744073709551615]
	expected_signed := '[-9223372036854775808,-1,0,9223372036854775807]'
	expected_unsigned := '[0,9223372036854775808,18446744073709551615]'
	assert encode(signed) == expected_signed
	assert encode(unsigned) == expected_unsigned
	assert decode[[]i64](expected_signed)! == signed
	assert decode[[]u64](expected_unsigned)! == unsigned
}

fn test_decoded_array_supports_slices_after_growth() {
	source := repeated_json_array('42', 4096)
	mut decoded := decode[[]Any](source)!
	prefix := unsafe { decoded[..2] }
	assert prefix.data == decoded.data
	for _ in 0 .. 8192 {
		decoded << Any('later')
	}
	assert prefix == [Any(f64(42)), Any(f64(42))]
	assert decoded.len == 12288
	assert decoded.last() == Any('later')
}

struct ArrayDefault {
mut:
	value int            = 42
	name  string         = 'default'
	items []int          = [1]
	table map[string]int = {
		'count': 1
	}
}

fn test_array_storage_preserves_element_defaults() {
	mut values := decode[[]ArrayDefault]('[{}, {"value":7}]')!
	assert values == [ArrayDefault{}, ArrayDefault{ value: 7 }]
	values[0].items << 2
	values[0].table['count'] = 2
	assert values[1].items == [1]
	assert values[1].table['count'] == 1
	assert decode[[][]int]('[[],[1,2],[],[3]]')! == [[], [1, 2], [], [3]]
	assert decode[[]?int]('[null,7,null]')! == [?int(none), ?int(7), ?int(none)]
	assert decode[[]Any]('[]')!.len == 0
}

fn test_container_counts_and_skips_match_nested_boundaries() {
	source := '[{},[],{"a":[1,{"b":[]}]},true,null,"[}"]'
	mut decoder := Decoder{ json: source }
	decoder.check_json_format()!
	expected := [1, 2, 3, 10, 11, 12]
	mut next := 1
	for index in expected {
		assert next == index
		next = decoder.next_value(next)
	}
	assert next == decoder.values_info.len
	assert decoder.container_len(0) == 6
	assert decoder.container_len(1) == 0
	assert decoder.container_len(2) == 0
	assert decoder.container_len(3) == 1
	assert decoder.container_len(5) == 2
	assert decoder.next_value(0) == decoder.values_info.len
}

const additional_map_keys = ['c', 'd', 'e', 'f', 'g', 'h', 'i']!

fn test_reserved_maps_keep_duplicates_and_allow_later_mutation() {
	mut values := decode[map[string]Any]('{"a":1,"a":2,"b":[3]}')!
	assert values.len == 2
	assert (values['a'] or { panic('missing key') }) == Any(f64(2))
	for key in additional_map_keys {
		values[key] = key
	}
	values.delete('a')
	values['j'] = 'j'
	assert values.len == 9
	assert (values['j'] or { panic('missing key') }) == Any('j')
	assert (values['b'] or { panic('missing key') }) == Any([Any(f64(3))])
}

type StorageIntegerKey = int
type StorageStringKey = string

fn test_decoded_map_keys_follow_the_declared_type() {
	integers := decode[map[int]string]('{"42":"answer","-7":"negative"}')!
	assert integers[42] == 'answer'
	assert integers[-7] == 'negative'
	unsigned := decode[map[u64]int]('{"18446744073709551615":7}')!
	assert unsigned[u64(18446744073709551615)] == 7
	aliases := decode[map[StorageIntegerKey]int]('{"3":5}')!
	assert aliases[StorageIntegerKey(3)] == 5
	strings := decode[map[StorageStringKey]int]('{"name":9}')!
	assert strings[StorageStringKey('name')] == 9
	runes := decode[map[rune]int]('{"a":11,"世":13,"🙂":17,"1":19}')!
	assert runes[`a`] == 11
	assert runes[`世`] == 13
	assert runes[`🙂`] == 17
	assert runes[`1`] == 19
	assert decode[map[rune]int](encode(runes))! == runes
	values := decode[map[int]?int]('{"2":null,"3":4}')!
	assert values[2] == none
	assert values[3] == ?int(4)
}

fn test_decoded_map_keys_reject_out_of_range_and_multiple_runes() {
	if _ := decode[map[u8]int]('{"256":1}') {
		assert false
	}
	if _ := decode[map[rune]int]('{"ab":1}') {
		assert false
	}
}

struct ReuseIncoming {
	kind  string @[json: 'type']
	to    int
	text  string
	nonce string
}

struct ReuseOptional {
	name  string = 'default'
	count ?int
	items []string
}

fn reuse_matches[T](input string, mut buffer DecodeBuffer, options DecoderOptions) {
	mut expected_error := ''
	expected := decode[T](input, options) or {
		expected_error = err.msg()
		T{}
	}
	mut actual_error := ''
	actual := decode_reuse[T](input, mut buffer, options) or {
		actual_error = err.msg()
		T{}
	}
	assert actual_error == expected_error
	if expected_error == '' {
		assert encode(actual) == encode(expected)
	}
}

const reuse_strict_modes = [false, true]!
const reuse_incoming_inputs = [
	'{"type":"send","to":2,"text":"hello","nonce":"a"}',
	'{"text":"مرحبا é 😀","to":"2","type":"send"}',
	'{"te\\u0078t":"\\u00e9\\ud83d\\ude00","to":2}',
	'{"text":null,"to":null}',
	'{}',
	'null',
	'[]',
	'true',
	'"string"',
	'{"unknown":[{"nested":[null,true,1.25e-3]}],"text":"ok"}',
	'{"type":"ping","type":"send","to":2,"text":"duplicate"}',
	'',
	' ',
	'{',
	'{"text":',
	'{"text":"bad\\x"}',
	'{"text":"\\u12"}',
	'{"to":1e1000}',
	'{"to":1.5}',
	'{"text":"unterminated}',
	'{"text":false}',
	'{"to":2} trailing',
	'{"to":2,}',
]!
const reuse_optional_inputs = ['{"count":3,"items":["a","é"]}', '{"count":null}', '{}',
	'{"name":null,"items":null}', '{"count":"3"}', '{"count":{}}']!
const reuse_int_array_inputs = ['[]', '[1,2,3]', '["4",null,6]', '[1,', 'null', '{}']!
const reuse_map_inputs = ['{}', '{"a":[1,2],"b":[]}', '{"a":null}', '{"a":[1,]}']!
const reuse_fixed_array_inputs = ['[1,2]', '[]', '[1,2,3]', 'null', '[1,"2"]']!

fn test_decode_reuse_matches_values_options_and_errors() {
	mut buffer := DecodeBuffer{}
	for strict in reuse_strict_modes {
		options := DecoderOptions{ strict: strict }
		for input in reuse_incoming_inputs {
			reuse_matches[ReuseIncoming](input, mut buffer, options)
		}
		for input in reuse_optional_inputs {
			reuse_matches[ReuseOptional](input, mut buffer, options)
		}
		for input in reuse_int_array_inputs {
			reuse_matches[[]int](input, mut buffer, options)
		}
		for input in reuse_map_inputs {
			reuse_matches[map[string][]int](input, mut buffer, options)
		}
		for input in reuse_fixed_array_inputs {
			reuse_matches[[2]int](input, mut buffer, options)
		}
	}
}

const reuse_array_sizes = [0, 1, 15, 256, 4096, 3, 0, 1024, 1]!

fn test_decode_reuse_grows_recovers_and_preserves_returned_values() ! {
	mut buffer := DecodeBuffer{}
	retained := decode_reuse[ReuseIncoming]('{"text":"retained 😀","nonce":"old","to":2}', mut buffer)!
	for size in reuse_array_sizes {
		text := encode([]int{len: size, init: index})
		reuse_matches[[]int](text, mut buffer, DecoderOptions{})
		reuse_matches[[]int](text[..text.len - 1], mut buffer, DecoderOptions{})
		reuse_matches[ReuseIncoming]('{"text":"after error"}', mut buffer, DecoderOptions{})
	}
	assert retained.text == 'retained 😀' && retained.nonce == 'old' && retained.to == 2
	for _ in 0 .. 100 {
		_ := decode_reuse[[]int]('[1,2,3]', mut buffer)!
	}
	storage := buffer.values_info.data
	for _ in 0 .. 100 {
		assert decode_reuse[[]int]('[4,5,6]', mut buffer)! == [4, 5, 6]
		assert buffer.values_info.data == storage
	}
}

const reuse_source_documents = [
	'{"type":"send","to":2,"text":"héllo 😀","nonce":"x"}',
	'{"text":"\\\"\\\\\\n\\u1234","to":-12,"extra":[true,false,null,{}]}',
]!
const reuse_replacements = [`{`, `}`, `[`, `]`, `:`, `,`, `"`, `\\`, `0`, `x`, ` `]!

fn test_decode_reuse_differential_truncated_and_mutated_documents() {
	mut buffer := DecodeBuffer{}
	for source in reuse_source_documents {
		for end in 0 .. source.len + 1 {
			reuse_matches[ReuseIncoming](source[..end], mut buffer, DecoderOptions{})
		}
		mut bytes := source.bytes()
		for index in 0 .. source.len {
			for replacement in reuse_replacements {
				bytes[index] = replacement
				reuse_matches[ReuseIncoming](bytes.bytestr(), mut buffer, DecoderOptions{})
			}
			bytes[index] = source[index]
		}
	}
}

// checked_decoder returns a decoder for `json` after its check pass, which fills
// values_info. `room` is the number of values that values_info is allocated for.
fn checked_decoder(json string, room int) !Decoder {
	mut decoder := Decoder{
		json:        json
		values_info: []ValueInfo{cap: room}
	}
	decoder.check_json_format()!
	return decoder
}

// value_texts returns the JSON text of every value in values_info, in order.
fn value_texts(decoder Decoder) []string {
	mut texts := []string{cap: decoder.values_info.len}
	for value_info in decoder.values_info {
		texts << decoder.json[value_info.position..value_info.position + value_info.length]
	}
	return texts
}

fn test_values_are_stored_in_one_array_in_document_order() {
	json := '{"a": [1, {"b": null}], "c": "d", "e": true}'
	decoder := checked_decoder(json, value_count_bound(json))!
	assert value_texts(decoder) == [json, '"a"', '[1, {"b": null}]', '1', '{"b": null}', '"b"',
		'null', '"c"', '"d"', '"e"', 'true']
	assert decoder.values_info.map(it.value_kind) == [ValueKind.object, .string, .array, .number,
		.object, .string, .null, .string, .string, .string, .boolean]
}

const exact_bound_inputs = ['1', '"text"', 'null', '[1]', '[1, 2, 3]', '{"a": 1}',
	'{"a": [1, 2], "b": {"c": "d"}}', '[[[1]]]', ' [ 1 , 2 ] ']!

fn test_value_count_bound_is_exact_without_empty_containers() {
	for json in exact_bound_inputs {
		bound := value_count_bound(json)
		decoder := checked_decoder(json, bound)!
		assert decoder.values_info.len == bound, json
	}
}

const short_json_with_separators = ['"a,b:c[d{e"', '{"k,:[{": ",:[{"}', r'["\"", "\\", "\u005b"]',
	r'{"a\",\":": "b\\", "c": ",\\\",:"}', r'["\\\\", 1, "{\"a\":[1,2]}"]']!

fn test_value_count_bound_counts_separators_in_strings_of_short_json() {
	for json in short_json_with_separators {
		assert json.len < skip_strings_min_json_len
		bound := value_count_bound(json)
		decoder := checked_decoder(json, bound)!
		assert decoder.values_info.len <= bound, json
	}
}

fn test_value_count_bound_skips_strings_of_long_json() {
	segment := short_json_with_separators[..].join(',')
	repetitions := (skip_strings_min_json_len + segment.len - 1) / segment.len
	json := '[' + (segment + ',').repeat(repetitions - 1) + segment + ']'
	assert json.len >= skip_strings_min_json_len
	bound := value_count_bound(json)
	decoder := checked_decoder(json, bound)!
	assert decoder.values_info.len == bound
	// The root array plus 1, 3, 4, 5 and 4 values per segment.
	assert decoder.values_info.len == 1 + repetitions * 17
}

// naive_json_string_end is json_string_end, one byte at a time.
fn naive_json_string_end(json string, start int) int {
	mut i := start
	for i < json.len && json[i] != `"` {
		if json[i] == `\\` {
			i++
		}
		i++
	}
	return if i < json.len { i } else { json.len }
}

const string_end_specials = [r'\"', r'\\', r'\n', r'\u0022', r'\\\"', '"']!

fn test_json_string_end() {
	assert json_string_end('"abc"', 1) == 4
	assert json_string_end('""', 1) == 1
	assert json_string_end(r'"a\"b"', 1) == 5
	assert json_string_end(r'"a\\"', 1) == 4
	assert json_string_end('"abc', 1) == 4
	assert json_string_end(r'"abc\', 1) == 5
	assert json_string_end('"0123456789abcdef0123456789"x', 1) == 27
	// A `"`, an escape sequence and the end of the JSON, at every position of the 8
	// bytes that are skipped at a time.
	mut prefixes := [40]string{}
	mut suffixes := [40]string{}
	for len in 0 .. prefixes.len {
		plain := strutil.repeat(`x`, len)
		prefixes[len] = '"' + plain
		suffixes[len] = plain + '", "next"'
		closed := prefixes[len] + '", 1'
		assert json_string_end(closed, 1) == len + 1, closed
		assert json_string_end(prefixes[len], 1) == len + 1, 'not closed, len: ${len}'
	}
	// The truncated input depends only on the position and escape, not the suffix.
	for pos in 0 .. prefixes.len - 1 {
		for special in string_end_specials {
			truncated := prefixes[pos] + special
			for len in pos + 1 .. prefixes.len {
				json := truncated + suffixes[len - pos]
				assert json_string_end(json, 1) == naive_json_string_end(json, 1), json
				assert json_string_end(truncated, 1) == naive_json_string_end(truncated, 1), truncated
			}
		}
	}
}

fn test_word_has_byte() {
	for pos in 0 .. 8 {
		mut bytes := [u8(`a`), `b`, `c`, `d`, `e`, `f`, `g`, `h`]
		mut word := u64(0)
		unsafe { vmemcpy(&word, bytes.data, 8) }
		assert !word_has_byte(word, `"`)
		assert word_has_byte(word, `a` + u8(pos))
		bytes[pos] = `"`
		unsafe { vmemcpy(&word, bytes.data, 8) }
		assert word_has_byte(word, `"`), 'pos: ${pos}'
		assert !word_has_byte(word, `\\`), 'pos: ${pos}'
		// `#` is the byte after `"`, and `!` the one before it.
		assert !word_has_byte(word, `#`), 'pos: ${pos}'
		assert !word_has_byte(word, `!`), 'pos: ${pos}'
	}
	assert word_has_byte(0, 0)
	assert !word_has_byte(0x0101010101010101, 0)
	assert !word_has_byte(0x8080808080808080, 0)
	assert word_has_byte(0xffffffffffffffff, 0xff)
	assert !word_has_byte(0xffffffffffffffff, 0x7f)
}

const empty_container_inputs = ['[]', '{}', '[[], {}]', '{"a": {}}']!

fn test_value_count_bound_counts_a_value_too_many_for_an_empty_container() {
	// An empty array or object is the only JSON for which the bound is higher than the
	// number of values.
	for json in empty_container_inputs {
		bound := value_count_bound(json)
		decoder := checked_decoder(json, bound)!
		assert decoder.values_info.len < bound, json
		assert decoder.values_info.len > 0, json
	}
}

const invalid_checker_inputs = ['["a"', '[', '[[[[', '{"a"', '{"a":', '[1,', '[1 2', '{"a" 1}',
	'1 2', '[1,,2]', '{,}', '[}', '{]', '"open', 'tru', '-', '["open, [1, 2]', r'["a\", 1, 2]',
	r'["\q", 1, 2]', r'["\u12", 1, 2]', '[1 "a", 2, 3]', r'[1, \"a", 2, 3]', '["a"x, 1, 2]']!

fn test_invalid_json_is_an_error() {
	// The checker puts a value in values_info before it knows that the JSON is invalid.
	// It can then see more values than value_count_bound() made room for, as in `["a"`.
	for json in invalid_checker_inputs {
		if _ := decode[Any](json) {
			assert false, 'invalid JSON was decoded: `${json}`'
		}
	}
}

const initial_value_capacities = [0, 1, 2, 5]!

fn test_checker_grows_values_info_when_it_has_no_room() {
	json := '{"a": [1, {"b": null}], "c": "d", "e": true}'
	expected := checked_decoder(json, value_count_bound(json))!
	expected_texts := value_texts(expected)
	for room in initial_value_capacities {
		decoder := checked_decoder(json, room)!
		assert decoder.values_info.len == expected.values_info.len, 'room: ${room}'
		assert value_texts(decoder) == expected_texts, 'room: ${room}'
	}
}

fn test_skip_current_value_skips_the_values_nested_in_it() {
	json := '[{"a": [1, 2, {"b": 3}]}, "next", 5]'
	mut decoder := checked_decoder(json, value_count_bound(json))!
	// the first element of the root array
	decoder.current_idx = 1
	assert decoder.current_value().value_kind == .object
	decoder.skip_current_value()
	assert decoder.json[decoder.current_value().position..decoder.current_value().position +
		decoder.current_value().length] == '"next"'
	decoder.skip_current_value()
	assert decoder.current_value().value_kind == .number
	decoder.skip_current_value()
	// After the last value there is nothing left, and skipping stays there.
	assert decoder.current_idx == decoder.values_info.len
	assert !decoder.has_value(decoder.current_idx)
	decoder.skip_current_value()
	assert decoder.current_idx == decoder.values_info.len
	// Skipping the root skips everything.
	decoder.current_idx = 0
	decoder.skip_current_value()
	assert decoder.current_idx == decoder.values_info.len
}

fn test_has_value() {
	decoder := checked_decoder('[1, 2]', 3)!
	assert decoder.has_value(0)
	assert decoder.has_value(2)
	assert !decoder.has_value(3)
	assert !decoder.has_value(no_value_idx)
}

fn test_get_sumtype_type_field_idx() {
	json := '[{"a": {"_type": "Inner"}, "_type": "Outer"}, {"a": 1}, 5]'
	mut decoder := checked_decoder(json, value_count_bound(json))!
	// The object's own `_type` is found, not the one of the object nested in it.
	type_field_idx := decoder.get_sumtype_type_field_idx(1)
	assert decoder.has_value(type_field_idx)
	assert decoder.sumtype_type_field_matches(type_field_idx, 'Outer')
	assert !decoder.sumtype_type_field_matches(type_field_idx, 'Inner')
	inner_idx := decoder.get_sumtype_type_field_idx(3)
	assert decoder.sumtype_type_field_matches(inner_idx, 'Inner')
	// An object without a `_type`, a value that is not an object, and no value at all.
	assert decoder.values_info[8].value_kind == .object
	assert decoder.get_sumtype_type_field_idx(8) == no_value_idx
	assert decoder.get_sumtype_type_field_idx(decoder.values_info.len - 1) == no_value_idx
	assert decoder.get_sumtype_type_field_idx(decoder.values_info.len) == no_value_idx
	assert decoder.get_sumtype_type_field_idx(no_value_idx) == no_value_idx
	assert !decoder.sumtype_type_field_matches(no_value_idx, 'Outer')
}

struct BigItem {
	id   int
	name string
	tags []string
}

fn test_decode_big_array_with_skipped_values() {
	n := 20000
	mut builder := strutil.new_builder(n * 100)
	builder.write_u8(`[`)
	for i in 0 .. n {
		if i > 0 {
			builder.write_u8(`,`)
		}
		builder.write_string('{"skipped": {"deep": [1, [2, {"x": null}]]}, "id": ${i}, "name": "item ${i}", "tags": ["a", "b"]}')
	}
	builder.write_u8(`]`)
	json := builder.str()
	items := decode[[]BigItem](json)!
	assert items.len == n
	for i in [0, 1, n / 2, n - 1] {
		assert items[i].id == i
		assert items[i].name == 'item ${i}'
		assert items[i].tags == ['a', 'b']
	}
}
