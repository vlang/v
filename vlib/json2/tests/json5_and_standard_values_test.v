import os
import json2
import math

struct Inner {
	label string
	count int
}

struct Simple {
	name  string
	count int
	ratio f64
	flag  bool
}

struct Skipped {
	a int
	b int @[skip]
}

struct Renamed {
	name string @[json: 'real_name']
}

struct Embed {
	label string
}

struct WithEmbed {
	Embed
	name string
}

enum Mode {
	slow
	fast  @[json: 'fast']
}

struct Tagged {
	mode  Mode
	other string
}

struct IntWidths {
	u u8
	i i8
	b u8
	h u16
	w i64
	l u64
	x i64
}

struct WithAny {
	raw  json2.Any
	list []json2.Any
}

struct WithOption {
	present ?Inner
	absent  ?Inner
}

struct UpperString {
mut:
	value string
}

fn (mut u UpperString) from_json_string(raw string) ! {
	if raw == '' {
		return error('an empty string is not a name')
	}
	u.value = raw.to_upper()
}

struct HexNumber {
mut:
	value int
}

fn (mut h HexNumber) from_json_number(raw string) ! {
	digits := raw.trim_left('+-')
	if !digits.starts_with('0x') {
		return error('expected a hexadecimal literal, found `${raw}`')
	}
	mut value := 0
	for ch in digits[2..].runes() {
		value = value * 16 + int(ch - `0`)
	}
	h.value = value
}

struct CustomString {
	name UpperString
}

struct CustomNumber {
	n HexNumber
}

struct CustomWhole {
mut:
	value string
}

fn (mut c CustomWhole) from_json(v json2.Any) {
	c.value = v.as_map()['whatever'] or { json2.null }.str()
}

fn test_decode_simple_struct() {
	got := json2.decode_json5[Simple]('{ name: "V", count: 3, ratio: 1.5, flag: true }')!
	assert got == Simple{
		name:  'V'
		count: 3
		ratio: 1.5
		flag:  true
	}
}

fn test_decode_missing_keys_keep_defaults() {
	got := json2.decode_json5[Simple]('{ name: "V" }')!
	assert got.name == 'V'
	assert got.count == 0
	assert got.ratio == 0.0
	assert got.flag == false
}

fn test_decode_null_leaves_default() {
	got := json2.decode_json5[Simple]('{ name: null }')!
	assert got.name == ''
}

fn test_decode_unquoted_and_quoted_keys_mix() {
	got := json2.decode_json5[Simple]('{ "name": \'a\', \'count\': 2, /* c */ ratio: -0.25, }')!
	assert got.name == 'a'
	assert got.count == 2
	assert got.ratio == -0.25
}

fn test_decode_nested_struct() {
	got := json2.decode_json5[Inner]('{ label: "x", count: 1 }')!
	assert got.label == 'x'
	assert got.count == 1
}

fn test_decode_struct_error_on_non_object() {
	json2.decode_json5[Inner]('[1]') or {
		assert err.msg() != ''
		return
	}
	assert false, 'expected a type error'
}

fn test_decode_map() {
	got := json2.decode_json5[map[string]string]('{ a: "1", b: "2", }')!
	assert got == {
		'a': '1'
		'b': '2'
	}
}

fn test_decode_map_error_on_non_object() {
	json2.decode_json5[map[string]string]('[]') or {
		assert err.msg() != ''
		return
	}
	assert false, 'expected a type error'
}

fn test_decode_dynamic_array() {
	got := json2.decode_json5[[]int]('[1, 2, 3]')!
	assert got == [1, 2, 3]
}

fn test_decode_empty_array() {
	got := json2.decode_json5[[]string]('[]')!
	assert got.len == 0
}

fn test_decode_fixed_array_keeps_length() {
	got := json2.decode_json5[[2]int]('[1, 2]')!
	assert got == [1, 2]
	got2 := json2.decode_json5[[3]int]('[1]')!
	assert got2 == [1, 0, 0]
	json2.decode_json5[[2]int]('[1, 2, 3]') or {
		assert err.msg().contains('expected 2 elements but got 3')
		return
	}
	assert false
}

fn test_decode_array_of_structs() {
	got := json2.decode_json5[[]Inner]('[{ label: "a", count: 1 }, { label: "b", count: 2 }]')!
	assert got.len == 2
	assert got[0].label == 'a'
	assert got[1].count == 2
}

fn test_decode_nested_array() {
	got := json2.decode_json5[[][]int]('[[1, 2], [], [3]]')!
	assert got.len == 3
	assert got[0] == [1, 2]
	assert got[1].len == 0
	assert got[2] == [3]
}

fn test_decode_skip_attribute() {
	got := json2.decode_json5[Skipped]('{ a: 1, b: 2 }')!
	assert got.a == 1
	assert got.b == 0
}

fn test_decode_json5_attribute() {
	got := json2.decode_json5[Renamed]('{ real_name: "v" }')!
	assert got.name == 'v'
}

fn test_decode_embedded_struct_is_flattened() {
	got := json2.decode_json5[WithEmbed]('{ label: "l", name: "n" }')!
	assert got.label == 'l'
	assert got.name == 'n'
}

fn test_decode_json5_attribute_on_enum() {
	got := json2.decode_json5[Tagged]('{ mode: "fast", other: "keep" }')!
	assert got.mode == .fast
	assert got.other == 'keep'
}

fn test_decode_enum_by_name_and_number() {
	assert json2.decode_json5[Tagged]('{ mode: "fast" }')!.mode == .fast
	assert json2.decode_json5[Tagged]('{ mode: 1 }')!.mode == .fast
	assert json2.decode_json5[Tagged]('{ mode: 0 }')!.mode == .slow
}

fn test_decode_enum_error() {
	json2.decode_json5[Tagged]('{ mode: "nope" }') or {
		assert err.msg().contains('enum')
		return
	}
	assert false, 'expected an enum error'
}

fn test_decode_all_integer_widths() {
	got := json2.decode_json5[IntWidths]('{ u: 1, i: -1, b: 2, h: 3, w: 4, l: 5, x: 6 }')!
	assert got.u == u8(1)
	assert got.i == i8(-1)
	assert got.b == u8(2)
	assert got.h == u16(3)
	assert got.w == i64(4)
	assert got.l == u64(5)
	assert got.x == i64(6)
}

fn test_decode_narrow_int_rejects_overflow() {
	json2.decode_json5[IntWidths]('{ u: 300 }') or {
		assert err.msg() != ''
		return
	}
	assert false, 'expected a range error'
}

fn test_decode_negative_to_unsigned_rejected() {
	json2.decode_json5[IntWidths]('{ b: -1 }') or {
		assert err.msg() != ''
		return
	}
	assert false, 'expected a range error'
}

fn test_decode_hex_and_floats() {
	got := json2.decode_json5[Simple]('{ count: 0x10, ratio: .5 }')!
	assert got.count == 16
	assert got.ratio == 0.5
}

fn test_decode_large_hexadecimal_floats() {
	// Check exact bits at rounding ties, including nonzero discarded digits.
	cases := {
		'0x10000000000000000':                   u64(0x43f0000000000000)
		'0x100000000000007ff':                   u64(0x43f0000000000000)
		'0x10000000000000800':                   u64(0x43f0000000000000)
		'0x10000000000000801':                   u64(0x43f0000000000001)
		'0x10000000000001800':                   u64(0x43f0000000000002)
		'0x20000000000001001':                   u64(0x4400000000000001)
		'0x40000000000002001':                   u64(0x4410000000000001)
		'0x80000000000004001':                   u64(0x4420000000000001)
		'0xabcdefabcdefabcdef':                  u64(0x446579bdf579bdf5)
		'+0X10000000000000000':                  u64(0x43f0000000000000)
		'-0x10000000000000801':                  u64(0xc3f0000000000001)
		'0x00000000000000000010000000000000000': u64(0x43f0000000000000)
		'0xffffffffffffffff':                    u64(0x43f0000000000000)
		'0x0':                                   u64(0)
		'-0x000':                                u64(0x8000000000000000)
	}
	for text, expected in cases {
		assert math.f64_bits(json2.decode_json5[f64](text)!) == expected, text
		assert math.f64_bits(json2.parse(text, json5: true)!.f64()) == expected, text
	}
	assert json2.decode_json5[f32]('0x10000000000000000')! == f32(18446744073709551616.0)
	got := json2.decode_json5[Simple]('{ratio: 0x10000000000000000}')!
	assert got.ratio == 18446744073709551616.0
	doc := json2.parse_text('{values: [0x10000000000000000]}', json5: true)!
	assert doc.value('values[0]').f64() == 18446744073709551616.0
}

fn test_decode_hexadecimal_float_overflow() {
	// At 2^1024 - 2^970, nearest-even rounding overflows to infinity.
	prefix := '0x' + 'f'.repeat(13)
	below := prefix + 'b' + 'f'.repeat(242)
	tie := prefix + 'c' + '0'.repeat(242)
	assert math.f64_bits(json2.decode_json5[f64](below)!) == u64(0x7fefffffffffffff)
	for text in [tie, '0x1' + '0'.repeat(256), '0x' + 'f'.repeat(1024)]! {
		assert math.is_inf(json2.decode_json5[f64](text)!, 1)
		assert math.is_inf(json2.decode_json5[f64]('-' + text)!, -1)
		assert math.is_inf(json2.parse(text, json5: true)!.f64(), 1)
	}
	assert json2.decode_json5[f64]('0x' + '0'.repeat(1024))! == 0.0
}

const unsigned_hex_overflows = ['0x10000000000000000', '-0x10000000000000000']!
const signed_hex_overflows = ['0x8000000000000000', '-0x8000000000000001', '0x10000000000000000']!

fn test_decode_hexadecimal_integer_range_checks() {
	assert json2.decode_json5[u64]('0xffffffffffffffff')! == u64(0xffffffffffffffff)
	assert json2.decode_json5[i64]('-0x8000000000000000')! == i64(-9223372036854775807 - 1)
	for text in unsigned_hex_overflows {
		json2.decode_json5[u64](text) or { continue }
		assert false, 'expected unsigned integer overflow: ${text}'
	}
	for text in signed_hex_overflows {
		json2.decode_json5[i64](text) or { continue }
		assert false, 'expected signed integer overflow: ${text}'
	}
}

fn test_decode_infinity_to_float() {
	got := json2.decode_json5[Simple]('{ ratio: Infinity }')!
	assert got.ratio > 0.0
}

fn test_decode_any_field() {
	got := json2.decode_json5[WithAny]('{ raw: { a: 1 }, list: [1, 2] }')!
	assert got.raw.as_map()['a'] or { json2.null }.int() == 1
	assert got.list.len == 2
}

fn test_decode_to_any() {
	got := json2.decode_json5[json2.Any]('{ a: 1 }')!
	assert got.as_map()['a'] or { json2.null }.int() == 1
}

fn test_decode_top_level_scalars() {
	assert json2.decode_json5[string]('"s"')! == 's'
	assert json2.decode_json5[int]('42')! == 42
	assert json2.decode_json5[bool]('true')!
	assert json2.decode_json5[f64]('1.5')! == 1.5
}

fn test_decode_option_field() {
	got := json2.decode_json5[WithOption]('{ present: { label: "x" }, absent: null }')!
	assert got.present != none
	assert (got.present or { Inner{} }).label == 'x'
	assert got.absent == none
}

fn test_decode_custom_string_hook() {
	got := json2.decode_json5[CustomString]('{ name: "ab" }')!
	assert got.name.value == 'AB'
}

fn test_decode_custom_string_hook_error() {
	json2.decode_json5[CustomString]('{ name: "" }') or { return }
	assert false, 'expected the custom hook to fail'
}

fn test_decode_custom_number_hook() {
	// The hook receives the literal source text of the number, so a hexadecimal
	// literal reaches it intact.
	got := json2.decode_json5[CustomNumber]('{ n: 0x10 }')!
	assert got.n.value == 16
}

fn test_decode_custom_whole_value_hook() {
	got := json2.decode_json5[CustomWhole]('{ whatever: "raw" }')!
	assert got.value == 'raw'
}

fn test_decode_doc_method() {
	doc := json2.parse_text('{ name: "V" }', json5: true)!
	assert doc.decode[Simple]()!.name == 'V'
}

fn test_decode_file() {
	path := os.temp_dir() + '/json5_decode_test_' + int(os.getpid()).str() + '.json5'
	os.write_file(path, '{ name: "from file" }') or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	assert json2.decode_file[Simple](path, json5: true)!.name == 'from file'
}

fn test_reflect_leaves_unmatched_fields() {
	doc := json2.parse_text('{ name: "V", count: "not a number" }', json5: true)!
	got := doc.reflect[Simple]()
	assert got.name == 'V'
	assert got.count == 0
}

fn test_reflect_embedded() {
	doc := json2.parse_text('{ label: "l", name: "n" }', json5: true)!
	got := doc.reflect[WithEmbed]()
	assert got.label == 'l'
	assert got.name == 'n'
}

struct DialectFields {
	name string @[json: 'displayName']
	port int = 8080
	omit ?int @[omitempty]
}

const json5_syntax_examples = ['{a: 1}', r'{\u0061: 1}', "'value'", '[1,]', '// comment\n1', '0x10',
	'+1', '.5', '5.', 'Infinity', 'NaN']!

fn test_json5_syntax_is_opt_in() {
	for text in json5_syntax_examples {
		json2.decode[json2.Any](text) or {
			_ = json2.decode_json5[json2.Any](text)!
			continue
		}
		assert false, 'JSON accepted JSON5-only syntax: ${text}'
	}
}

fn test_json5_decode_unicode_escapes_in_unquoted_keys() {
	fields := json2.decode_json5[DialectFields](r'{\u0064isplay\u004eame: "V", \u0070ort: 42}')!
	assert fields.name == 'V'
	assert fields.port == 42
	values := json2.decode_json5[map[string]int](r'{\u0061:1, a\u0030:2, \u00e9:3, \u0024:4,
		\u005f:5, \u0074rue:6, f\u0061lse:7, \u006eull:8, \u0049nfinity:9, N\u0061N:10,
		a\u0301:11, a\u200c:12, a\u200d:13}')!
	assert values == {
		'a':        1
		'a0':       2
		'é':        3
		'$':        4
		'_':        5
		'true':     6
		'false':    7
		'null':     8
		'Infinity': 9
		'NaN':      10
		'a\u0301':  11
		'a\u200c':  12
		'a\u200d':  13
	}
	doc := json2.parse_text(r'{a: 1, \u0061: 2}', json5: true)!
	assert doc.value('a').int() == 2
}

const escaped_value_keywords = [r'\u0074rue', r'f\u0061lse', r'\u006eull', r'Inf\u0069nity',
	r'+Inf\u0069nity', r'N\u0061N', r'-N\u0061N']!

fn test_json5_decode_rejects_escaped_value_keywords() {
	for text in escaped_value_keywords {
		json2.decode_json5[json2.Any](text) or {
			assert err is json2.JsonScanError
			continue
		}
		assert false, 'expected an escaped value keyword to fail: ${text}'
	}
}

const invalid_unquoted_keys = ['0', '42', '0x10', '0XAB', '1.25', '.5', '5.', '1e2', '+42', '-42',
	'+0x10', '-0x10', '+.5', '-.5', '+Infinity', '-Infinity', '+NaN', '-NaN', '+Invalid', '-NaNother']!
const json5_quotes = ['"', "'"]!

fn test_json5_decode_rejects_numeric_and_signed_object_keys() {
	for key in invalid_unquoted_keys {
		unquoted := '{' + key + ':1}'
		for text in [unquoted, '{before:0,' + key + ':1}', '{nested:{' + key + ':1}}',
			'[{' + key + ':1}]'] {
			json2.decode_json5[json2.Any](text) or {
				assert err is json2.JsonScanError
				assert err.msg().contains('expected an object key')
				continue
			}
			assert false, 'expected invalid object key to fail: ${text}'
		}
		// Quoted numeric and signed keys remain ordinary strings.
		for quote in json5_quotes {
			values := json2.decode_json5[map[string]int]('{' + quote + key + quote + ':1}')!
			assert values[key] == 1
		}
		json2.decode_json5[map[string]int](unquoted) or { continue }
		assert false, 'typed decoding accepted an invalid object key: ${key}'
	}
}

const decimal_signs = ['', '+', '-']!
const leading_zero_decimals = ['00', '01', '007', '08', '09', '00.5', '01.5', '00e1', '01e+2']!

fn test_json5_decode_rejects_leading_zero_decimals() {
	for sign in decimal_signs {
		for digits in leading_zero_decimals {
			literal := sign + digits
			for text in [literal, '[' + literal + ']', '{a:' + literal + '}']! {
				json2.decode_json5[json2.Any](text) or {
					assert err is json2.JsonScanError
					assert err.msg().contains('leading zero')
					continue
				}
				assert false, 'expected leading-zero decimal to fail: ${text}'
			}
		}
	}
}

const ascii_newlines = ['\n', '\r', '\r\n']!

fn test_json5_decode_rejects_unescaped_newlines() {
	for quote in json5_quotes {
		for separator in ascii_newlines {
			literal := quote + 'a' + separator + 'b' + quote
			for text in [literal, '{name:' + literal + '}', '{' + literal + ':1}']! {
				json2.decode_json5[json2.Any](text) or {
					assert err is json2.JsonScanError
					assert err.msg().contains('unescaped line terminator')
					continue
				}
				assert false, 'expected an unescaped line terminator error'
			}
		}
	}
}

const unicode_line_separators = ['\u2028', '\u2029']!

fn test_json5_decode_accepts_unescaped_unicode_line_separators() {
	for quote in json5_quotes {
		for separator in unicode_line_separators {
			value := 'a' + separator + 'b'
			literal := quote + value + quote
			assert json2.decode_json5[string](literal)! == value
			fields := json2.decode_json5[map[string]string]('{name:' + literal + '}')!
			assert fields['name'] == value
			keys := json2.decode_json5[map[string]int]('{' + literal + ':1}')!
			assert keys[value] == 1
		}
	}
}

fn test_json5_formatting_is_opt_in() {
	value := DialectFields{ name: "it's V" }
	plain := json2.encode(value)
	assert json2.encode(value, single_quotes: true, unquoted_keys: true, trailing_commas: true) == plain
	assert json2.encode(value,
		json5:           true
		single_quotes:   true
		unquoted_keys:   true
		trailing_commas: true
	) == "{displayName:'it\\'s V',port:8080,}"
	// Encoding ordinary JSON after JSON5 reuses the same field metadata safely.
	assert json2.encode(value) == plain
}

fn test_json5_append_and_fixed_arrays() {
	mut bytes := 'prefix:'.bytes()
	value := [1, 2]!
	json2.encode_append(value, mut bytes, json5: true, trailing_commas: true)
	assert bytes.bytestr() == 'prefix:[1,2,]'
	assert json2.encode(value,
		json5:           true
		prettify:        true
		indent_string:   '  '
		trailing_commas: true
	) == '[\n  1,\n  2,\n]'
	assert json2.encode([]int{}, json5: true, trailing_commas: true) == '[]'
	assert json2.encode(map[string]int{}, json5: true, trailing_commas: true) == '{}'
	assert json2.decode_json5[[2]int](bytes[7..].bytestr())! == value
}

fn test_json5_integer_precision_and_signs() {
	assert json2.decode_json5[i64]('9007199254740993')! == i64(9007199254740993)
	assert json2.decode_json5[i64]('0x20000000000001')! == i64(9007199254740993)
	assert json2.decode_json5[u64]('0xFFFFFFFFFFFFFFFF')! == u64(18446744073709551615)
	assert json2.decode_json5[i64]('-0x8000000000000000')! == i64(-9223372036854775807 - 1)
	assert json2.decode_json5[int]('-0x10')! == -16
	assert json2.decode_json5[int]('+0XAB')! == 171
	assert json2.decode_json5[f64]('1.e2')! == 100.0
	assert json2.decode_json5[f64]('1e3')! == 1000.0
	assert json2.decode_json5[f64]('.5e+2')! == 50.0
	assert json2.decode_json5[f64]('-.5')! == -0.5
	assert json2.decode_json5[f64]('-0x10')! == -16.0
	json2.decode_json5[u64]('-0x1') or { return }
	assert false, 'negative hexadecimal integer accepted as unsigned'
}

fn test_json5_nonfinite_values_and_json_defaults() {
	assert math.is_inf(json2.decode_json5[f64]('+Infinity')!, 1)
	assert math.is_inf(json2.decode_json5[f32]('-Infinity')!, -1)
	assert math.is_nan(json2.decode_json5[f64]('-NaN')!)
	assert json2.encode(math.inf(-1), json5: true) == '-Infinity'
	assert json2.encode(math.inf(1)) == 'null'
	assert json2.encode(math.nan()) == 'null'
	assert json2.encode([math.inf(1), math.nan()], json5: true) == '[Infinity,NaN]'
	json2.decode_json5[int]('NaN') or { return }
	assert false, 'NaN accepted as integer'
}

fn test_json5_reuse_between_dialects_and_errors() {
	mut buffer := json2.DecodeBuffer{}
	first := json2.decode_reuse[DialectFields]("{displayName: 'first',}", mut buffer,
		json5: true
	)!
	assert first.name == 'first'
	assert first.port == 8080
	json2.decode_reuse[DialectFields]('{displayName:', mut buffer, json5: true) or {}
	second := json2.decode_reuse[DialectFields]('{"displayName":"second"}', mut buffer)!
	assert second.name == 'second'
	third := json2.decode_reuse[DialectFields]("{displayName:'third',port:0x10}", mut buffer,
		json5: true
	)!
	assert third.port == 16
	assert first.name == 'first'
	assert second.name == 'second'
}

fn test_json5_strict_type_conversion() {
	assert json2.decode_json5[int]('0x10', strict: true)! == 16
	json2.decode_json5[int]("'16'", strict: true) or { return }
	assert false, 'strict decoding accepted a quoted number'
}

fn test_document_lookup_distinguishes_null_from_absent() {
	doc := json2.parse_text('{a:null,items:[{value:3}]}', json5: true)!
	assert doc.get('a') != none
	assert doc.get('missing') == none
	assert doc.get('items[2]') == none
	assert doc.get('items[0].value') or { panic('missing value') }.int() == 3
	assert json2.parse_text('{"a":1}')!.value('a').int() == 1
}

fn test_json5_single_quotes_escape_unicode() {
	text := json2.encode("V's 🎼\n", json5: true, single_quotes: true, escape_unicode: true)
	assert text == r"'V\'s \ud83c\udfbc\n'"
	assert json2.decode_json5[string](text)! == "V's 🎼\n"
}

fn test_document_keeps_json5_and_strict_options() {
	doc := json2.parse_text('Infinity', json5: true)!
	assert doc.str() == 'Infinity'
	assert math.is_inf(doc.decode[f64]()!, 1)
	assert doc.value_opt('')! is f64
	null_doc := json2.parse_text('null', json5: true)!
	assert null_doc.value_opt('')! is json2.Null
	strict_doc := json2.parse_text("'12'", json5: true, strict: true)!
	strict_doc.decode[int]() or { return }
	assert false, 'document lost strict decoding options'
}

fn test_document_reflect_keeps_default_for_incompatible_field() {
	doc := json2.parse_text("{displayName:'V',port:'invalid'}", json5: true)!
	value := doc.reflect[DialectFields]()
	assert value.name == 'V'
	assert value.port == 8080
}

struct Item {
	name  string
	qs    []string
	n     int
	deep  map[string][]int
	inner Item2
}

struct Item2 {
	flag bool
}

struct OptionalSettings {
	present ?int
	absent  ?int
	label   ?string
	item    ?Item2
	color   ?Color
}

fn test_encode_options_preserves_present_payloads_and_none() {
	settings := OptionalSettings{
		present: 42
		label:   'value'
		item:    Item2{ flag: true }
		color:   Color.green
	}
	text := json2.encode(settings, json5: true)
	decoded := json2.decode_json5[OptionalSettings](text)!
	assert decoded.present or { -1 } == 42
	assert decoded.absent == none
	assert decoded.label or { '' } == 'value'
	assert (decoded.item or { Item2{} }).flag
	assert decoded.color or { Color.red } == Color.green
	zero := ?int(0)
	missing := ?int(none)
	assert json2.encode(zero, json5: true) == '0'
	assert json2.encode(missing, json5: true) == 'null'
}

enum Color {
	red
	green
}

struct WithEnum {
	color Color
	list  []Color
	opt   ?Color
}

struct Skip {
	hidden string @[skip]
	shown  string
}

struct RenamedFirstName {
	first string @[json: 'First Name']
}

struct Embedded {
	common string
}

struct Holder {
	Embedded
	own string
}

struct Upper {
mut:
	v string
}

fn (u Upper) to_json() string {
	return json2.encode(u.v, json2.EncoderOptions{
		json5:         true
		single_quotes: true
	})
}

struct WithCustom {
	label Upper
}

fn test_encode_compact_by_default() {
	got := json2.encode(json2.parse('{ a: 1, b: "x" }', json5: true) or { panic(err) }, json5: true)
	assert got == '{"a":1,"b":"x"}'
}

fn test_encode_scalars() {
	assert json2.encode(json2.parse('null', json5: true) or { panic(err) }, json5: true) == 'null'
	assert json2.encode(json2.parse('true', json5: true) or { panic(err) }, json5: true) == 'true'
	assert json2.encode(json2.parse('1.5', json5: true) or { panic(err) }, json5: true) == '1.5'
	assert json2.encode(json2.parse('"s"', json5: true) or { panic(err) }, json5: true) == '"s"'
	assert json2.encode(json2.parse('false', json5: true) or { panic(err) }, json5: true) == 'false'
}

fn test_encode_empty_containers() {
	assert json2.encode(json2.parse('{}', json5: true) or { panic(err) }, json5: true) == '{}'
	assert json2.encode(json2.parse('[]', json5: true) or { panic(err) }, json5: true) == '[]'
}

fn test_encode_normalizes_number_text() {
	got := json2.encode(json2.parse('[0x1F, +1, .5, 5., -Infinity, NaN]', json5: true) or { panic(err) },
		json5: true
	)
	assert got == '[31,1,0.5,5,-Infinity,NaN]'
}

fn test_encode_indent() {
	got := json2.encode(json2.parse('{ a: 1, b: [2] }', json5: true) or { panic(err) },
		json2.EncoderOptions{
			json5:         true
			prettify:      true
			indent_string: '  '
		})
	assert got == '{
  "a": 1,
  "b": [
    2
  ]
}'
}

fn test_encode_unquoted_keys() {
	got := json2.encode(json2.parse('{ a: 1, "b c": 2 }', json5: true) or { panic(err) },
		json2.EncoderOptions{
			json5:         true
			unquoted_keys: true
		})
	assert got == '{a:1,"b c":2}'
}

const bare_unicode_keys = ['\u2165', '\U00010341', 'a\u1ab0', 'a\u0903', 'a\u0660', 'a\u203f',
	'a\U0001d165', 'a\U0001d7ce', 'a\u200c', 'a\u200d']!
const quoted_unicode_keys = ['a\u00b2', 'a\u0488', 'a\U0001f100', '\u0903a', '\u203fa', '\u0660a',
	'a-']!

fn test_encode_and_decode_unicode_identifier_categories() {
	// Nl may start an identifier; Mn, Mc, Nd and Pc may continue it.
	for key in bare_unicode_keys {
		value := {
			key: 1
		}
		text := json2.encode(value, json5: true, unquoted_keys: true)
		assert text == '{' + key + ':1}'
		assert json2.decode_json5[map[string]int](text)! == value
	}
	// No and Me are excluded; marks, digits and other connectors cannot start keys.
	for key in quoted_unicode_keys {
		value := {
			key: 1
		}
		text := json2.encode(value, json5: true, unquoted_keys: true)
		assert text == '{"' + key + '":1}'
		assert json2.decode_json5[map[string]int](text)! == value
		json2.decode_json5[map[string]int]('{' + key + ':1}') or { continue }
		assert false, 'invalid bare key was accepted: ${key}'
	}
}

fn test_encode_single_quotes() {
	got := json2.encode(json2.parse('{ "it\'s": 1 }', json5: true) or { panic(err) },
		json2.EncoderOptions{
			json5:         true
			single_quotes: true
		})
	assert got == "{'it\\'s':1}"
}

fn test_encode_trailing_commas() {
	got := json2.encode(json2.parse('{ a: 1, b: [2] }', json5: true) or { panic(err) },
		json2.EncoderOptions{
			json5:           true
			prettify:        true
			indent_string:   '  '
			trailing_commas: true
		})
	assert got == '{
  "a": 1,
  "b": [
    2,
  ],
}'
}

fn test_encode_escapes() {
	got := json2.encode(json2.parse(r'"a\nb"', json5: true) or { panic(err) },
		json5: true
	)
	assert got == r'"a\nb"'
}

fn test_encode_escapes_only_the_chosen_quote() {
	// With single quotes chosen, `'` is escaped and `"` stays literal.
	got := json2.encode(json2.parse('"a\'b"', json5: true) or { panic(err) },
		json2.EncoderOptions{
			json5:         true
			single_quotes: true
		})
	assert got == "'a\\'b'"
}

const json5_flag_values = [false, true]!

fn test_encode_line_separators_with_each_quote_style() {
	value := 'V\'s "quoted" 🎼\u2028next\u2029line'
	for single_quotes in json5_flag_values {
		for escape_unicode in json5_flag_values {
			text := json2.encode(value,
				json5:          true
				single_quotes:  single_quotes
				escape_unicode: escape_unicode
			)
			assert text.contains(r'\u2028')
			assert text.contains(r'\u2029')
			assert !text.contains('\u2028')
			assert !text.contains('\u2029')
			assert text[0] == if single_quotes { `'` } else { `"` }
			assert json2.decode_json5[string](text)! == value
		}
	}
	assert json2.encode('a\u2028b\u2029c', json5: true) == r'"a\u2028b\u2029c"'
	// Ordinary JSON permits these code points literally.
	assert json2.encode('a\u2028b\u2029c') == '"a\u2028b\u2029c"'
	keys := {
		'key\u2028\u2029': 'value\u2028\u2029'
	}
	text := json2.encode(keys, json5: true, unquoted_keys: true)
	assert text == r'{"key\u2028\u2029":"value\u2028\u2029"}'
	assert json2.decode_json5[map[string]string](text)! == keys
	mut appended := 'prefix:'.bytes()
	json2.encode_append('a\u2028b', mut appended, json5: true)
	assert appended.bytestr() == r'prefix:"a\u2028b"'
}

fn test_encode_control_character_escape() {
	got := json2.encode(json2.parse(r'"\u0001"', json5: true) or { panic(err) },
		json5: true
	)
	assert got == r'"\u0001"'
}

fn test_encode_struct() {
	got := json2.encode(Item{
		name: 'x'
		qs:   ['a']
		n:    2
	}, json5: true)
	assert got.contains('"name":"x"')
	assert got.contains('"qs":["a"]')
	assert got.contains('"n":2')
}

fn test_encode_struct_respects_skip() {
	got := json2.encode(Skip{
		hidden: 'h'
		shown:  's'
	}, json5: true)
	assert !got.contains('hidden')
	assert got.contains('"shown":"s"')
}

fn test_encode_struct_uses_renamed_key() {
	got := json2.encode(RenamedFirstName{
		first: 'f'
	}, json5: true)
	assert got == '{"First Name":"f"}'
}

fn test_encode_enum_as_name() {
	got := json2.encode(WithEnum{
		color: .green
		list:  [.red, .green]
		opt:   .red
	}, json5: true)
	assert got.contains('"color":"green"')
	assert got.contains('"list":["red","green"]')
}

fn test_encode_map_and_nested_array() {
	got := json2.encode(Item{
		deep: {
			'k': [1, 2]
		}
	}, json5: true)
	assert got.contains('"deep":{"k":[1,2]}')
}

fn test_encode_embedded_struct_is_flat() {
	got := json2.encode(Holder{
		common: 'c'
		own:    'o'
	}, json5: true)
	assert got == '{"common":"c","own":"o"}'
}

fn test_encode_custom_to_json() {
	got := json2.encode(WithCustom{
		label: Upper{
			v: 'hi'
		}
	}, json5: true)
	assert got.contains("'hi'")
}

fn test_encode_infinity_and_nan_from_float() {
	inf := unsafe { math.f64_from_bits(u64(0x7FF0000000000000)) }
	got := json2.encode(inf, json5: true)
	assert got == 'Infinity'
	nan := unsafe { math.f64_from_bits(u64(0x7FF8000000000000)) }
	assert json2.encode(nan, json5: true) == 'NaN'
}

fn test_reindent() {
	got := json2.encode(json2.parse('{a:1,b:[1,2],}', json5: true)!,
		prettify:      true
		indent_string: '  '
	)
	assert got.contains('\n  "a": 1')
}

fn test_quote_string() {
	assert json2.encode('a"b') == '"a\\"b"'
}

fn test_roundtrip() {
	source := '{
		// a comment
		name: "V",
		list: [1, 2, 3,],
		nested: { deep: true },
	}'
	first := json2.parse(source, json5: true) or { panic(err) }
	text := json2.encode(first, json5: true)
	second := json2.parse(text, json5: true) or { panic(err) }
	assert json2.encode(second, json5: true) == text
}

fn test_roundtrip_normalizes_number_spelling() {
	first := json2.parse('{ a: 0x10, b: .5 }', json5: true) or { panic(err) }
	assert json2.encode(first, json5: true) == '{"a":16,"b":0.5}'
}

fn test_output_is_valid_json() {
	// Finite values without JSON5 formatting still produce valid JSON.
	text := json2.encode(json2.parse('{ a: 1, b: ["x"], c: null }', json5: true) or { panic(err) },
		json5: true
	)
	back := json2.decode[map[string]json2.Any](text, strict: true) or { panic(err) }
	assert (back['a'] or { json2.Any(0) }).int() == 1
}

fn test_unicode_keys_are_not_unquoted() {
	// A non-identifier key stays quoted even with `unquoted_keys`.
	got := json2.encode(json2.parse('{ "a b": 1 }', json5: true) or { panic(err) },
		json2.EncoderOptions{
			json5:         true
			unquoted_keys: true
		})
	assert got == '{"a b":1}'
}

type RangeFloat = f32

struct RangeFloatField {
	value f64
}

const any_overflow_inputs = ['1e400', '-1e400', '{"k":1e400}', '[1e400]', '{"k":[-1e400]}']!

fn test_decode_any_rejects_overflow_in_nested_values() {
	for input in any_overflow_inputs {
		if result := json2.decode[json2.Any](input) {
			assert false, 'accepted ${input}: ${result}'
		} else {
			assert err.msg().contains('range')
		}
	}
}

const f64_overflow_inputs = ['1e400', '-1e400', '"1e400"']!
const f32_overflow_inputs = ['1e39', '-1e39', '"1e39"']!

fn test_decode_floats_rejects_target_overflow() {
	for input in f64_overflow_inputs {
		if result := json2.decode[f64](input) {
			assert false, 'accepted ${input}: ${result}'
		} else {
			assert err.msg().contains('range')
		}
	}
	for input in f32_overflow_inputs {
		if result := json2.decode[RangeFloat](input) {
			assert false, 'accepted ${input}: ${result}'
		} else {
			assert err.msg().contains('range')
		}
	}
	if result := json2.decode[RangeFloatField]('{"value":1e400}') {
		assert false, 'accepted overflowing field: ${result}'
	} else {
		assert err.msg().contains('range')
	}
}

fn test_decode_float_range_keeps_finite_values_and_null() {
	assert json2.decode[f64]('1.7976931348623157e308')! == math.max_f64
	assert json2.decode[f64]('5e-324')! > 0
	assert json2.decode[f64]('1e-400')! == 0
	assert math.f64_bits(json2.decode[f64]('-0')!) == u64(1) << 63
	assert json2.decode[f32]('3.4028234663852886e38')! == f32(math.max_f32)
	assert json2.encode(json2.decode[json2.Any]('{"k":null}')!) == '{"k":null}'
}

fn test_decode_reuse_recovers_after_float_overflow() {
	mut buffer := json2.DecodeBuffer{}
	if result := json2.decode_reuse[json2.Any]('{"k":1e400}', mut buffer) {
		assert false, 'accepted overflowing value: ${result}'
	} else {
		assert err.msg().contains('range')
	}
	assert json2.encode(json2.decode_reuse[json2.Any]('{"k":2}', mut buffer)!) == '{"k":2}'
}

const finite_math_overflow_inputs = ['1e400', '-1e400', '[1e400]', '{"value":-1e400}']!

fn test_float_overflow_is_rejected_with_finite_math_optimizations() {
	for input in finite_math_overflow_inputs {
		if value := json2.decode[json2.Any](input) {
			assert false, 'accepted overflowing value ${input}: ${value}'
		} else {
			assert err.msg().contains('range')
		}
	}
	for input in f64_overflow_inputs {
		if value := json2.decode[f64](input) {
			assert false, 'accepted overflowing f64 ${input}: ${value}'
		} else {
			assert err.msg().contains('range')
		}
	}
	for input in f32_overflow_inputs {
		if value := json2.decode[f32](input) {
			assert false, 'accepted overflowing f32 ${input}: ${value}'
		} else {
			assert err.msg().contains('range')
		}
	}
	assert json2.decode[f64]('1.5')! == 1.5
	assert json2.decode[f32]('-2.5')! == f32(-2.5)
}

struct StandardItem {
	name string @[json: 'displayName']
	ids  []int
	meta map[string]string
	note ?string
	port int = 8080
}

fn test_decode_standard_preserves_json_decoding() {
	text := '{"displayName":"V","ids":[1,2],"meta":{"key":"value"},"note":"hello"}'
	got := json2.decode_standard[StandardItem](text)!
	assert got == json2.decode[StandardItem](text)!
	assert got.name == 'V'
	assert got.ids == [1, 2]
	assert got.meta == {
		'key': 'value'
	}
	assert got.note? == 'hello'
	assert got.port == 8080
	assert json2.decode_standard[[]int]('[1,2]')! == [1, 2]
	assert json2.decode_standard[map[string]int]('{"one":1}')! == {
		'one': 1
	}
}

fn test_decode_standard_preserves_lenient_defaults() {
	assert json2.decode_standard[int]('"123"')! == 123
	assert json2.decode_standard[int]('null')! == 0
	assert json2.decode_standard[[2]int]('[1]')! == [1, 0]!
}

const strict_invalid_int_inputs = ['"123"', 'null']!
const strict_invalid_pair_inputs = ['[1]', '[1,2,3]']!

fn test_decode_standard_preserves_strict_options() {
	assert json2.decode_standard[int]('123', strict: true)! == 123
	assert json2.decode_standard[[2]int]('[1,2]', strict: true)! == [1, 2]!
	for text in strict_invalid_int_inputs {
		json2.decode_standard[int](text, strict: true) or { continue }
		assert false, 'strict decoding should reject ${text}'
	}
	for text in strict_invalid_pair_inputs {
		json2.decode_standard[[2]int](text, strict: true) or { continue }
		assert false, 'strict decoding should reject ${text}'
	}
}

const json5_only_inputs = ['{name:"V"}', "{'name':'V'}", '{"name":"V",}', '/*comment*/{}',
	'{"ids":[0x10]}', '{"ids":[+1]}', '{"ids":[.5]}']!

fn test_decode_standard_always_rejects_json5_syntax() {
	for text in json5_only_inputs {
		json2.decode_standard[StandardItem](text) or { continue }
		assert false, 'standard decoding should reject ${text}'
	}
	assert json2.decode_standard[int]('123', json5: true)! == 123
	json2.decode_standard[StandardItem]('{name:"V"}', json5: true) or { return }
	assert false, 'json5 must not enable JSON5 syntax in decode_standard'
}

const standard_error_inputs = ['', '{', '{"ids":[1}', '{"ids":["invalid"]}']!

fn test_decode_standard_preserves_errors() {
	for text in standard_error_inputs {
		json2.decode_standard[StandardItem](text) or {
			message := err.msg()
			code := err.code()
			json2.decode[StandardItem](text) or {
				assert err.msg() == message
				assert err.code() == code
				continue
			}
			assert false, 'decode should reject ${text}'
			continue
		}
		assert false, 'decode_standard should reject ${text}'
	}
}

// Test for issue #26503: Decoder incorrectly reads nested object fields
// When a required field appears after unmatched fields with nested objects/arrays,
// the decoder was incorrectly picking up values from nested structures.

struct Foo {
	id    string @[required]
	title string @[required]
}

fn test_decode_with_nested_objects_field_order() {
	// Test case 1: required fields appear before the nested array
	s1 := '{"id":"sss","title":"ttt","thumb":[{ "url":"i1.jpg","id":"000"}]}'
	f1 := json2.decode[Foo](s1)!

	assert f1.id == 'sss', 'f1.id should be "sss" but got "${f1.id}"'
	assert f1.title == 'ttt', 'f1.title should be "ttt" but got "${f1.title}"'

	// Test case 2: required fields appear after the nested array
	s2 := '{"title":"ttt","thumb":[{ "url":"i1.jpg","id":"000"}],"id":"sss"}'
	f2 := json2.decode[Foo](s2)!

	assert f2.id == 'sss', 'f2.id should be "sss" but got "${f2.id}"'
	assert f2.title == 'ttt', 'f2.title should be "ttt" but got "${f2.title}"'

	// Test case 3: nested array appears between required fields
	s3 := '{"id":"sss","thumb":[{ "url":"i1.jpg","id":"000"}],"title":"ttt"}'
	f3 := json2.decode[Foo](s3)!

	assert f3.id == 'sss', 'f3.id should be "sss" but got "${f3.id}"'
	assert f3.title == 'ttt', 'f3.title should be "ttt" but got "${f3.title}"'
}

fn test_decode_with_deeply_nested_objects() {
	// Test with deeply nested structures to ensure complete skipping
	s := '{"id":"outer","data":{"nested":{"deep":{"id":"inner","title":"inner_title"}}},"title":"outer_title"}'
	f := json2.decode[Foo](s)!

	assert f.id == 'outer', 'id should be "outer" but got "${f.id}"'
	assert f.title == 'outer_title', 'title should be "outer_title" but got "${f.title}"'
}

fn test_decode_with_multiple_nested_arrays() {
	// Test with multiple nested arrays to ensure complete skipping
	s := '{"id":"correct","items":[{"id":"a"},{"id":"b"}],"more":[{"id":"c"}],"title":"correct_title"}'
	f := json2.decode[Foo](s)!

	assert f.id == 'correct', 'id should be "correct" but got "${f.id}"'
	assert f.title == 'correct_title', 'title should be "correct_title" but got "${f.title}"'
}

struct BarWithOptional {
	id    string @[required]
	title ?string
	extra string
}

fn test_decode_optional_fields_with_nested() {
	// Test optional fields work correctly with nested structures
	s := '{"id":"main","nested":{"title":"nested_title"},"extra":"extra_value"}'
	b := json2.decode[BarWithOptional](s)!

	assert b.id == 'main', 'id should be "main" but got "${b.id}"'
	assert b.extra == 'extra_value', 'extra should be "extra_value" but got "${b.extra}"'
	if title := b.title {
		assert false, 'title should be none but got "${title}"'
	}
}

struct TestStruct {
	age u16 = 25
}

fn test_u16_in_struct() {
	original := TestStruct{}
	encoded := json2.encode(original)
	println('Encoded: ${encoded}')

	decoded := json2.decode[TestStruct](encoded) or { panic('Failed to decode: ${err}') }
	println('Decoded: ${decoded}')
	println('Age value: ${decoded.age}')

	assert decoded.age == 25, 'Expected age 25, got ${decoded.age}'
}

fn test_u16_direct() {
	decoded := json2.decode[u16]('25') or { panic('Failed: ${err}') }
	println('Direct u16 decode of "25": ${decoded}')
	assert decoded == 25, 'Expected 25, got ${decoded}'
}

fn main() {
	test_u16_direct()
	test_u16_in_struct()
	println('All tests passed!')
}

type Props = map[string]int
type MyInt = int
type Ids = []int

struct AliasFields {
	by_name  map[string]Props
	opt_map  ?Props
	opt_nest ?map[string]Props
	opt_int  ?MyInt
	opt_ids  ?Ids
}

// A map whose values are a map alias was decoded to an empty map, and an option
// of a map alias crashed.
fn test_map_alias_values() {
	top := json2.decode[map[string]Props]('{"a":{"x":1,"y":2},"b":{}}')!
	assert top['a'] == Props({
		'x': 1
		'y': 2
	})
	assert top['b'].len == 0

	fields := json2.decode[AliasFields]('{"by_name":{"n":{"k":1}},"opt_map":{"z":5},"opt_nest":{"p":{"q":3}},"opt_int":7,"opt_ids":[1,2]}')!
	assert fields.by_name['n']['k'] == 1
	opt_map := (fields.opt_map or { panic('opt_map should be set') }).clone()
	assert opt_map['z'] == 5
	opt_nest := (fields.opt_nest or { panic('opt_nest should be set') }).clone()
	assert opt_nest['p']['q'] == 3
	assert fields.opt_int? == MyInt(7)
	opt_ids := fields.opt_ids or { panic('opt_ids should be set') }
	assert opt_ids == Ids([1, 2])
}

// A string, number or boolean decodes into the plain variant rather than an alias
// of the same type, like in the removed `json` module.
type MyString = string
type MyBool = bool
type StrSum = MyString | int | string
type NumSum = MyInt | int
type BoolSum = MyBool | bool
type OnlyAlias = MyString | int

fn test_plain_variant_wins_over_alias() {
	s := json2.decode[StrSum]('"foo"')!
	assert s.type_name() == 'string'
	n := json2.decode[NumSum]('3')!
	assert n.type_name() == 'int'
	b := json2.decode[BoolSum]('true')!
	assert b.type_name() == 'bool'
	a := json2.decode[OnlyAlias]('"x"')!
	assert a.type_name() == 'MyString'
	num := json2.decode[OnlyAlias]('5')!
	assert num.type_name() == 'int'
}

struct FieldHolder {
	field StrSum
}

fn test_struct_field_plain_variant_wins_over_alias() {
	h := json2.decode[FieldHolder]('{"field":"foo"}')!
	assert h.field.type_name() == 'string'
	assert h.field == StrSum('foo')
}

struct MultiPointerBase {
	d &&int
}

// The embedded struct is decoded by a separate path from plain struct fields.
struct MultiPointerFields {
	MultiPointerBase
	e ?&&&string
	n &&int
	m ?&&int
}

fn test_multi_pointer_fields() {
	decoded := json2.decode[MultiPointerFields]('{"d": 7, "e": "x", "n": null, "m": null}')!
	assert **decoded.d == 7
	e := decoded.e or { panic('e should be set') }
	assert ***e == 'x'
	assert decoded.n == unsafe { nil }
	assert decoded.m == none
}

struct MultiPointerElem {
	value int = 7
}

struct MultiPointerContainers {
	list   []&&int
	fixed  [2]&&string
	by_key map[string]&&MultiPointerElem
	triple []&&&int
	opts   []?&&int
}

fn test_multi_pointer_container_elements() {
	decoded := json2.decode[MultiPointerContainers]('{"list":[1,null,2],"fixed":["a","b"],"by_key":{"k":{"value":3}},"triple":[9],"opts":[5,null]}')!
	assert decoded.list.len == 3
	assert **decoded.list[0] == 1
	assert **decoded.list[2] == 2
	assert **decoded.fixed[0] == 'a'
	assert **decoded.fixed[1] == 'b'
	elem := decoded.by_key['k'] or { panic('k should be set') }
	assert (**elem).value == 3
	assert ***decoded.triple[0] == 9
	first := decoded.opts[0] or { panic('the first option should be set') }
	assert **first == 5
	assert decoded.opts[1] == none
	top := json2.decode[[]&&int]('[3]')!
	assert **top[0] == 3
}

struct DeepPointers {
	value &&&&int
	opt   ?&&&&&string
	list  []&&&&int
	by_id map[string]&&&&int
}

fn test_pointers_of_any_depth() {
	assert ****json2.decode[&&&&int]('5')! == 5
	deep := json2.decode[DeepPointers]('{"value":1,"opt":"x","list":[2],"by_id":{"k":3}}')!
	assert ****deep.value == 1
	opt := deep.opt or { panic('opt should be set') }
	assert *****opt == 'x'
	assert ****deep.list[0] == 2
	by_id := deep.by_id['k'] or { panic('k should be set') }
	assert ****by_id == 3
}

struct StringArrayInner {
	inner  string
	deeper []string
}

struct StringArrayDefaultInner {
	deeper []string
	count  int = 7
}

struct StringArrayDefaultOuter {
	inner &StringArrayDefaultInner = unsafe { nil }
}

struct StringArrayPointerOuter {
	inner &StringArrayInner = unsafe { nil }
}

struct StringArrayValueOuter {
	inner StringArrayInner
}

fn test_decode_string_array_through_struct_pointer() {
	document := '{"inner":{"inner":"x","deeper":["a","b","escaped\\nvalue",""]}}'
	pointer := json2.decode[StringArrayPointerOuter](document)!
	value := json2.decode[StringArrayValueOuter](document)!
	assert pointer.inner.inner == 'x'
	assert pointer.inner.deeper == ['a', 'b', 'escaped\nvalue', '']
	assert pointer.inner.deeper == value.inner.deeper
	assert json2.encode(pointer) == document
}

fn test_decode_string_array_through_top_level_and_array_pointers() {
	inner := json2.decode[&StringArrayInner]('{"deeper":["a","b"]}')!
	assert inner.deeper == ['a', 'b']
	values := json2.decode[[]&StringArrayInner]('[{"deeper":["x"]},{"deeper":["y","z"]}]')!
	assert values[0].deeper == ['x']
	assert values[1].deeper == ['y', 'z']
	array := json2.decode[&[]string]('["a","b"]')!
	assert *array == ['a', 'b']
}

fn test_decode_pointer_struct_retains_field_defaults() {
	value := json2.decode[StringArrayDefaultOuter]('{"inner":{"deeper":["a"]}}')!
	assert value.inner.deeper == ['a']
	assert value.inner.count == 7
}

struct SharedDecodeState {
	head    int @[required]
	ignored int @[skip; required]
	f00     int
	f01     int
	f02     int
	f03     int
	f04     int
	f05     int
	f06     int
	f07     int
	f08     int
	f09     int
	f10     int
	f11     int
	f12     int
	f13     int
	f14     int
	f15     int
	f16     int
	f17     int
	f18     int
	f19     int
	f20     int
	f21     int
	f22     int
	f23     int
	f24     int
	f25     int
	f26     int
	f27     int
	f28     int
	f29     int
	f30     int
	f31     int
	f32     int
	f33     int
	f34     int
	f35     int
	f36     int
	f37     int
	f38     int
	f39     int
	f40     int
	f41     int
	f42     int
	f43     int
	f44     int
	f45     int
	f46     int
	f47     int
	f48     int
	f49     int
	f50     int
	f51     int
	f52     int
	f53     int
	f54     int
	f55     int
	f56     int
	f57     int
	f58     int
	f59     int
	f60     int
	f61     int
	f62     int
	f63     int
	tail    int @[json: 'renamed'; required]
}

const missing_required_field_inputs = ['{"head":1,"ignored":0}', '{"head":1,"renamed":2}',
	'{"head":null,"ignored":0,"renamed":2}']!

fn test_shared_struct_decode_state_tracks_fields_beyond_mask_and_skips() {
	text := '{"unknown":{"nested":[1,2]},"head":1,"ignored":false,"renamed":2}'
	value := json2.decode[SharedDecodeState](text)!
	assert value.head == 1
	assert value.ignored == 0
	assert value.tail == 2
	mut buffer := json2.DecodeBuffer{}
	reused := json2.decode_reuse[SharedDecodeState](text, mut buffer)!
	assert reused == value
	for invalid in missing_required_field_inputs {
		json2.decode[SharedDecodeState](invalid) or {
			assert err.msg().contains('required field')
			continue
		}
		assert false, 'required field should have been rejected'
	}
	json2.decode[SharedDecodeState]('{"head":1,"ignored":0,"renamed":') or {
		return
	}
	assert false, 'truncated input should have been rejected'
}

// `Any` here is a main sum type, distinct from `json2.Any`.
type Any = string | f32 | bool

fn test_main_sum_type_str_does_not_use_the_imported_homonym() {
	values := [Any('hi'), Any(true)]
	assert values.str() == "[Any('hi'), Any(true)]"
	assert '${Any(true)}' == 'Any(true)'
	assert json2.Any('x').str() == 'x'
}

fn test_decode_into_main_sum_type_named_any() {
	assert json2.decode[Any]('"hi"')! == Any('hi')
	assert json2.decode[Any]('true')! == Any(true)
	assert json2.decode[Any]('1.5')! == Any(f32(1.5))
}

fn test_decode_arrays_into_main_sum_type_named_any() {
	assert json2.decode[[]Any]('["hi",true,1.5]')! == [Any('hi'), Any(true), Any(f32(1.5))]
	assert json2.decode[[][]Any]('[["hi"],[true]]')! == [[Any('hi')], [Any(true)]]
	assert json2.decode[[]json2.Any]('["hi",true]')! == [json2.Any('hi'), json2.Any(true)]
}

fn test_decode_nested_fixed_arrays_into_main_sum_type_named_any() {
	decoded := json2.decode[[][2]Any]('[["hi",true],[1.5,"bye"]]')!
	assert decoded.len == 2
	first := decoded[0]
	second := decoded[1]
	assert first[0] == Any('hi')
	assert first[1] == Any(true)
	assert second[0] == Any(f32(1.5))
	assert second[1] == Any('bye')
}

fn test_decode_nested_maps_into_main_sum_type_named_any() {
	decoded := json2.decode[[]map[string]Any]('[{"a":"hi"},{"b":true}]')!
	a := decoded[0]['a'] or { panic('missing a') }
	b := decoded[1]['b'] or { panic('missing b') }
	assert a == Any('hi')
	assert b == Any(true)
	assert json2.decode[map[string][2]Any]('{"a":["hi",true]}')!['a'][1] == Any(true)
}

type NullOrText = json2.Null | string

type NullAlias = json2.Null

type AliasOrText = NullAlias | string

type OptionalNullOrText = ?json2.Null | string

type NullArrayOrText = []json2.Null | string

struct NullablePatch {
	name ?NullOrText
	nick ?NullOrText
	bio  ?NullOrText
}

fn test_sumtype_null_encodes_as_json_null() {
	assert json2.encode(NullOrText(json2.null)) == 'null'
	assert json2.encode(NullOrText('x')) == '"x"'
	assert json2.encode(AliasOrText(NullAlias{})) == 'null'
	assert json2.encode(OptionalNullOrText(?json2.Null(json2.null))) == 'null'
	assert json2.encode(NullArrayOrText([json2.null])) == '[null]'
	assert json2.encode([NullOrText(json2.null), NullOrText('x')]) == '[null,"x"]'
	assert json2.encode({
		'name': NullOrText(json2.null)
	}) == '{"name":null}'
	assert json2.encode(NullablePatch{
		name: NullOrText(json2.null)
		nick: NullOrText('x')
	}) == '{"name":null,"nick":"x"}'
}

fn test_sumtype_null_decodes_into_null_variant() ! {
	assert json2.decode[NullOrText]('null')! is json2.Null
	assert json2.decode[AliasOrText]('null')! is NullAlias
	values := json2.decode[[]NullOrText]('[null,"x"]')!
	assert values[0] is json2.Null
	assert values[1] == NullOrText('x')
	assert json2.encode(values) == '[null,"x"]'
}

const data = '
{
  "comments": {
    "26788945": {
      "id": "26788945",
      "message": "some comment 1"
    },
    "26788946": {
      "id": "26788946",
      "message": "some comment 2"
    },
    "26788947": {
      "id": "26788947",
      "message": "some comment 3"
    }
  },
  "comments2": {
    "26788945": true,
    "26788946": false,
    "26788947": true
  },
  "comments3": {
    "26788945": 1,
    "26788946": 2,
    "26788947": 3
  }
}
'

pub struct Comment {
	id      string
	message string
}

struct Comments {
mut:
	comments  map[string]Comment
	comments2 map[string]bool
	comments3 map[string]int
}

fn test_decode_string_keyed_maps() {
	mut root := json2.decode[Comments](data)!
	assert root.comments.len == 3
	assert root.comments['26788945']!.id == '26788945'
	assert root.comments['26788946']!.id == '26788946'
	assert root.comments['26788947']!.id == '26788947'

	assert root.comments2['26788945']! == true
	assert root.comments2['26788946']! == false
	assert root.comments2['26788947']! == true

	assert root.comments3['26788945']! == 1
	assert root.comments3['26788946']! == 2
	assert root.comments3['26788947']! == 3
}

struct IntegerKeyFields {
	names    map[int]string
	numbers  map[int]int
	nested   map[int]map[int]string
	optional map[int]?int
}

fn test_decode_integer_map_keys() {
	names := json2.decode[map[int]string]('{"1":"a","-2":"b"}')!
	assert names.len == 2
	assert names[1] == 'a'
	assert names[-2] == 'b'
	numbers := json2.decode[map[int]int]('{"7":3}')!
	assert numbers[7] == 3
	fields := json2.decode[IntegerKeyFields]('{"names":{"1":"a"},"numbers":{"7":3},"nested":{"2":{"3":"c"}},"optional":{"4":null,"5":6}}')!
	assert fields.names[1] == 'a'
	assert fields.numbers[7] == 3
	assert fields.nested[2][3] == 'c'
	assert fields.optional.len == 2
	assert 4 in fields.optional
	assert fields.optional[4] == none
	present := fields.optional[5]
	assert present? == 6
}

fn test_decode_wide_integer_map_keys() {
	signed := json2.decode[map[i64]string]('{"-9223372036854775808":"min","9223372036854775807":"max"}')!
	assert signed[i64(-9223372036854775807) - 1] == 'min'
	assert signed[i64(9223372036854775807)] == 'max'
	unsigned := json2.decode[map[u64]string]('{"18446744073709551615":"max"}')!
	assert unsigned[u64(18446744073709551615)] == 'max'
	middle := json2.decode[map[u32]int]('{"4294967295":8}')!
	assert middle[u32(4294967295)] == 8
	small := json2.decode[map[u8]int]('{"255":7}')!
	assert small[u8(255)] == 7
}

fn test_decode_rune_map_keys() {
	runes := json2.decode[map[rune]int]('{"a":2}')!
	assert runes[rune(97)] == 2
}

struct CrossVerifyResult {
	confusion_matrix_map map[string]map[string]f64
}

fn test_main() {
	_ := json2.decode[CrossVerifyResult]('') or {
		assert err.msg().contains('1:1: Invalid json: empty string')
		return
	}
	assert false
}

fn decode_any_issue_24128(j string) !json2.Any {
	return json2.decode[json2.Any](j)
}

fn decode_map_issue_24128(j string) !map[string]json2.Any {
	return json2.decode[map[string]json2.Any](j)
}

const any_object_inputs = [
	'{}',
	'{"a":"b"}',
	'{"a":1}',
	'{"a":3.14}',
	'{"a":{"b":"c"}}',
	'{"a":true}',
]!

fn test_decode_any_and_map_any_in_same_program() {
	for payload in any_object_inputs {
		decoded_any := decode_any_issue_24128(payload)!
		decoded_map := decode_map_issue_24128(payload)!

		match decoded_any {
			map[string]json2.Any {
				assert decoded_any.str() == decoded_map.str()
			}
			else {
				assert false
			}
		}
	}
}

fn test_decode_map_any_keeps_numeric_values() {
	payload := {
		'sub': json2.Any('453636')
		'aud': json2.Any('Coachonko')
		'iss': json2.Any('Coachonko')
		'nbf': json2.Any(1688229809)
		'iat': json2.Any(1688229809)
		'jti': json2.Any('e0a26a81-9cc0-4f52-b672-4f6f3d3b44a5')
		'exp': json2.Any(1688273009)
	}
	encoded := json2.encode(payload)
	decoded := json2.decode[map[string]json2.Any](encoded)!

	assert decoded.len == payload.len
	assert 'sub' in decoded
	assert 'aud' in decoded
	assert 'iss' in decoded
	assert 'nbf' in decoded
	assert 'iat' in decoded
	assert 'jti' in decoded
	assert 'exp' in decoded

	assert decoded['sub']!.str() == '453636'
	assert decoded['aud']!.str() == 'Coachonko'
	assert decoded['iss']!.str() == 'Coachonko'
	assert decoded['jti']!.str() == 'e0a26a81-9cc0-4f52-b672-4f6f3d3b44a5'
	assert decoded['nbf']!.f64() == f64(1688229809)
	assert decoded['iat']!.f64() == f64(1688229809)
	assert decoded['exp']!.f64() == f64(1688273009)
}

struct PlainStructEncoding {
	name     string @[json: 'display"name']
	optional ?int
	zero     int    @[omitempty]
	hidden   string @[skip]
	ignored  string @[json: '-']
	forced   ?bool  @[required]
}

struct PlainStructEnvelope[T] {
	value T
}

struct PlainStructSibling {
	name string @[json: 'other_name']
}

fn test_plain_struct_encoding_keeps_metadata_and_nested_wrappers() {
	value := PlainStructEncoding{
		name:    'quoted'
		hidden:  'must not appear'
		ignored: 'must not appear either'
		forced:  none
	}
	expected := '{"display\\"name":"quoted","forced":null}'
	assert json2.encode(value) == expected
	assert json2.encode(PlainStructEnvelope[PlainStructEncoding]{ value: value }) == '{"value":${expected}}'
	assert json2.encode(PlainStructEnvelope[PlainStructSibling]{ value: PlainStructSibling{ name: 'sibling' } }) == '{"value":{"other_name":"sibling"}}'
	mut appended := 'prefix:'.bytes()
	json2.encode_append(value, mut appended)
	assert appended.bytestr() == 'prefix:${expected}'
	pretty := json2.encode(value, prettify: true)
	assert pretty == '{\n    "display\\"name": "quoted",\n    "forced": null\n}'
}

struct BuiltinNamedFields {
	i64    i64
	u64    u64
	f32    f32
	f64    f64
	int    int
	i8     i8
	u8     u8
	i16    i16
	bool   bool
	string string
	rest   []string
}

struct SingleBuiltinNamedField {
	i64 i64 @[json: 'number']
}

struct EmbeddedBuiltinNamedFields {
	BuiltinNamedFields
	extra string
}

fn test_encode_fields_named_after_builtin_types() {
	value := BuiltinNamedFields{
		i64:    1
		u64:    2
		f32:    3
		f64:    4
		int:    5
		i8:     6
		u8:     7
		i16:    8
		bool:   true
		string: 'text'
		rest:   ['a']
	}
	expected := '{"i64":1,"u64":2,"f32":3,"f64":4,"int":5,"i8":6,"u8":7,"i16":8,"bool":true,"string":"text","rest":["a"]}'
	assert json2.encode(value) == expected
	assert json2.encode(SingleBuiltinNamedField{ i64: 9 }) == '{"number":9}'
	assert json2.encode(EmbeddedBuiltinNamedFields{
		BuiltinNamedFields: value
		extra:              'z'
	}) == expected[..expected.len - 1] + ',"extra":"z"}'
	$for field in BuiltinNamedFields.fields {
		assert !field.is_embed
	}
}

// The expected strings are the output of `encode_pretty` in the removed cJSON based
// `json` module for the same values.

struct LayoutInner {
	a int
	b []int
}

struct LayoutEmpty {}

struct LayoutOuter {
	name   string
	inner  LayoutInner
	list   []LayoutInner
	empty  LayoutEmpty
	m      map[string]int
	em     map[string]int
	nested [][]int
	objs   map[string]LayoutInner
	strs   []string
	f      f64
}

fn layout_values() LayoutOuter {
	return LayoutOuter{
		name:   'x\ty'
		inner:  LayoutInner{1, [1, 2]}
		list:   [LayoutInner{2, []}, LayoutInner{3, [4]}]
		m:      {
			'k': 1
		}
		nested: [[1, 2], []int{}, [3]]
		objs:   {
			'o': LayoutInner{6, [7]}
		}
		strs:   ['a', 'b']
		f:      1.5
	}
}

fn test_legacy_layout() {
	assert json2.encode(layout_values(), prettify: true, legacy_layout: true) == '{\n\t"name":\t"x\\ty",\n\t"inner":\t{\n\t\t"a":\t1,\n\t\t"b":\t[1, 2]\n\t},\n\t"list":\t[{\n\t\t\t"a":\t2,\n\t\t\t"b":\t[]\n\t\t}, {\n\t\t\t"a":\t3,\n\t\t\t"b":\t[4]\n\t\t}],\n\t"empty":\t{\n\t},\n\t"m":\t{\n\t\t"k":\t1\n\t},\n\t"em":\t{\n\t},\n\t"nested":\t[[1, 2], [], [3]],\n\t"objs":\t{\n\t\t"o":\t{\n\t\t\t"a":\t6,\n\t\t\t"b":\t[7]\n\t\t}\n\t},\n\t"strs":\t["a", "b"],\n\t"f":\t1.5\n}'
	assert json2.encode(LayoutEmpty{}, prettify: true, legacy_layout: true) == '{\n}'
	assert json2.encode([[LayoutInner{}]], prettify: true, legacy_layout: true) == '[[{\n\t\t\t"a":\t0,\n\t\t\t"b":\t[]\n\t\t}]]'
	assert json2.encode([1, 2]!, prettify: true, legacy_layout: true) == '[1, 2]'
}

fn test_legacy_layout_needs_prettify() {
	assert json2.encode(layout_values(), legacy_layout: true) == json2.encode(layout_values())
}

struct JoseHeader {
pub mut:
	cty ?string
	alg string
	typ string = 'JWT'
}

type OptionElem = int | ?int

type OptionName = ?string | int

fn test_encode_omits_absent_optional_string() {
	res := json2.encode(JoseHeader{ alg: 'HS256' })
	assert res == '{"alg":"HS256","typ":"JWT"}'
}

fn test_option_sumtype_variants() {
	empty := ?int(none)
	// Like the removed module, a `none` option variant is written as `{}`.
	assert json2.encode([OptionElem(1), OptionElem(empty), 3]) == '[1,{},3]'
	assert json2.encode([OptionElem(1), OptionElem(?int(5)), 3]) == '[1,5,3]'
	no_name := ?string(none)
	assert json2.encode(OptionName(no_name)) == '{}'
	assert json2.encode(OptionName(?string('x"y'))) == '"x\\"y"'
}

fn test_option_values_outside_struct_fields() {
	none_int := ?int(none)
	assert json2.encode(none_int) == 'null'
	assert json2.encode(?int(7)) == '7'
	assert json2.encode([?int(1), none, 3]) == '[1,null,3]'
	assert json2.encode({
		'a': ?int(1)
		'b': none
	}) == '{"a":1,"b":null}'
}

struct Disk {
	dev  string
	size ?struct {
		value u64
	}
}

fn test_encode_present_anonymous_struct() {
	disk := Disk{
		size: struct {
			value: 123
		}
	}
	disk_str := json2.encode[Disk](disk)
	assert disk_str == '{"dev":"","size":{"value":123}}'
}

fn test_encode_absent_anonymous_struct() {
	disk := Disk{}
	disk_str := json2.encode[Disk](disk)
	assert disk_str == '{"dev":""}'
}

type Enabled = bool

struct BooleanOptions {
	plain          bool
	enabled        bool     @[json: 'isEnabled'; omitempty]
	aliased        Enabled  @[omitempty]
	optional       ?bool    @[omitempty]
	optional_alias ?Enabled @[omitempty]
}

struct EmbeddedBooleanOptions {
	BooleanOptions
	name string
}

fn test_omitempty_false_boolean_fields() {
	assert json2.encode(BooleanOptions{}) == '{"plain":false}'
	assert json2.encode(BooleanOptions{ optional: false }) == '{"plain":false}'
	assert json2.encode(BooleanOptions{ optional_alias: Enabled(false) }) == '{"plain":false}'
	assert json2.encode(BooleanOptions{ optional_alias: Enabled(true) }) == '{"plain":false,"optional_alias":true}'
	assert json2.encode(BooleanOptions{
		enabled:  true
		aliased:  Enabled(true)
		optional: true
	}) == '{"plain":false,"isEnabled":true,"aliased":true,"optional":true}'
}

fn test_omitempty_false_booleans_in_embedded_structs() {
	assert json2.encode(EmbeddedBooleanOptions{
		BooleanOptions: BooleanOptions{ optional: false }
		name:           'example'
	}) == '{"plain":false,"name":"example"}'
}

type EncodedInt = int

struct EncodedIntegerWidths {
	value int
	alias EncodedInt
	small i32
}

fn test_encode_int_preserves_its_width() {
	values := if sizeof(int) == 8 {
		[int(i64(2147483648)), int(i64(-2147483649)), int(max_i64), int(min_i64)]
	} else {
		[int(max_i32), int(min_i32)]
	}
	for value in values {
		expected := i64(value).str()
		assert json2.encode(value) == expected
		assert json2.encode(EncodedInt(value)) == expected
		assert json2.encode([value]) == '[${expected}]'
		assert json2.encode(map[string]int{
			'k': value
		}) == '{"k":${expected}}'
		assert json2.encode(EncodedIntegerWidths{value, EncodedInt(value), -3}) ==
			'{"value":${expected},"alias":${expected},"small":-3}'
		mut destination := 'prefix:'.bytes()
		json2.encode_append(value, mut destination)
		assert destination.bytestr() == 'prefix:${expected}'
	}
}

fn test_encode_i32_retains_its_limits() {
	assert json2.encode(max_i32) == '2147483647'
	assert json2.encode(min_i32) == '-2147483648'
}

// Like the removed `json` module, a rune is encoded as a JSON string of its
// character, and decoded from one.

type Letter = rune

struct RuneHolder {
	ch     rune
	chars  []rune
	opt    ?rune
	by_key map[string]rune
	letter Letter
}

struct NumberHolder {
	a u32
	b i32
	c int
}

fn test_encode_rune() {
	assert json2.encode(`a`) == '"a"'
	holder := RuneHolder{
		ch:     `é`
		chars:  [`x`, `😀`]
		opt:    `"`
		by_key: {
			'k': `\n`
		}
		letter: Letter(`z`)
	}
	assert json2.encode(holder) == '{"ch":"é","chars":["x","😀"],"opt":"\\"","by_key":{"k":"\\n"},"letter":"z"}'
	assert json2.encode(RuneHolder{ ch: `é` }, escape_unicode: true) == '{"ch":"\\u00e9","chars":[],"by_key":{},"letter":"\\u0000"}'
}

fn test_decode_rune() {
	holder := json2.decode[RuneHolder]('{"ch":"é","chars":["x","😀"],"opt":"q","by_key":{"k":"\\n"},"letter":"z"}')!
	assert holder.ch == `é`
	assert holder.chars == [`x`, `😀`]
	assert holder.opt? == `q`
	assert holder.by_key['k'] == `\n`
	assert holder.letter == Letter(`z`)
	assert json2.decode[rune]('"z"')! == `z`
	assert json2.decode[rune]('"xyz"')! == `x`
	assert json2.decode[rune]('""')! == rune(0)
	assert json2.decode[rune]('97')! == `a`
	original := RuneHolder{
		ch:    `ü`
		chars: [`1`]
		opt:   `?`
	}
	assert json2.decode[RuneHolder](json2.encode(original, escape_unicode: true))! == original
}

fn test_integers_stay_numbers() {
	numbers := NumberHolder{
		a: 4000000000
		b: -5
		c: 7
	}
	assert json2.encode(numbers) == '{"a":4000000000,"b":-5,"c":7}'
	assert json2.decode[NumberHolder]('{"a":4000000000,"b":-5,"c":7}')! == numbers
}

union NumberOrBytes {
	number u64
	bytes  [8]u8 @[skip]
}

fn test_encode_fixed_array() {
	assert json2.encode([u8(1), 2, 3]!) == '[1,2,3]'
}

fn test_encode_union_with_skipped_fixed_array_field() {
	decoded := json2.decode[NumberOrBytes]('{"number":256}')!

	unsafe {
		assert decoded.bytes == [u8(0), 1, 0, 0, 0, 0, 0, 0]!
	}
	assert json2.encode(decoded) == '{"number":256}'
}

struct RefArrayItem {
	a int
}

fn ref_array_item(value int, is_nil bool) &RefArrayItem {
	return if is_nil {
		unsafe { nil }
	} else {
		&RefArrayItem{
			a: value
		}
	}
}

fn test_json2_encode_array_of_references_with_nil() {
	value := [
		ref_array_item(1, false),
		ref_array_item(0, true),
		ref_array_item(2, false),
	]
	assert json2.encode(value) == '[{"a":1},null,{"a":2}]'
}
