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
	got := json2.decode_json5[[2]int]('[1, 2, 3]')!
	assert got == [1, 2]
	got2 := json2.decode_json5[[3]int]('[1]')!
	assert got2 == [1, 0, 0]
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
	below := '0x' + 'f'.repeat(13) + 'b' + 'f'.repeat(242)
	tie := '0x' + 'f'.repeat(13) + 'c' + '0'.repeat(242)
	assert math.f64_bits(json2.decode_json5[f64](below)!) == u64(0x7fefffffffffffff)
	for text in [tie, '0x1' + '0'.repeat(256), '0x' + 'f'.repeat(1024)]! {
		assert math.is_inf(json2.decode_json5[f64](text)!, 1)
		assert math.is_inf(json2.decode_json5[f64]('-' + text)!, -1)
		assert math.is_inf(json2.parse(text, json5: true)!.f64(), 1)
	}
	assert json2.decode_json5[f64]('0x' + '0'.repeat(1024))! == 0.0
}

fn test_decode_hexadecimal_integer_range_checks() {
	assert json2.decode_json5[u64]('0xffffffffffffffff')! == u64(0xffffffffffffffff)
	assert json2.decode_json5[i64]('-0x8000000000000000')! == i64(-9223372036854775807 - 1)
	for text in ['0x10000000000000000', '-0x10000000000000000'] {
		json2.decode_json5[u64](text) or { continue }
		assert false, 'expected unsigned integer overflow: ${text}'
	}
	for text in ['0x8000000000000000', '-0x8000000000000001', '0x10000000000000000'] {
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

fn test_json5_syntax_is_opt_in() {
	for text in ['{a: 1}', r'{\u0061: 1}', "'value'", '[1,]', '// comment\n1', '0x10', '+1', '.5',
		'5.', 'Infinity', 'NaN'] {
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

fn test_json5_decode_rejects_escaped_value_keywords() {
	for text in [r'\u0074rue', r'f\u0061lse', r'\u006eull', r'Inf\u0069nity', r'+Inf\u0069nity',
		r'N\u0061N', r'-N\u0061N'] {
		json2.decode_json5[json2.Any](text) or {
			assert err is json2.JsonScanError
			continue
		}
		assert false, 'expected an escaped value keyword to fail: ${text}'
	}
}

fn test_json5_decode_rejects_numeric_and_signed_object_keys() {
	for key in ['0', '42', '0x10', '0XAB', '1.25', '.5', '5.', '1e2', '+42', '-42', '+0x10', '-0x10',
		'+.5', '-.5', '+Infinity', '-Infinity', '+NaN', '-NaN', '+Invalid', '-NaNother'] {
		for text in ['{' + key + ':1}', '{before:0,' + key + ':1}', '{nested:{' + key + ':1}}',
			'[{' + key + ':1}]'] {
			json2.decode_json5[json2.Any](text) or {
				assert err is json2.JsonScanError
				assert err.msg().contains('expected an object key')
				continue
			}
			assert false, 'expected invalid object key to fail: ${text}'
		}
		// Quoted numeric and signed keys remain ordinary strings.
		for quote in ['"', "'"] {
			values := json2.decode_json5[map[string]int]('{' + quote + key + quote + ':1}')!
			assert values[key] == 1
		}
		json2.decode_json5[map[string]int]('{' + key + ':1}') or { continue }
		assert false, 'typed decoding accepted an invalid object key: ${key}'
	}
}

fn test_json5_decode_rejects_leading_zero_decimals() {
	for sign in ['', '+', '-'] {
		for digits in ['00', '01', '007', '08', '09', '00.5', '01.5', '00e1', '01e+2'] {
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

fn test_json5_decode_rejects_unescaped_newlines() {
	for quote in ['"', "'"] {
		for separator in ['\n', '\r', '\r\n'] {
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

fn test_json5_decode_accepts_unescaped_unicode_line_separators() {
	for quote in ['"', "'"] {
		for separator in ['\u2028', '\u2029'] {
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

fn test_encode_and_decode_unicode_identifier_categories() {
	// Nl may start an identifier; Mn, Mc, Nd and Pc may continue it.
	for key in ['\u2165', '\U00010341', 'a\u1ab0', 'a\u0903', 'a\u0660', 'a\u203f', 'a\U0001d165',
		'a\U0001d7ce', 'a\u200c', 'a\u200d'] {
		value := {
			key: 1
		}
		text := json2.encode(value, json5: true, unquoted_keys: true)
		assert text == '{' + key + ':1}'
		assert json2.decode_json5[map[string]int](text)! == value
	}
	// No and Me are excluded; marks, digits and other connectors cannot start keys.
	for key in ['a\u00b2', 'a\u0488', 'a\U0001f100', '\u0903a', '\u203fa', '\u0660a', 'a-'] {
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

fn test_encode_line_separators_with_each_quote_style() {
	value := 'V\'s "quoted" 🎼\u2028next\u2029line'
	for single_quotes in [false, true] {
		for escape_unicode in [false, true] {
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
