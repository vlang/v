import json2
import math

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

struct Renamed {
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
	got := json2.encode(Renamed{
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
