module json2

import encoding.utf8
import strings

const json5_line_terminators = ['\n', '\r', '\r\n', '\u2028', '\u2029']!
const json5_string_quotes = ['"', "'"]!
const json5_ascii_newlines = ['\n', '\r', '\r\n']!
const json5_unicode_separators = ['\u2028', '\u2029']!

fn test_parse_scalars() {
	assert parse_json5_test('null')! is Null
	assert parse_json5_test('true')!.bool()
	assert !parse_json5_test('false')!.bool()
	assert parse_json5_test('"s"')!.str() == 's'
	assert parse_json5_test("'s'")!.str() == 's'
	assert parse_json5_test('  42  ')!.int() == 42
}

fn test_parse_uppercase_hexadecimal_digits() {
	assert parse_json5_test('0xABCD')!.int() == 0xabcd
	assert parse_json5_test('-0XAB')!.int() == -171
	assert parse_json5_test('"\\uABCD"')!.str() == '\uABCD'
	assert parse_json5_test('"\\xAB"')!.str() == '\u00AB'
}

const json5_musical_score_escapes = [r'"\uD83C\uDFBC"', r"'\ud83c\udfbc'", r'"\u{1F3BC}"']!

fn test_parse_utf16_surrogate_pairs_in_strings_and_keys() {
	for text in json5_musical_score_escapes {
		decoded := parse_json5_test(text)!.str()
		assert decoded == '🎼'
		assert decoded.bytes() == [u8(0xf0), 0x9f, 0x8e, 0xbc]
	}
	assert parse_json5_test(r'"a\uD83C\uDFBC\uD83D\uDE00z"')!.str() == 'a🎼😀z'
	assert parse_json5_test(r'"\uDBFF\uDFFF"')!.str() == rune(0x10ffff).str()
	object := parse_json5_test(r'{"\uD83C\uDFBC": "\uD83D\uDE00"}')!.as_map()
	assert (object['🎼'] or { panic('missing decoded key') }).str() == '😀'
}

const json5_invalid_surrogates = [r'"\uD83C"', r'"\uDFBC"', r'"\uD83C\u0041"', r'"\uD83C\uD83C"',
	r'"\uD83Cx\uDFBC"', r'"\uD83C\uDFB"', r'"\u{D83C}"']!

fn test_parse_rejects_malformed_surrogate_escapes() {
	for text in json5_invalid_surrogates {
		parse_json5_test(text) or { continue }
		assert false, 'expected invalid surrogate escape to fail: ${text}'
	}
}

fn test_parse_empty_object_and_array() {
	obj := parse_json5_test('{}')!
	assert obj is map[string]Any
	assert (obj as map[string]Any).len == 0
	arr := parse_json5_test('[]')!
	assert arr is []Any
	assert (arr as []Any).len == 0
}

fn assert_json5_parser_accepts_typed_input(text string) {
	if _ := decode_json5[int](text) {
		assert false, 'container input must not decode as a number'
	} else {
		assert err is JsonDecodeError
		assert !err.msg().contains('maximum nesting depth')
	}
}

fn test_json5_nesting_at_max_depth_is_accepted() {
	arrays := '['.repeat(max_nesting_depth) + '0' + ']'.repeat(max_nesting_depth)
	assert_json5_parser_accepts_typed_input(arrays)

	objects := '{key:'.repeat(max_nesting_depth) + '0' + '}'.repeat(max_nesting_depth)
	assert_json5_parser_accepts_typed_input(objects)
	assert_json5_parser_accepts_typed_input(mixed_json5_nested_value(max_nesting_depth))
}

fn mixed_json5_nested_value(levels int) string {
	// Each array/object pair uses eight bytes. Reserve the scalar and terminator too.
	mut parts := strings.new_builder(levels * 4 + 2)
	for i in 0 .. levels {
		parts.write_string(if i % 2 == 0 { '[' } else { '{key:' })
	}
	parts.write_string('0')
	for i := levels - 1; i >= 0; i-- {
		parts.write_string(if i % 2 == 0 { ']' } else { '}' })
	}
	return parts.str()
}

fn commented_json5_nested_array(levels int) string {
	mut parts := strings.new_builder(levels * '[/* nested */,]'.len + 2)
	for _ in 0 .. levels {
		parts.write_string('[/* nested */')
	}
	parts.write_string('0')
	for _ in 0 .. levels {
		parts.write_string(',]')
	}
	return parts.str()
}

fn assert_json5_parser_depth_error(text string, character int) {
	if _ := decode_json5[int](text) {
		assert false, 'expected JSON5 nesting over the limit to return an error'
	} else {
		assert err is JsonScanError
		scan_error := err as JsonScanError
		assert scan_error.msg().contains('maximum nesting depth')
		assert scan_error.line == 1
		assert scan_error.character == character
	}
}

const json5_over_limit_array = '['.repeat(max_nesting_depth + 1) + '0' + ']'.repeat(max_nesting_depth + 1)
const json5_over_limit_object = '{key:'.repeat(max_nesting_depth + 1) + '0' + '}'.repeat(max_nesting_depth + 1)

fn test_json5_nesting_over_max_depth_returns_error() {
	assert_json5_parser_depth_error(json5_over_limit_array, max_nesting_depth + 1)
	assert_json5_parser_depth_error(json5_over_limit_object, max_nesting_depth * '{key:'.len + 1)
	mixed_error_character := max_nesting_depth / 2 * ('['.len + '{key:'.len) + 1
	assert_json5_parser_depth_error(mixed_json5_nested_value(max_nesting_depth + 1), mixed_error_character)
	commented_error_character := max_nesting_depth * ('['.len + '/* nested */'.len) + 1
	assert_json5_parser_depth_error(commented_json5_nested_array(max_nesting_depth + 1), commented_error_character)
}

fn test_json5_typed_decode_rejects_over_parser_limit() {
	assert_json5_parser_depth_error(json5_over_limit_array, max_nesting_depth + 1)
}

fn test_json5_nesting_guard_covers_typed_and_reused_decoding() {
	text := json5_over_limit_object
	if _ := decode_json5[int](text) {
		assert false, 'expected typed JSON5 decoding to reject over-limit nesting'
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
	mut buffer := DecodeBuffer{}
	decode_reuse[int](text, mut buffer, json5: true) or {
		assert err.msg().contains('maximum nesting depth')
		value := decode_reuse[Any]('{key: [1]}', mut buffer, json5: true)!
		assert value is map[string]Any
		return
	}
	assert false, 'expected JSON5 decode_reuse to reject over-limit nesting'
}

fn test_json5_typed_decode_selects_json5_syntax_explicitly() {
	text := "['value',]"
	assert decode_json5[[]string](text)! == ['value']
	if _ := decode[[]string](text, json5: true) {
		assert false, 'decode must continue to reject JSON5 syntax'
	}
}

fn test_json5_nesting_counts_tokens_not_delimiter_text() {
	brackets := '['.repeat(max_nesting_depth + 1)
	text := "['${brackets}']"
	value := decode_json5[Any](text) or { panic('string delimiters are not nesting: ${err.msg()}') }
	assert value is []Any
	assert (value as []Any)[0].str() == brackets
}

fn test_json5_nesting_guard_unwinds_between_sibling_containers() {
	// Strip two array layers to leave room for the sibling container.
	sub := json5_over_limit_array[2..json5_over_limit_array.len - 2]
	assert_json5_parser_accepts_typed_input('[${sub}, ${sub}]')
}

fn test_parse_nested_object() {
	doc := parse_json5_doc_test('{ a: { b: { c: 1 } } }')!
	assert doc.value('a.b.c').int() == 1
}

fn test_parse_array_of_objects() {
	doc := parse_json5_doc_test('[{ id: 1 }, { id: 2 }]')!
	assert doc.value('[0].id').int() == 1
	assert doc.value('[1].id').int() == 2
}

fn test_parse_quoted_key() {
	doc := parse_json5_doc_test('{ "a b": 1 }')!
	assert doc.value('a b').int() == 1
}

fn test_parse_quoted_numeric_keys_and_bare_keyword_keys() {
	doc := parse_json5_doc_test('{ "0x10": 1, \'42\': 2, null: 3, true: 4, Infinity: 5,
		false: 6, NaN: 7 }')!
	assert doc.value('0x10').int() == 1
	assert doc.value('42').int() == 2
	assert doc.value('null').int() == 3
	assert doc.value('true').int() == 4
	assert doc.value('Infinity').int() == 5
	assert doc.value('false').int() == 6
	assert doc.value('NaN').int() == 7
}

const json5_numeric_keys = ['42', '0x10', '.5', '-42', '+Infinity', '-NaN']!

fn test_parse_numeric_key_errors_keep_original_positions() {
	for key in json5_numeric_keys {
		parse_json5_doc_test('// heading\r\n{\n  ' + key + ': 1}') or {
			assert err is JsonScanError
			perr := err as JsonScanError
			assert perr.message == 'unexpected `${key}`, expected an object key'
			assert perr.line == 3
			assert perr.character == 3
			continue
		}
		assert false, 'expected numeric object key to fail: ${key}'
	}
}

fn test_parse_trailing_comma_in_object() {
	doc := parse_json5_doc_test('{ a: 1, b: 2, }')!
	assert doc.value('a').int() == 1
	assert doc.value('b').int() == 2
}

fn test_parse_trailing_comma_in_array() {
	doc := parse_json5_doc_test('[1, 2, ]')!
	assert doc.value('[0]').int() == 1
	assert doc.value('[1]').int() == 2
}

fn test_parse_comments_everywhere() {
	doc := parse_json5_doc_test('// leading
		{ // after brace
			a: 1, // after value
			/* block */ b: 2,
		} // trailing')!
	assert doc.value('a').int() == 1
	assert doc.value('b').int() == 2
}

fn test_parse_multi_line_block_comment() {
	doc := parse_json5_doc_test('{
		a: 1, /* line one
			line two */
		b: 2,
	}')!
	assert doc.value('b').int() == 2
}

fn test_parse_last_duplicate_key_wins() {
	doc := parse_json5_doc_test('{ a: 1, a: 2 }')!
	assert doc.value('a').int() == 2
}

fn test_parse_nan_and_infinity() {
	items := parse_json5_test('[NaN, Infinity, -Infinity]')! as []Any
	assert items[0].f64() != items[0].f64()
	assert items[1].f64() > 0.0
	assert items[2].f64() < 0.0
}

fn test_parse_error_missing_value() {
	parse_json5_test('{ a: }') or {
		assert err is JsonScanError
		return
	}
	assert false, 'expected a parse error'
}

fn test_parse_error_missing_colon() {
	parse_json5_test('{ a 1 }') or {
		assert err.msg().contains('expected `:`')
		return
	}
	assert false, 'expected a missing colon error'
}

fn test_parse_error_unclosed_object() {
	parse_json5_test('{ a: 1') or {
		assert err.msg().contains('unexpected end of input')
		return
	}
	assert false, 'expected an unclosed object error'
}

fn test_parse_error_trailing_garbage() {
	parse_json5_test('{} extra') or {
		assert err is JsonScanError
		return
	}
	assert false, 'expected a trailing garbage error'
}

fn test_parse_error_reports_position() {
	parse_json5_test('{\n  a: 1,\n  b: ,\n}') or {
		perr := err as JsonScanError
		assert perr.line == 3
		assert perr.character > 1
		return
	}
	assert false, 'expected a parse error with a position'
}

fn test_parse_empty_input() {
	parse_json5_test('') or {
		assert err.msg().contains('expected a value')
		return
	}
	assert false, 'expected an empty input error'
}

fn test_parse_bom_is_skipped() {
	assert parse_json5_doc_test('\uFEFF{ a: 1 }')!.value('a').int() == 1
}

fn parse_json5_test(text string) !Any {
	return decode_json5[Any](text)!
}

fn parse_json5_doc_test(text string) !Doc {
	return parse_text(text, json5: true)
}

fn test_scan_bom_is_skipped() {
	mut s := new_json5_scanner('\uFEFF{ a: 1 }')
	tok := s.next()!
	assert tok.kind == .lcbr
	assert tok.pos.offset == 3
}

fn test_scan_source_offsets_include_unicode_and_original_escape_lengths() {
	input := "\uFEFF/* 🎼 */ {ключ: '\\x41', other: false}"
	mut s := new_json5_scanner(input)
	for {
		tok := s.next()!
		if tok.kind == .eof {
			assert tok.pos.offset == input.len
			break
		}
		if tok.kind == .str {
			assert tok.lit == 'A'
			assert input[tok.pos.offset..s.offset] == "'\\x41'"
		}
		if tok.kind == .bool {
			position := input.index('false') or { panic('missing value') }
			assert tok.pos.offset == position
		}
	}
}

fn test_scan_source_offsets_preserve_invalid_utf8_width() {
	input := "'\xff' 1"
	mut s := new_json5_scanner(input)
	assert s.next()!.kind == .str
	assert s.next()!.pos.offset == 4
}

fn test_scan_counts_all_json5_line_terminators() {
	for separator in json5_line_terminators {
		mut s := new_json5_scanner('// heading' + separator + separator + '  false')
		tok := s.next()!
		assert tok.kind == .bool
		assert tok.pos.line == 3
		assert tok.pos.col == 3
	}
}

const json5_space_separators = [0x20, 0xa0, 0x1680, 0x2000, 0x2001, 0x2002, 0x2003, 0x2004, 0x2005,
	0x2006, 0x2007, 0x2008, 0x2009, 0x200a, 0x202f, 0x205f, 0x3000]!

fn test_scan_accepts_all_unicode_space_separators() {
	for code in json5_space_separators {
		space := rune(code).str()
		assert decode_json5[int](space + '1' + space)! == 1
		mut s := new_json5_scanner(space + '1' + space + 'true' + space)
		assert s.next()!.lit == '1'
		assert s.next()!.kind == .bool
		assert s.next()!.kind == .eof
	}
	mut s := new_json5_scanner('\u00851')
	s.next() or {
		assert err is JsonScanError
		return
	}
	assert false, 'U+0085 is not JSON5 whitespace'
}

fn test_scan_punctuation() {
	mut s := new_json5_scanner('{}[]:,')
	expected := [Json5TokenKind.lcbr, .rcbr, .lsbr, .rsbr, .colon, .comma, .eof]!
	for kind in expected {
		assert s.next()!.kind == kind
	}
}

fn test_scan_keywords() {
	mut s := new_json5_scanner('true false null Infinity NaN')
	assert s.next()!.kind == .bool
	assert s.next()!.kind == .bool
	assert s.next()!.kind == .null
	assert s.next()!.kind == .infinity
	assert s.next()!.kind == .nan
	assert s.next()!.kind == .eof
}

fn test_scan_bare_ident() {
	mut s := new_json5_scanner('someKey $_x key9')
	assert s.next()!.kind == .ident
	assert s.next()!.lit == '$_x'
	assert s.next()!.lit == 'key9'
}

fn test_scan_unicode_ident() {
	mut s := new_json5_scanner('ключ')
	tok := s.next()!
	assert tok.kind == .ident
	assert tok.lit == 'ключ'
}

fn test_scan_unicode_escapes_in_identifiers_keep_source_positions() {
	cases := {
		r'\u0061':              'a'
		r'a\u0062':             'ab'
		r'\u0024\u005f\u0030':  '$_0'
		r'\u00e9clair':         'éclair'
		r'clé\u0031':           'clé1'
		r'a\u0301\u200c\u200d': 'a\u0301\u200c\u200d'
		r'\u2165':              '\u2165'
		r'a\u0903':             'a\u0903'
		r'a\u1ab0':             'a\u1ab0'
		r'a\u0660':             'a\u0660'
		r'a\u203f':             'a\u203f'
		r'\u0074rue':           'true'
		r'f\u0061lse':          'false'
		r'\u006eull':           'null'
		r'Inf\u0069nity':       'Infinity'
		r'N\u0061N':            'NaN'
	}
	for source, expected in cases {
		mut s := new_json5_scanner(source + ': false')
		tok := s.next()!
		assert tok.kind == .ident
		assert tok.lit == expected
		assert tok.pos.offset == 0
		assert tok.pos.col == 1
		assert tok.length == source.len
		colon := s.next()!
		assert colon.kind == .colon
		assert colon.pos.offset == source.len
		assert colon.pos.col == source.runes().len + 1
		assert colon.length == 1
	}
}

const json5_invalid_identifier_escapes = [r'\u0030', r'\u0301', r'\u0903', r'\u203f', r'\u0660',
	r'\u200c', r'\u0020', r'\uD800', r'\uDC00', r'a\u00b2', r'a\u0488', r'a\u0020', r'a\u000a',
	r'a\u002f', r'a\u005c', r'\x61', r'a\x62', r'\U0061', r'\u12', r'a\u00ZZ', r'\u{61}', r'a\',
	r'\']!

fn test_scan_rejects_invalid_identifier_escapes() {
	for source in json5_invalid_identifier_escapes {
		mut s := new_json5_scanner(source)
		s.next() or {
			assert err is JsonScanError
			continue
		}
		assert false, 'expected invalid identifier escape to fail: ${source}'
	}
	mut s := new_json5_scanner('// heading\n  a' + r'\u0020')
	s.next() or {
		if err is JsonScanError {
			assert err.line == 2
			assert err.character == 4
		} else {
			assert false, err.msg()
		}
		return
	}
	assert false, 'expected an invalid identifier escape error'
}

fn test_scan_line_comment() {
	mut s := new_json5_scanner('// skip me\n42')
	tok := s.next()!
	assert tok.kind == .number
	assert tok.lit == '42'
	assert tok.pos.line == 2
}

fn test_scan_block_comment() {
	mut s := new_json5_scanner('/* a\nb */ 7')
	tok := s.next()!
	assert tok.lit == '7'
	assert tok.pos.line == 2
}

fn test_scan_unterminated_block_comment() {
	mut s := new_json5_scanner('/* never closed')
	s.next() or {
		assert err is JsonScanError
		assert err.msg().contains('unterminated block comment')
		return
	}
	assert false, 'expected an unterminated block comment error'
}

fn test_scan_single_quoted_string() {
	mut s := new_json5_scanner("'it\\'s'")
	assert s.next()!.lit == "it's"
}

fn test_scan_escape_sequences() {
	// Each key is the JSON5 escape text as it appears in a document; each value
	// is the rune the scanner must produce for it.
	cases := {
		'\\n':        '\n'
		'\\t':        '\t'
		'\\r':        '\r'
		'\\b':        '\b'
		'\\f':        '\f'
		'\\v':        '\v'
		'\\0':        '\x00'
		'\\x41':      'A'
		'\\xAB':      '\u00AB'
		'\\u0041':    'A'
		'\\uABCD':    '\uABCD'
		'\\u{ABCD}':  '\uABCD'
		'\\u{1F600}': '\U0001F600'
		'\\q':        'q'
	}
	for escape, expected in cases {
		mut s := new_json5_scanner('"' + escape + '"')
		tok := s.next()!
		assert tok.kind == .str, 'escape ${escape}: got kind ${tok.kind}'
		assert tok.lit == expected, 'escape ${escape}: got `${tok.lit}`'
	}
}

fn test_scan_rejects_decimal_digit_escapes() {
	for quote in json5_string_quotes {
		for digit in 0 .. 10 {
			digit_escape := if digit == 0 {
				'${quote}\\00${quote}'
			} else {
				'${quote}\\${digit}${quote}'
			}
			for source in [digit_escape, '${quote}\\0${digit}${quote}']! {
				mut s := new_json5_scanner(source)
				s.next() or {
					assert err is JsonScanError
					assert err.msg().contains('digit')
					continue
				}
				assert false, 'expected digit escape in ${source} to fail'
			}
		}
		mut s := new_json5_scanner(quote + '\\0q\\x31\\u0032' + quote)
		assert s.next()!.lit == '\x00q12'
	}
}

// LF, CR, CRLF, line separator, and paragraph separator with both quote styles.
const json5_line_continuations = [
	'// heading\n  "a\\\nb" true',
	'// heading\n  "a\\\rb" true',
	'// heading\n  "a\\\r\nb" true',
	'// heading\n  "a\\\u2028b" true',
	'// heading\n  "a\\\u2029b" true',
	"// heading\n  'a\\\nb' true",
	"// heading\n  'a\\\rb' true",
	"// heading\n  'a\\\r\nb' true",
	"// heading\n  'a\\\u2028b' true",
	"// heading\n  'a\\\u2029b' true",
]!

fn test_scan_line_continuation() {
	for source in json5_line_continuations {
		mut s := new_json5_scanner(source)
		assert s.next()!.lit == 'ab'
		next := s.next()!
		assert next.kind == .bool
		assert next.pos.line == 3
		assert next.pos.col == 4
	}
}

fn test_scan_rejects_unescaped_newlines_in_strings() {
	for quote in json5_string_quotes {
		for separator in json5_ascii_newlines {
			mut s := new_json5_scanner('// heading\n  ' + quote + 'a' + separator + 'b' + quote)
			s.next() or {
				if err is JsonScanError {
					assert err.message == 'unescaped line terminator in string'
					assert err.line == 2
					assert err.character == 5
				} else {
					assert false, err.msg()
				}
				continue
			}
			assert false, 'expected an unescaped line terminator error'
		}
	}
}

fn test_scan_accepts_unescaped_unicode_line_separators_in_strings() {
	for quote in json5_string_quotes {
		for separator in json5_unicode_separators {
			mut s := new_json5_scanner(quote + 'a' + separator + 'b' + quote + ' true')
			assert s.next()!.lit == 'a' + separator + 'b'
			next := s.next()!
			assert next.kind == .bool
			assert next.pos.line == 2
			assert next.pos.col == 4
		}
	}
}

fn test_scan_unterminated_string() {
	mut s := new_json5_scanner('"abc')
	s.next() or {
		assert err.msg().contains('unterminated string')
		return
	}
	assert false, 'expected an unterminated string error'
}

fn test_scan_numbers() {
	cases := ['0', '-0', '+0', '0.', '0.5', '0.05', '0e01', '0.e+02', '.05', '-1', '+1', '.5',
		'5.', '1.5', '1e3', '1E+3', '1e-3', '0x1f', '0XFF', '0xAB', '0XCD', '+0xAD', '-0xBC', '0x00',
		'-0X01']!
	for source in cases {
		mut s := new_json5_scanner(source)
		tok := s.next()!
		assert tok.kind == .number, 'source ${source} scanned as ${tok.kind}'
		assert tok.lit == source
		assert tok.length == source.len
	}
}

const json5_number_signs = ['', '+', '-']!
const json5_leading_zero_decimals = ['00', '01', '007', '08', '09', '00.5', '01.5', '00e1', '01e+2']!

fn test_scan_rejects_leading_zero_decimals() {
	for sign in json5_number_signs {
		for digits in json5_leading_zero_decimals {
			mut s := new_json5_scanner('// heading\n  ' + sign + digits)
			s.next() or {
				if err is JsonScanError {
					assert err.message.contains('leading zero')
					assert err.line == 2
					assert err.character == 3
				} else {
					assert false, err.msg()
				}
				continue
			}
			assert false, 'expected leading-zero decimal to fail: ${sign}${digits}'
		}
	}
}

fn test_scan_signed_infinity() {
	mut s := new_json5_scanner('-Infinity')
	tok := s.next()!
	assert tok.kind == .infinity
	assert tok.lit == '-Infinity'
}

fn test_scan_hex_without_digits() {
	mut s := new_json5_scanner('0x')
	s.next() or {
		assert err.msg().contains('hexadecimal literal has no digits')
		return
	}
	assert false, 'expected a hex digit error'
}

fn test_scan_number_without_digits() {
	mut s := new_json5_scanner('-')
	s.next() or {
		assert err.msg().contains('number has no digits')
		return
	}
	assert false, 'expected a missing digits error'
}

fn test_scan_exponent_without_digits() {
	mut s := new_json5_scanner('1e')
	s.next() or {
		assert err.msg().contains('exponent has no digits')
		return
	}
	assert false, 'expected an exponent error'
}

fn test_scan_unexpected_token() {
	mut s := new_json5_scanner('@')
	s.next() or {
		assert err is JsonScanError
		return
	}
	assert false, 'expected an unexpected token error'
}

fn test_scan_unicode_whitespace() {
	// A no-break space and a zero-width no-break space (BOM) are JSON5
	// whitespace, and both may appear between tokens.
	mut s := new_json5_scanner('\u00A0\uFEFF 1')
	assert s.next()!.lit == '1'
}

fn scan_fixture(input string) Token {
	mut sc := new_scanner_from_bytes(scanner_fixture_bytes(input))
	return sc.scan()
}

fn test_str() {
	tok := scan_fixture('"test"')
	assert tok.kind == .str
	assert tok.lit.len == 4
	assert tok.lit == scanner_fixture_bytes('test')
}

fn test_str_valid_unicode_escape() {
	tok := scan_fixture(r'"\u0048"')
	assert tok.kind == .str
	assert tok.lit.len == 1
	assert tok.lit == scanner_fixture_bytes('H')
}

fn test_str_valid_unicode_escape_2() {
	tok := scan_fixture(r'"\u2714"')
	assert tok.kind == .str
	assert tok.lit.len == 3
	assert tok.lit == scanner_fixture_bytes('✔')
}

fn test_str_valid_escaped_backslashes_before_string_end() {
	tok := scan_fixture(r'"some_value \n [ ] { } ( ) , ; ? * = ! \\@ \\"')
	assert tok.kind == .str
	assert tok.lit == scanner_fixture_bytes('some_value \n [ ] { } ( ) , ; ? * = ! \\@ \\')
}

fn test_str_invalid_escape() {
	tok := scan_fixture(r'"\z"')
	assert tok.kind == .error
	assert tok.lit == scanner_fixture_bytes('invalid backslash escape')
}

fn test_str_invalid_must_be_escape() {
	for ch in important_escapable_chars {
		mut sc := Scanner{
			text: [u8(`"`), `t`, ch, `"`]
		}
		tok := sc.scan()
		assert tok.kind == .error
		assert tok.lit.bytestr() == 'character must be escaped with a backslash, replace with: \\${valid_unicode_escapes[important_escapable_chars.index(ch)]}'
	}
}

fn test_str_control_must_be_escape() {
	for ch := u8(0); ch < 0x20; ch++ {
		if ch in important_escapable_chars {
			continue
		}
		mut sc := Scanner{
			text: [u8(`"`), `t`, ch, `"`]
		}
		tok := sc.scan()
		assert tok.kind == .error
		assert tok.lit.bytestr() == 'character must be escaped with a unicode escape, replace with: \\u${ch:04x}'
	}
}

fn test_str_invalid_unicode_escape() {
	tok := scan_fixture(r'"\u010G"')
	assert tok.kind == .error
	assert tok.lit == scanner_fixture_bytes('`G` is not a hex digit')
}

fn test_str_invalid_unicode_escape_len() {
	tok := scan_fixture(r'"\u001"')
	assert tok.kind == .error
	assert tok.lit == scanner_fixture_bytes('unicode escape must have 4 hex digits')
}

fn test_str_invalid_uppercase_u() {
	tok := scan_fixture(r'"\U0000"')
	assert tok.kind == .error
	assert tok.lit == scanner_fixture_bytes('unicode endpoints must be in lowercase `u`')
}

fn test_str_missing_closing_bracket() {
	tok := scan_fixture('"incomplete')
	assert tok.kind == .error
	assert tok.lit == scanner_fixture_bytes('missing double quotes in string closing')
}

fn scanner_fixture_bytes(text string) []u8 {
	// The scanner and assertions only read these static string literals.
	return unsafe { text.str.vbytes(text.len) }
}

fn check_number_token(input string, kind TokenKind, length int) {
	expected := scanner_fixture_bytes(input)
	mut sc := new_scanner_from_bytes(expected)
	tok := sc.scan()
	assert tok.kind == kind, input
	assert tok.lit.len == length, input
	assert tok.lit == expected, input
}

fn test_int() {
	check_number_token('10', .int, 2)
}

fn test_int_negative() {
	check_number_token('-10', .int, 3)
}

fn test_float() {
	check_number_token('123.400', .float, 7)
}

fn test_float_negative() {
	check_number_token('-123.400', .float, 8)
}

fn test_int_exp() {
	check_number_token('1E22', .int, 4)
}

fn test_int_exp_negative() {
	check_number_token('1E-2', .int, 4)
}

fn test_int_exp_positive() {
	check_number_token('1E+2', .int, 4)
}

fn test_float_exp() {
	check_number_token('123.456e78', .float, 10)
}

fn test_float_exp_negative() {
	check_number_token('20.56e-5', .float, 8)
}

fn test_float_exp_positive() {
	check_number_token('20.56e+5', .float, 8)
}

fn test_number_with_space() {
	mut sc := Scanner{
		text: ' 4'.bytes()
	}
	tok := sc.scan()
	assert tok.kind == .int
	assert tok.lit.len == 1
	assert tok.lit.bytestr() == '4'
}

fn check_number_error(input string, skip_tokens int, message string) {
	mut sc := new_scanner_from_bytes(scanner_fixture_bytes(input))
	for _ in 0 .. skip_tokens {
		sc.scan()
	}
	tok := sc.scan()
	assert tok.kind == .error, input
	assert tok.lit == scanner_fixture_bytes(message), input
}

fn test_number_invalid_leading_zero() {
	check_number_error('0010', 0, 'leading zeroes in a number are not allowed')
}

fn test_number_invalid_leading_zero_negative() {
	check_number_error('-0010', 0, 'leading zeroes in a number are not allowed')
}

fn test_number_invalid_start_char() {
	check_number_error('+1', 0, 'invalid token `+`')
}

fn test_number_invalid_char() {
	check_number_error('122x', 1, 'invalid token `x`')
}

fn test_number_invalid_char_float() {
	check_number_error('122x.1', 1, 'invalid token `x`')
}

fn test_number_invalid_multiple_dot() {
	check_number_error('122.108.10', 1, 'invalid token `.`')
}

fn test_number_invalid_exp() {
	check_number_error('0.3e', 0, 'invalid exponent')
}

fn test_number_invalid_exp_with_sign() {
	check_number_error('0.3e+', 0, 'invalid exponent')
}

fn test_number_invalid_zero_exp() {
	check_number_error('0e', 0, 'invalid exponent')
}

fn test_number_invalid_dot_exp() {
	check_number_error('0.e', 0, 'invalid float')
}

fn test_number_invalid_double_exp() {
	check_number_error('2eE', 1, 'invalid token `E`')
}

fn test_null() {
	mut sc := Scanner{
		text: 'null'.bytes()
	}
	tok := sc.scan()
	assert tok.kind == .null
	assert tok.lit.len == 4
	assert tok.lit.bytestr() == 'null'
}

fn test_bool_true() {
	mut sc := Scanner{
		text: 'true'.bytes()
	}
	tok := sc.scan()
	assert tok.kind == .bool
	assert tok.lit.len == 4
	assert tok.lit.bytestr() == 'true'
}

fn test_bool_false() {
	mut sc := Scanner{
		text: 'false'.bytes()
	}
	tok := sc.scan()
	assert tok.kind == .bool
	assert tok.lit.len == 5
	assert tok.lit.bytestr() == 'false'
}

fn test_json_with_whitespace_start() {
	mut sc := Scanner{
		text: ' \n  \n\t {'.bytes()
	}
	tok := sc.scan()
	eprintln(tok)
	assert tok.kind == .lcbr
	assert tok.lit.len == 0
}

fn test_json_with_whitespace_end() {
	mut sc := Scanner{
		text: '}  \n\t'.bytes()
	}
	tok := sc.scan()
	assert tok.kind == .rcbr
	tok2 := sc.scan()
	eprintln(tok2)
	assert tok2.kind == .eof
}

struct MetadataMessage {
	text  string
	nonce string
}

fn check_metadata_tokens(input string, buffer &DecodeBuffer) {
	for info in buffer.values_info {
		if info.value_kind == .string {
			body := input[info.position + 1..info.position + info.length - 1]
			assert info.has_escape == body.contains('\\'), 'position ${info.position}'
		} else {
			assert !info.has_escape, 'position ${info.position}'
		}
	}
}

const metadata_string_sizes = [0, 1, 7, 8, 9, 15, 16, 17, 63, 64, 65, 255, 1023, 1024, 4096]!
const metadata_special_strings = ['', '"', '\\', '\x00\b\f\n\r\t', 'é😀', '/']!
const metadata_escape_modes = [false, true]!

fn test_string_metadata_roundtrips_boundaries_unicode_and_escape_positions() ! {
	mut buffer := DecodeBuffer{}
	for size in metadata_string_sizes {
		plain := 'x'.repeat(size)
		for special in metadata_special_strings {
			for text in [special + plain, plain + special, plain + special + plain]! {
				for escape_unicode in metadata_escape_modes {
					wire := ' \t' + encode(text, escape_unicode: escape_unicode)
					assert decode[string](wire)! == text, 'size ${size}'
					assert decode_reuse[string](wire, mut buffer)! == text, 'size ${size}'
					check_metadata_tokens(wire, buffer)
				}
			}
		}
	}
}

const metadata_messages = [r'{"te\u0078t":"hello","nonce":"\u0061"}', '{"text":"hello","nonce":"a"}',
	r'{"ignored":["\n",{"\u006b":"\t"},false,1,null],"text":"hello","nonce":"a"}',
	'{"text":"hello","nonce":"a","ignored":[{},[],"",0]}']!

fn test_string_metadata_tracks_keys_nested_values_and_reused_slots() ! {
	mut buffer := DecodeBuffer{}
	for _ in 0 .. 20 {
		for wire in metadata_messages {
			value := decode_reuse[MetadataMessage](wire, mut buffer)!
			assert value == MetadataMessage{ text: 'hello', nonce: 'a' }
			check_metadata_tokens(wire, buffer)
		}
		assert decode_reuse[int]('42', mut buffer)! == 42
		check_metadata_tokens('42', buffer)
		assert decode_reuse[string](r'"\n"', mut buffer)! == '\n'
		assert decode_reuse[string]('"plain"', mut buffer)! == 'plain'
		check_metadata_tokens('"plain"', buffer)
	}
}

const malformed_metadata_inputs = [r'"\x"', r'"\u12"', r'"\uQQQQ"', r'{"text":"unterminated', r'["\n"',
	r'{"text":"a\"']!

fn test_string_metadata_recovers_after_malformed_escapes_and_preserves_values() ! {
	mut buffer := DecodeBuffer{}
	retained := decode_reuse[MetadataMessage](r'{"text":"\ud83d\ude00","nonce":"old"}', mut buffer)!
	for input in malformed_metadata_inputs {
		mut rejected := false
		decode_reuse[Any](input, mut buffer) or { rejected = true }
		assert rejected
		assert decode_reuse[string]('"plain"', mut buffer)! == 'plain'
		check_metadata_tokens('"plain"', buffer)
		assert decode_reuse[string](r'"\t\u00e9"', mut buffer)! == '\té'
		check_metadata_tokens(r'"\t\u00e9"', buffer)
	}
	// Lone surrogate escapes are valid: they decode to their WTF-8 3-byte form
	// (see test_lone_surrogate_decodes_as_wtf8), so unlike the malformed inputs
	// above they are accepted, and reusing the buffer after them keeps working.
	for input, expected in {
		r'"\ud800"':       'eda080'
		r'"\udc00"':       'edb080'
		r'"\ud800\u0041"': 'eda08041'
	} {
		assert decode_reuse[Any](input, mut buffer)!.str().hex() == expected
		check_metadata_tokens(input, buffer)
		assert decode_reuse[string]('"plain"', mut buffer)! == 'plain'
		check_metadata_tokens('"plain"', buffer)
	}
	assert retained == MetadataMessage{ text: '😀', nonce: 'old' }
}

struct Json5ErrorFields {
	name  string
	count int
}

fn assert_json5_decode_error[T](input string, line int, character int, highlighted string) {
	decode_json5[T](input, strict: true) or {
		if err is JsonDecodeError {
			assert err.line == line
			assert err.character == character
			assert err.context.contains('\\e[31m${highlighted}\\e[0m'), err.context
		} else {
			assert false, err.msg()
		}
		return
	}
	assert false, 'expected a typed JSON5 decoding error'
}

fn assert_json5_decode_error_context[T](input string, line int, character int, context string) {
	decode_json5[T](input, strict: true) or {
		if err is JsonDecodeError {
			assert err.line == line
			assert err.character == character
			assert utf8.validate_str(err.context), err.context
			assert err.context == context
		} else {
			assert false, err.msg()
		}
		return
	}
	assert false, 'expected a typed JSON5 decoding error'
}

const preview_multibyte_chars = ['é', '界', '🎼']!

fn test_json5_typed_error_preview_trims_prefix_by_code_points() {
	padding := ' '.repeat(53)
	for ch in preview_multibyte_chars {
		input := "{'" + ch.repeat(75) + "': false}"
		context := '...' + ch.repeat(47) + "': \\e[31mfalse\\e[0m}\n" +
			padding + '\\e[31m~~~~~\\e[0m'
		assert_json5_decode_error_context[map[string]int](input, 1, 81, context)
	}
	input := '{' + 'é'.repeat(75) + ': false}'
	context := '...' + 'é'.repeat(48) + ': \\e[31mfalse\\e[0m}\n' +
		padding + '\\e[31m~~~~~\\e[0m'
	assert_json5_decode_error_context[map[string]int](input, 1, 79, context)
	assert_json5_decode_error_context[map[string]int]('\uFEFF' + input, 1, 79, context)
	assert_json5_decode_error_context[int]('\uFEFFfalse', 1, 1,
		'\\e[31mfalse\\e[0m\n\\e[31m~~~~~\\e[0m')
}

const preview_prefix_lengths = [44, 45, 46]!

fn test_json5_typed_error_preview_prefix_cutoff_boundary() {
	for count in preview_prefix_lengths {
		key := 'é'.repeat(count)
		input := "{'" + key + "': false}"
		prefix := if count == 46 { "...'" } else { "{'" }
		columns := if count == 46 { 53 } else { count + 5 }
		context := prefix + key + "': \\e[31mfalse\\e[0m}\n" +
			' '.repeat(columns) + '\\e[31m~~~~~\\e[0m'
		assert_json5_decode_error_context[map[string]int](input, 1, count + 6, context)
	}
}

fn test_json5_typed_error_preview_highlight_and_suffix_end_on_rune_boundaries() {
	underline := '~'.repeat(50)
	for ch in preview_multibyte_chars {
		input := "'" + ch.repeat(60) + "'"
		context := "\\e[31m'" + ch.repeat(49) + '\\e[0m' + ch.repeat(5) + '\n' +
			'\\e[31m' + underline + '\\e[0m'
		assert_json5_decode_error_context[int](input, 1, 1, context)
		trailing := 'false/*' + ch.repeat(4) + '*/'
		trailing_context := '\\e[31mfalse\\e[0m/*' + ch.repeat(3) + '\n\\e[31m~~~~~\\e[0m'
		assert_json5_decode_error_context[int](trailing, 1, 1, trailing_context)
	}
}

const preview_tab_counts = [1, 6, 7, 64]!

fn test_json5_typed_error_preview_tabs_use_visible_padding() {
	for count in preview_tab_counts {
		cutoff := count > 6
		padding := if cutoff { 51 } else { count * 8 }
		prefix := if cutoff { '...' } else { '' }
		context := prefix + ' '.repeat(if cutoff { 48 } else { count * 8 }) +
			'\\e[31mfalse\\e[0m\n' + ' '.repeat(padding) + '\\e[31m~~~~~\\e[0m'
		assert_json5_decode_error_context[int]('\t'.repeat(count) + 'false', 1, count * 8 + 1,
			context)
	}
	input := '\t'.repeat(7) + ' /*é*/ false'
	context := '...' + ' '.repeat(40) + ' /*é*/ \\e[31mfalse\\e[0m\n' +
		' '.repeat(50) + '\\e[31m~~~~~\\e[0m'
	assert_json5_decode_error_context[int](input, 1, 64, context)
	assert_json5_decode_error_context[int]("'é\tz'", 1, 1,
		"\\e[31m'é        z'\\e[0m\n\\e[31m" + '~'.repeat(12) + '\\e[0m')
}

fn test_json5_typed_error_preview_stays_on_source_line() {
	object := "{'" + 'é'.repeat(75) + "': false}"
	context := '...' + 'é'.repeat(47) + "': \\e[31mfalse\\e[0m}\n" +
		' '.repeat(53) + '\\e[31m~~~~~\\e[0m'
	for separator in json5_line_terminators {
		input := '// previous' + separator + object + separator + '// next'
		assert_json5_decode_error_context[map[string]int](input, 2, 81, context)
		assert_json5_decode_error_context[int]('{' + separator + 'name: 1}', 1, 1,
			'\\e[31m{\\e[0m\n\\e[31m~\\e[0m')
	}
	for separator in json5_unicode_separators {
		assert_json5_decode_error_context[int]("'é" + separator + "rest'", 1, 1,
			"\\e[31m'é\\e[0m\n\\e[31m~~\\e[0m")
	}
}

fn test_json5_typed_error_after_comments_uses_source_line_and_context() {
	input := "// heading\n{\n  name: 'V',\n  count: /* note */ false,\n}"
	decode_json5[Json5ErrorFields](input) or {
		if err is JsonDecodeError {
			assert err.line == 4
			assert err.character == 21
			assert err.context.starts_with('  count: /* note */ \\e[31mfalse\\e[0m,')
			assert !err.context.contains('"count"')
		} else {
			assert false, err.msg()
		}
		return
	}
	assert false, 'expected a typed JSON5 decoding error'
}

fn test_json5_typed_error_after_normalized_strings_and_keys() {
	input := "{name: '\\x41\\u0042', count: true,}"
	position := input.index('true') or { panic('missing value') }
	assert_json5_decode_error[Json5ErrorFields](input, 1, position + 1, 'true')
	quoted := "/* leading */ '\\x31'"
	assert_json5_decode_error[int](quoted, 1, 15, "'\\x31'")
}

fn test_json5_typed_error_preserves_container_source_span() {
	input := '// heading\n  { items: [1, /* note */ 2,], }'
	assert_json5_decode_error[[]int](input, 2, 3, '{ items: [1, /* note */ 2,], }')
	assert_json5_decode_error[map[string]int](input, 2, 12, '[1, /* note */ 2,]')
	assert_json5_decode_error[[]int]('// heading\n[1, /* note */ false,]', 2, 16, 'false')
}

fn test_json5_typed_error_preserves_unicode_and_bom_byte_offsets() {
	input := "\uFEFF{ 'ключ': '🎼', count: false, }"
	position := input.index('false') or { panic('missing value') }
	assert_json5_decode_error[Json5ErrorFields](input, 1, input[3..position].runes().len + 1,
		'false')
	assert_json5_decode_error[int]('\uFEFF\u00A0false', 1, 2, 'false')
	assert_json5_decode_error[int]('// heading\r\n\tfalse', 2, 9, 'false')
}

fn test_json5_typed_error_columns_count_code_points() {
	assert_json5_decode_error[map[string]int]('{é: false}', 1, 5, 'false')
	assert_json5_decode_error[map[string]int]('{界: false}', 1, 5, 'false')
	assert_json5_decode_error[map[string]int]('{e\u0301: false}', 1, 6, 'false')
	assert_json5_decode_error[map[string]int]("{'🎼': false}", 1, 7, 'false')
	assert_json5_decode_error[map[string]int]('{"é🎼": false}', 1, 8, 'false')
	assert_json5_decode_error[int]('/* 🎼 é */ false', 1, 11, 'false')
	assert_json5_decode_error[map[string]int](r'{\u00e9: false}', 1, 10, 'false')
	assert_json5_decode_error[map[string]int]('{\té:\tfalse}', 1, 20, 'false')
	for separator in json5_line_terminators {
		input := '// 🎼 é' + separator + '{é: false}'
		assert_json5_decode_error[map[string]int](input, 2, 5, 'false')
	}
}

const json5_source_mapping_inputs = ['// heading\n{count: false,}',
	"/* heading */ {name:'\\x41',count:false}"]!

fn test_json5_error_source_mapping_is_independent_of_reused_token_storage() {
	mut buffer := DecodeBuffer{}
	for input in json5_source_mapping_inputs {
		decode_reuse[Json5ErrorFields](input, mut buffer, json5: true) or {
			if err is JsonDecodeError {
				assert err.context.contains('count:')
				assert err.context.contains('\\e[31mfalse\\e[0m')
			} else {
				assert false, err.msg()
			}
			assert decode_reuse[Json5ErrorFields]("{name:'valid',count:1}", mut buffer,
				json5: true
			)!.count == 1
			continue
		}
		assert false, 'expected a typed JSON5 decoding error'
	}
}

fn test_json5_typed_error_counts_each_line_terminator_and_limits_context() {
	for separator in json5_line_terminators {
		input := '// heading' + separator + '/* another line */' + separator +
			'\tfalse' + separator + '/* following line */'
		decode_json5[int](input) or {
			if err is JsonDecodeError {
				assert err.line == 3
				assert err.character == 9
				assert err.context.starts_with('        \\e[31mfalse\\e[0m\n')
				assert !err.context.contains('heading')
				assert !err.context.contains('another line')
				assert !err.context.contains('following line')
			} else {
				assert false, err.msg()
			}
			continue
		}
		assert false, 'expected a typed JSON5 decoding error'
	}
	assert_json5_decode_error[int]('// heading\r\n\r\u2028\u2029false', 5, 1, 'false')
}

const json5_invalid_code_points = [-1, 0x110000]!

// The oracle counts and FNV-1a checksums come directly from Unicode 15.0.0
// UnicodeData.txt, independently of the generated range lookup. The generator in
// testdata/gen_json5_unicode.py prints them when regenerating the tables.
fn test_json5_identifier_categories_match_unicode_data() {
	mut start_count := 0
	mut part_count := 0
	mut start_hash := u64(0xcbf29ce484222325)
	mut part_hash := u64(0xcbf29ce484222325)
	for code in 0 .. 0x110000 {
		start := json5_is_ident_start(code)
		part := json5_is_ident_part(code)
		start_count += int(start)
		part_count += int(part)
		start_hash = (start_hash ^ u64(start)) * u64(0x100000001b3)
		part_hash = (part_hash ^ u64(part)) * u64(0x100000001b3)
	}
	assert start_count == 136342
	assert part_count == 139470
	assert start_hash == u64(8722130277568546833)
	assert part_hash == u64(2985726584840843653)
	for code in json5_invalid_code_points {
		assert !json5_is_ident_start(code)
		assert !json5_is_ident_part(code)
	}
}
