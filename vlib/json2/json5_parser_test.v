module json2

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

fn test_parse_utf16_surrogate_pairs_in_strings_and_keys() {
	for text in [r'"\uD83C\uDFBC"', r"'\ud83c\udfbc'", r'"\u{1F3BC}"'] {
		assert parse_json5_test(text)!.str() == '🎼'
		assert parse_json5_test(text)!.str().bytes() == [u8(0xf0), 0x9f, 0x8e, 0xbc]
	}
	assert parse_json5_test(r'"a\uD83C\uDFBC\uD83D\uDE00z"')!.str() == 'a🎼😀z'
	assert parse_json5_test(r'"\uDBFF\uDFFF"')!.str() == rune(0x10ffff).str()
	object := parse_json5_test(r'{"\uD83C\uDFBC": "\uD83D\uDE00"}')!.as_map()
	assert (object['🎼'] or { panic('missing decoded key') }).str() == '😀'
}

fn test_parse_rejects_malformed_surrogate_escapes() {
	for text in [r'"\uD83C"', r'"\uDFBC"', r'"\uD83C\u0041"', r'"\uD83C\uD83C"', r'"\uD83Cx\uDFBC"',
		r'"\uD83C\uDFB"', r'"\u{D83C}"'] {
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
	mut parts := []string{cap: levels * 2 + 1}
	for i in 0 .. levels {
		parts << if i % 2 == 0 { '[' } else { '{key:' }
	}
	parts << '0'
	for i := levels - 1; i >= 0; i-- {
		parts << if i % 2 == 0 { ']' } else { '}' }
	}
	return parts.join('')
}

fn commented_json5_nested_array(levels int) string {
	mut parts := []string{cap: levels * 2 + 1}
	for _ in 0 .. levels {
		parts << '['
		parts << '/* nested */'
	}
	parts << '0'
	for _ in 0 .. levels {
		parts << ',]'
	}
	return parts.join('')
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

fn test_json5_nesting_over_max_depth_returns_error() {
	arrays := '['.repeat(max_nesting_depth + 1) + '0' + ']'.repeat(max_nesting_depth + 1)
	objects := '{key:'.repeat(max_nesting_depth + 1) + '0' + '}'.repeat(max_nesting_depth + 1)
	assert_json5_parser_depth_error(arrays, max_nesting_depth + 1)
	assert_json5_parser_depth_error(objects, max_nesting_depth * '{key:'.len + 1)
	mixed_error_character := max_nesting_depth / 2 * ('['.len + '{key:'.len) + 1
	assert_json5_parser_depth_error(mixed_json5_nested_value(max_nesting_depth + 1), mixed_error_character)
	commented_error_character := max_nesting_depth * ('['.len + '/* nested */'.len) + 1
	assert_json5_parser_depth_error(commented_json5_nested_array(max_nesting_depth + 1), commented_error_character)
}

fn test_json5_typed_decode_rejects_over_parser_limit() {
	text := '['.repeat(max_nesting_depth + 1) + '0' + ']'.repeat(max_nesting_depth + 1)
	assert_json5_parser_depth_error(text, max_nesting_depth + 1)
}

fn test_json5_nesting_guard_covers_typed_and_reused_decoding() {
	text := '{key:'.repeat(max_nesting_depth + 1) + '0' + '}'.repeat(max_nesting_depth + 1)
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
	text := "['" + '['.repeat(max_nesting_depth + 1) + "']"
	value := decode_json5[Any](text) or { panic('string delimiters are not nesting: ${err.msg()}') }
	assert value is []Any
	assert (value as []Any)[0].str() == '['.repeat(max_nesting_depth + 1)
}

fn test_json5_nesting_guard_unwinds_between_sibling_containers() {
	sub := '['.repeat(max_nesting_depth - 1) + '0' + ']'.repeat(max_nesting_depth - 1)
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

fn test_parse_numeric_key_errors_keep_original_positions() {
	for key in ['42', '0x10', '.5', '-42', '+Infinity', '-NaN'] {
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
	for separator in ['\n', '\r', '\r\n', '\u2028', '\u2029']! {
		mut s := new_json5_scanner('// heading' + separator + separator + '  false')
		tok := s.next()!
		assert tok.kind == .bool
		assert tok.pos.line == 3
		assert tok.pos.col == 3
	}
}

fn test_scan_accepts_all_unicode_space_separators() {
	for code in [0x20, 0xa0, 0x1680, 0x2000, 0x2001, 0x2002, 0x2003, 0x2004, 0x2005, 0x2006, 0x2007,
		0x2008, 0x2009, 0x200a, 0x202f, 0x205f, 0x3000]! {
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

fn test_scan_rejects_invalid_identifier_escapes() {
	for source in [r'\u0030', r'\u0301', r'\u0903', r'\u203f', r'\u0660', r'\u200c', r'\u0020',
		r'\uD800', r'\uDC00', r'a\u00b2', r'a\u0488', r'a\u0020', r'a\u000a', r'a\u002f', r'a\u005c',
		r'\x61', r'a\x62', r'\U0061', r'\u12', r'a\u00ZZ', r'\u{61}', r'a\', r'\']! {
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
	for quote in ['"', "'"]! {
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

fn test_scan_line_continuation() {
	// LF, CR, CRLF, line separator, and paragraph separator with both quote styles.
	for source in [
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
	]! {
		mut s := new_json5_scanner(source)
		assert s.next()!.lit == 'ab'
		next := s.next()!
		assert next.kind == .bool
		assert next.pos.line == 3
		assert next.pos.col == 4
	}
}

fn test_scan_rejects_unescaped_newlines_in_strings() {
	for quote in ['"', "'"]! {
		for separator in ['\n', '\r', '\r\n']! {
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
	for quote in ['"', "'"]! {
		for separator in ['\u2028', '\u2029']! {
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

fn test_scan_rejects_leading_zero_decimals() {
	for sign in ['', '+', '-']! {
		for digits in ['00', '01', '007', '08', '09', '00.5', '01.5', '00e1', '01e+2']! {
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
