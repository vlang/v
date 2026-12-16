module jsonc

import json2

// accepted asserts that `text` parses as JSONC.
fn accepted(text string) {
	parse_text(text) or {
		assert false, 'expected `${text}` to be accepted, got: ${err.msg()}'
		return
	}
}

// rejected asserts that `text` is refused with a JSONC strictness violation,
// and returns the message so a caller can check it.
fn rejected(text string) string {
	parse_text(text) or {
		return err.msg()
	}
	assert false, 'expected `${text}` to be rejected'
	return ''
}

// first_violation returns the strictness violation `lex` finds in `text`, or an
// empty string when it finds none.
fn first_violation(text string) string {
	res := lex(text)
	found := res.violation
	if found == nil {
		return ''
	}
	return found.msg()
}

// lex_violation returns the ParseError that `lex` finds in `text`.
fn lex_violation(text string) &ParseError {
	res := lex(text)
	found := res.violation
	assert found != nil, 'expected a violation in `${text}`'
	return found
}

fn test_lex_accepts_plain_strings() {
	assert first_violation('{"a": "b"}') == ''
	assert first_violation('""') == ''
	assert first_violation('["", ""]') == ''
}

fn test_lex_accepts_every_rfc_escape() {
	// The seven escapes RFC 8259 allows without an argument, plus \uXXXX.
	assert first_violation('{"a": "\\"\\\\\\/\\b\\f\\n\\r\\t"}') == ''
	assert first_violation('{"a": "\\u00e9"}') == ''
	assert first_violation('{"a": "\\uFFFF"}') == ''
	assert first_violation('{"a": "\\u0000"}') == ''
}

fn test_lex_rejects_single_quoted_string() {
	assert rejected("{'a': 1}").contains('single-quoted string')
	assert rejected("['a']").contains('single-quoted string')
	// The position is the opening quote, and the range is the whole literal.
	assert rejected("{'a': 1}").contains('jsonc: 1:2:')
	v := lex_violation("{'a': 1}")
	assert v.pos.offset == 1
	assert v.pos.end_offset == 4
}

fn test_lex_rejects_escapes_outside_rfc() {
	assert rejected('{"a": "\\v"}').contains('not a valid JSONC escape')
	assert rejected('{"a": "\\0"}').contains('not a valid JSONC escape')
	assert rejected('{"a": "\\x41"}').contains('not a valid JSONC escape')
	assert rejected('{"a": "\\\'"}').contains('not a valid JSONC escape')
	// A JSON5 escape of any other character yields the character itself.
	assert rejected('{"a": "\\q"}').contains('not a valid JSONC escape')
}

fn test_lex_rejects_es6_unicode_escape() {
	// JSON5 accepts the ES6 `\u{...}` form, so this is the case the lexical pass
	// has to catch on its own.
	assert rejected('{"a": "\\u{1F600}"}').contains('four hexadecimal digits')
	// A short `\u` is refused by the JSON5 scanner before the pass sees it, so
	// only the fact that it is refused matters here.
	assert rejected('{"a": "\\u12"}').contains('hexadecimal')
}

fn test_lex_rejects_escaped_line_break() {
	assert rejected('{"a": "x\\\ny"}').contains('escaped line break')
}

fn test_lex_rejects_raw_control_character() {
	// The rune pass reports controls; the JSON5 scanner owns raw line terminators.
	assert first_violation('{"a": "x\ny"}').contains('control character')
	assert rejected('{"a": "x\ty"}').contains('control character')
	// A tab inside a string is a control character, unlike a tab between tokens.
	assert first_violation('{\t"a": 1}') == ''
}

fn test_lex_positions_after_all_json5_line_terminators() {
	for separator in ['\n', '\r', '\r\n', '\u2028', '\u2029'] {
		text := '/* heading' + separator + separator + ' */{"a":"\\v"}'
		v := lex_violation(text)
		start := text.index('\\v') or { panic('missing escape') }
		assert v.message.contains('not a valid JSONC escape')
		assert v.pos.line == 3
		assert v.pos.col == 10
		assert v.pos.offset == start
		assert v.pos.end_offset == start + 2
		assert text[v.pos.offset..v.pos.end_offset] == '\\v'
	}
}

fn test_lex_ignores_comment_contents() {
	// Quotes, escapes and slashes inside a comment are not string syntax.
	assert first_violation('{/* it\'s a "quote" */ "a": 1}') == ''
	assert first_violation('{/* \\uZZZZ */ "a": 1}') == ''
	assert first_violation('{// \'single\'\n"a": 1}') == ''
	assert first_violation('{/* /* nested */ */ "a": 1}') == ''
}

fn test_lex_ignores_string_contents_for_comments() {
	// A `//` inside a string is not a comment, so the quote after it closes.
	assert first_violation('{"a": "http://x"}') == ''
	assert first_violation('{"a": "/* not a comment */"}') == ''
}

fn test_lex_stops_at_unterminated_string() {
	// The JSON5 parser owns malformed input, so the pass must not report a
	// dialect problem for a literal it could not finish.
	assert first_violation('{"a": "unterminated') == ''
	assert first_violation('/* unterminated') == ''
	assert first_violation('{"a": 1') == ''
}

// ch returns `code` as a one-character string, so a test can name a code point
// without depending on how the source file encodes it.
fn ch(code int) string {
	return rune(code).str()
}

fn test_lex_accepts_rfc_whitespace() {
	assert first_violation('{"a"' + ch(0x20) + ':' + ch(0x09) + '1' + ch(0x0A) +
		'}') == ''
	// An empty document is only whitespace, and it is the parser that refuses it.
	assert first_violation(ch(0x20) + ch(0x0A) + ch(0x0D) + ch(0x09)) == ''
}

fn test_lex_rejects_json5_only_whitespace() {
	// The shared scanner skips all of these as trivia, so the token pass never
	// sees them and the raw walk is the only place they can be caught. Vertical
	// tab and form feed are the ASCII pair and U+00A0 is named in the shared
	// `is_whitespace`; the rest are Unicode space separators and line terminators.
	for code in [0x0B, 0x0C, 0xA0, 0x1680, 0x2000, 0x2001, 0x200A, 0x2028, 0x2029, 0x202F, 0x205F,
		0x3000] {
		assert first_violation('{"a"' + ch(code) + ': 1}').contains('not whitespace between JSON tokens')
	}
}

fn test_lex_rejects_an_interior_byte_order_mark() {
	// The documented exception is a leading mark, which new_cursor steps over.
	assert first_violation(ch(0xFEFF) + '{"a": 1}') == ''
	assert first_violation('{"a"' + ch(0xFEFF) + ': 1}').contains('U+FEFF')
	assert first_violation('{"a": 1' + ch(0xFEFF) + '}').contains('U+FEFF')
}

fn test_lex_allows_json5_whitespace_inside_comments_and_strings() {
	// Inside a comment the text is opaque, and inside a string the string rules
	// decide, so none of these is a whitespace question.
	for code in [0x0B, 0x0C, 0xA0, 0x3000] {
		assert first_violation('{/*' + ch(code) + '*/"a": 1}') == ''
		assert first_violation('{//' + ch(code) + '\n"a": 1}') == ''
	}
	assert first_violation('{"a": "' + ch(0xA0) + '"}') == ''
}

fn test_strip_comments_replaces_with_spaces() {
	// The expectations are stated as properties rather than as counted runs of
	// spaces, so the test does not depend on how wide the comment was.
	mut out := strip_comments('{"a": 1 /* c */}')
	assert out.len == 16
	assert out.starts_with('{"a": 1 ')
	assert out.ends_with('}')
	assert !out.contains('c')

	out = strip_comments('{"a": 1} // tail')
	assert out.len == 16
	assert out.starts_with('{"a": 1}')
	assert !out.contains('t')

	assert strip_comments('// only') == '       '
	assert strip_comments('/* only */') == '          '
	assert strip_comments('{"a": 1}') == '{"a": 1}'
}

fn test_strip_comments_preserves_byte_offsets() {
	text := '{\n  "a": 1, // one\n  /* two */ "b": 2\n}'
	out := strip_comments(text)
	assert out.len == text.len
	// The line terminators are kept, so lines do not move.
	assert out.split_into_lines().len == text.split_into_lines().len
	// And the result is still the same document.
	assert parse_text(out) or { panic(err) }.str() == '{"a":1,"b":2}'
}

fn test_strip_comments_preserves_all_line_terminator_bytes() {
	for separator in ['\n', '\r', '\r\n', '\u2028', '\u2029'] {
		prefix := '/* é🎼'
		text := prefix + separator + ' note' + separator + '*/{"a":1}'
		expected := ' '.repeat(prefix.len) + separator + ' '.repeat(5) + separator +
			'  {"a":1}'
		assert strip_comments(text) == expected
		assert strip_comments(text).len == text.len
		// Unterminated comments retain line boundaries through the end of input.
		unterminated := prefix + separator + ' tail'
		assert strip_comments(unterminated) == ' '.repeat(prefix.len) + separator + ' '.repeat(5)
	}
}

fn stripped_comment_decode_error_location(text string) (int, int) {
	json2.decode_json5[map[string]int](text, strict: true) or {
		assert err is json2.JsonDecodeError
		decode_error := err as json2.JsonDecodeError
		return decode_error.line, decode_error.character
	}
	assert false, 'expected a typed decoding error'
	return 0, 0
}

fn test_strip_comments_keeps_following_decode_error_positions() {
	for separator in ['\n', '\r', '\r\n', '\u2028', '\u2029'] {
		text := '\uFEFF/* heading' + separator + separator + ' */{"clé":false}'
		stripped := strip_comments(text)
		assert stripped.len == text.len
		original_offset := text.index('false') or { panic('missing value') }
		stripped_offset := stripped.index('false') or { panic('missing value') }
		assert stripped_offset == original_offset
		line, column := stripped_comment_decode_error_location(text)
		stripped_line, stripped_column := stripped_comment_decode_error_location(stripped)
		assert line == 3
		assert column == 11
		assert stripped_line == line
		assert stripped_column == column
	}
}

fn test_strip_comments_leaves_strings_alone() {
	assert strip_comments('{"u": "http://a//b"}') == '{"u": "http://a//b"}'
	assert strip_comments('{"a": "/* not */"}') == '{"a": "/* not */"}'
	assert strip_comments('{"a": 1}') == '{"a": 1}'
}

fn test_strip_comments_handles_unterminated_block_comment() {
	// Everything after the opening delimiter is comment, to the end of input.
	out := strip_comments('{"a": 1 /* rest')
	assert out.len == 15
	assert out.starts_with('{"a": 1 ')
	assert !out.contains('r')
	assert !out.contains('e')
	assert !out.contains('s')
	assert !out.contains('t')
	for suffix in [[u8(0xe2)], [u8(0xe2), 0x80]] {
		text := '/* tail' + suffix.bytestr()
		assert strip_comments(text) == ' '.repeat(text.len)
	}
}

fn test_strip_comments_handles_bom() {
	// The byte order mark is content, not a comment.
	assert strip_comments('\uFEFF{"a": 1}') == '\uFEFF{"a": 1}'
}

fn test_lex_positions_count_runes_not_bytes() {
	// A multi-byte character before the violation shifts the byte offset by more
	// than it shifts the column. The literal is cut off after the single quote,
	// which is the violation.
	v := lex_violation('{"é": \'')
	assert v.pos.line == 1
	// `{` `"` `é` `"` `:` `space` occupy columns 1 to 6, so the quote is column 7.
	assert v.pos.col == 7
	// The `é` is two bytes wide, so the quote is one byte further along than its
	// column: byte 7 rather than 6.
	assert v.pos.offset == 7
	assert v.pos.end_offset == 8
}

fn test_lex_positions_follow_a_comment() {
	v := lex_violation("{\n  // note\n  'a': 1\n}")
	assert v.pos.line == 3
	assert v.pos.col == 3
	// `{` is byte 0, the first newline byte 1, `// note` bytes 4 to 10, the second
	// newline byte 11, and the two spaces that follow it bytes 12 and 13.
	assert v.pos.offset == 14
}

// at_opts returns the violation that `validate` finds in `text` under `opts`, or
// nil when it finds none.
fn at_opts(text string, opts ParseOpts) &ParseError {
	return validate(text, opts)
}

// violation_in returns the ParseError that `validate` finds in `text`.
fn violation_in(text string) &ParseError {
	return validate(text, ParseOpts{})
}

fn assert_parse_error_contains(text string, message string) {
	parse_text(text) or {
		assert err.msg().contains(message), err.msg()
		return
	}
	assert false, 'expected `${text}` to be rejected'
}

fn test_validate_accepts_plain_json() {
	assert violation_in('{"a": 1, "b": [1, 2], "c": {"d": null}}') == nil
	assert violation_in('[]') == nil
	assert violation_in('{}') == nil
	assert violation_in('"a"') == nil
	assert violation_in('1') == nil
	assert violation_in('true') == nil
	assert violation_in('null') == nil
}

fn test_validate_accepts_json_numbers() {
	assert violation_in('{"a": 0}') == nil
	assert violation_in('{"a": -1}') == nil
	assert violation_in('{"a": 1.5}') == nil
	assert violation_in('{"a": -1.5e-3}') == nil
	assert violation_in('{"a": 1E+10}') == nil
	assert violation_in('{"a": 0.5}') == nil
	assert violation_in('{"a": 0e0}') == nil
	assert violation_in('{"a": 1e2}') == nil
	assert violation_in('{"a": -0}') == nil
	assert violation_in('{"a": 10}') == nil
	assert violation_in('{"a": 0.0}') == nil
	assert violation_in('[1, 2, 3]') == nil
}

fn test_validate_rejects_unquoted_keys() {
	assert violation_in('{a: 1}').message.contains('not quoted')
	assert violation_in('{$: 1}').message.contains('not quoted')
	assert violation_in('{a_b: 1}').message.contains('not quoted')
	// A key after a comma is still a key.
	assert violation_in('{"x": 1, b: 2}').message.contains('not quoted')
}

fn test_validate_escaped_unquoted_keys_keep_original_spans() {
	for key in [r'\u0061', r'clé\u0031', r'\u0074rue', r'Inf\u0069nity'] {
		text := '/* 🎼 */{\r\n  ' + key + ': 1}'
		v := violation_in(text)
		assert v != nil
		assert v.message.contains('not quoted')
		assert v.pos.line == 2
		assert v.pos.col == 3
		start := text.index(key) or { panic('missing key') }
		assert v.pos.offset == start
		assert v.pos.end_offset == start + key.len
		assert text[v.pos.offset..v.pos.end_offset] == key
		assert_parse_error_contains(text, 'not quoted')
	}
}

fn test_validate_rejects_non_string_keys() {
	assert violation_in('{1: 1}').message.contains('not quoted')
	assert violation_in('{0x10: 1}').message.contains('not quoted')
	assert violation_in('{true: 1}').message.contains('not quoted')
	assert violation_in('{false: 1}').message.contains('not quoted')
	assert violation_in('{null: 1}').message.contains('not quoted')
	assert violation_in('{Infinity: 1}').message.contains('not quoted')
	assert violation_in('{NaN: 1}').message.contains('not quoted')
}

fn test_validate_rejects_json5_numbers() {
	assert violation_in('{"a": 0x10}').message.contains('hexadecimal')
	assert violation_in('{"a": 0X10}').message.contains('hexadecimal')
	assert violation_in('{"a": .5}').message.contains('leading dot')
	assert violation_in('{"a": +1}').message.contains('leading `+`')
	assert violation_in('{"a": +0x10}').message.contains('leading `+`')
	// A `-` is legal in JSON, so a negative keeps only the form that is not.
	assert violation_in('{"a": -0x10}').message.contains('hexadecimal')
	assert violation_in('{"a": -.5}').message.contains('leading dot')
}

fn test_validate_rejects_incomplete_number_grammar() {
	// RFC 8259 wants a digit after a decimal point. The shared JSON5 scanner
	// accepts trailing dots, so validate owns these grammar failures.
	assert violation_in('{"a": 5.}').message.contains('no digit after the decimal point')
	assert violation_in('{"a": 1.}').message.contains('no digit after the decimal point')
	assert violation_in('{"a": 1.e2}').message.contains('no digit after the decimal point')
	assert violation_in('{"a": -5.E+2}').message.contains('no digit after the decimal point')
	// `1e` and `1e+` are not here on purpose: the shared scanner refuses them
	// itself, so no number token is ever produced and `validate` returns nil.
	// Through parse_text they are reported by the JSON5 parser, which is covered
	// in jsonc_test.v.
	// Inside an array too, where a number is a value rather than a key.
	assert violation_in('[1.e2]').message.contains('no digit after the decimal point')
}

fn test_validate_leaves_leading_zero_errors_to_scanner() {
	for text in ['{"a": 01}', '{"a": 00.5}', '{"a": -01}', '{"a": 00}', '[01]'] {
		// Malformed JSON5 never reaches validation through parse_text.
		assert violation_in(text) == nil
		assert_parse_error_contains(text, 'leading zero')
	}
}

fn test_validate_rejects_infinity_and_nan() {
	assert violation_in('{"a": Infinity}').message.contains('not a valid JSON value')
	assert violation_in('{"a": -Infinity}').message.contains('not a valid JSON value')
	assert violation_in('{"a": NaN}').message.contains('not a valid JSON value')
	assert violation_in('[NaN]').message.contains('not a valid JSON value')
	assert violation_in('[Infinity]').message.contains('not a valid JSON value')
}

fn test_validate_rejects_trailing_comma_by_default() {
	assert violation_in('{"a": 1,}').message.contains('trailing comma')
	assert violation_in('{"a": [1,]}').message.contains('trailing comma')
	assert violation_in('[1, 2,]').message.contains('trailing comma')
	// An empty collection has no comma at all.
	assert violation_in('{}') == nil
	assert violation_in('[]') == nil
}

fn test_validate_accepts_trailing_comma_when_asked() {
	opts := ParseOpts{
		allow_trailing_comma: true
	}
	assert at_opts('{"a": 1,}', opts) == nil
	assert at_opts('{"a": [1,]}', opts) == nil
	assert at_opts('[1, 2,]', opts) == nil
	// The option relaxes that one rule and nothing else.
	assert at_opts('{a: 1,}', opts) != nil
	assert at_opts('{"a": 0x10,}', opts) != nil
	assert at_opts('{"a": NaN,}', opts) != nil
}

fn test_validate_does_not_confuse_arrays_with_objects() {
	// A number after a comma inside an array is a value, not an unquoted key.
	assert violation_in('[1, 2, 3]') == nil
	assert violation_in('{"a": [1, {"b": [2]}]}') == nil
	// Closing brackets must pop the right container for the rule to hold.
	assert violation_in('[[1, 2], {"c": 3}]') == nil
	assert violation_in('{"a": [1], "b": 2}') == nil
	assert violation_in('{"a": [{"b": 1}]}') == nil
}

fn test_validate_reports_the_first_violation() {
	v := violation_in('{\n  "a": 0x10,\n  b: 2\n}')
	assert v.message.contains('hexadecimal')
	assert v.pos.line == 2
	assert v.pos.col == 8
}

fn test_validate_positions_recover_byte_offsets() {
	// `{\n  "a": 1,\n  b: 2\n}`: the unquoted `b` is on line 3, column 3, and the
	// byte before it are `{`, a newline, two spaces, `"a": 1,`, a newline and
	// two more spaces.
	v := violation_in('{\n  "a": 1,\n  b: 2\n}')
	assert v.message.contains('not quoted')
	assert v.pos.line == 3
	assert v.pos.col == 3
	assert v.pos.offset == 14
	assert v.pos.end_offset == 15
}

fn test_validate_positions_after_all_json5_line_terminators() {
	for separator in ['\n', '\r', '\r\n', '\u2028', '\u2029'] {
		// Unicode line separators are legal inside comments, which the rune pass ignores.
		text := '\uFEFF{/* heading' + separator + separator + ' */\tclé: 1}'
		v := violation_in(text)
		start := text.index('clé') or { panic('missing key') }
		assert v != nil
		assert v.message.contains('not quoted')
		assert v.pos.line == 3
		assert v.pos.col == 5
		assert v.pos.offset == start
		assert v.pos.end_offset == start + 'clé'.len
		assert v.pos.end_offset <= text.len
		assert text[v.pos.offset..v.pos.end_offset] == 'clé'
	}
}

fn test_validate_positions_account_for_a_byte_order_mark() {
	// The JSON5 scanner drops a leading mark before counting, so the column is
	// one less than the byte offset would suggest.
	v := violation_in('\uFEFF{"a": 0x10}')
	assert v.message.contains('hexadecimal')
	assert v.pos.line == 1
	assert v.pos.col == 7
	// Three bytes of mark, then `{"a": ` puts the literal at byte 9.
	assert v.pos.offset == 9
}

fn test_validate_byte_range_covers_the_whole_token() {
	// The range is the token's own source text, so an editor can underline it
	// and a caller can slice the original bytes out of the file.
	mut v := violation_in('{abc: 1}')
	assert v.pos.offset == 1
	assert v.pos.end_offset == 4
	v = violation_in('{"a": 0x10}')
	assert v.pos.offset == 6
	assert v.pos.end_offset == 10
	v = violation_in('{"a": 1,}')
	assert v.pos.offset == 7
	assert v.pos.end_offset == 8
}

fn test_validate_byte_range_covers_a_multibyte_token() {
	// `é` is two bytes, so a range advanced one byte at a time would end inside
	// it and hand back an invalid UTF-8 fragment.
	mut v := violation_in('{é:1}')
	assert v.message.contains('not quoted')
	assert v.pos.offset == 1
	assert v.pos.end_offset == 3
	// The bytes in that range are the character and nothing else.
	assert '{é:1}'[v.pos.offset..v.pos.end_offset] == 'é'
	assert '{é:1}'[v.pos.offset..v.pos.end_offset].bytes() == [195, 169]
	// A longer multibyte key is covered whole as well.
	v = violation_in('{aéb: 1}')
	assert v.pos.offset == 1
	assert v.pos.end_offset == 5
	assert '{aéb: 1}'[v.pos.offset..v.pos.end_offset] == 'aéb'
}

fn test_validate_positions_count_runes_not_bytes() {
	// The two multi-byte characters are legal inside quoted strings, but each
	// pushes the byte offset one further past the column.
	v := violation_in('{"é": "ü", b: 2}')
	assert v.message.contains('not quoted')
	// `{`=1 `"`=2 `é`=3 `"`=4 `:`=5 ` `=6 `"`=7 `ü`=8 `"`=9 `,`=10 ` `=11 `b`=12.
	assert v.pos.col == 12
	// The same character is byte 13, because `é` and `ü` are two bytes each.
	assert v.pos.offset == 13
	assert v.pos.end_offset == 14
}
