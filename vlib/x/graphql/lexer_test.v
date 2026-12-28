module graphql

fn next_kind(input string) !TokenKind {
	mut lexer := Lexer.new(Source.new(input, none, none))
	token := lexer.advance()!
	return token.kind
}

fn test_punctuator_tokens() ! {
	assert next_kind('!')! == .bang
	assert next_kind('?')! == .question_mark
	assert next_kind('$')! == .dollar
	assert next_kind('&')! == .amp
	assert next_kind('(')! == .paren_l
	assert next_kind(')')! == .paren_r
	assert next_kind('...')! == .spread
	assert next_kind(':')! == .colon
	assert next_kind('=')! == .equals
	assert next_kind('@')! == .at
	assert next_kind('[')! == .bracket_l
	assert next_kind(']')! == .bracket_r
	assert next_kind('{')! == .brace_l
	assert next_kind('|')! == .pipe
	assert next_kind('}')! == .brace_r
}

fn test_ignored_characters_and_comments() ! {
	assert next_kind('\t , \n\r\n{')! == .brace_l
	assert next_kind('# only a comment')! == .eof
	assert next_kind('{ # between\n }')! == .brace_l
	mut lexer := Lexer.new(Source.new('{ # between\n }', none, none))
	lexer.advance()!
	assert lexer.advance()!.kind == .brace_r
}

fn test_names_and_locations() ! {
	mut lexer := Lexer.new(Source.new('{\n  foo_bar1\n\t_baz}', none, none))
	open := lexer.advance()!
	assert open.kind == .brace_l
	assert open.line == 1
	assert open.column == 1
	first := lexer.advance()!
	assert first.kind == .name
	assert first.value? == 'foo_bar1'
	assert first.line == 2
	assert first.column == 3
	second := lexer.advance()!
	assert second.kind == .name
	assert second.value? == '_baz'
	assert second.line == 3
	assert second.column == 2
	assert lexer.advance()!.kind == .brace_r
	assert lexer.advance()!.kind == .eof
}

fn test_carriage_return_line_counting() ! {
	for input in ['a\r\nb', 'a\rb', 'a\nb'] {
		mut lexer := Lexer.new(Source.new(input, none, none))
		assert lexer.advance()!.kind == .name
		b := lexer.advance()!
		assert b.kind == .name, input
		assert b.line == 2, input
	}
}

fn test_number_tokens() ! {
	mut lexer := Lexer.new(Source.new('0 -0 123 -123 1.25 1e3 -0.5e-2 2E+3', none, none))
	for expected in ['0', '-0', '123', '-123', '1.25', '1e3', '-0.5e-2', '2E+3'] {
		token := lexer.advance()!
		assert token.kind in [.integer, .float]
		assert token.value? == expected
	}
	assert lexer.advance()!.kind == .eof
}

fn test_malformed_numbers_are_errors() {
	for input in ['00', '01', '1.', '1e', '1e+', '1e-', '123abc', '1.2.3', '1e5e5', '-', '-x',
		'0x1'] {
		mut lexer := Lexer.new(Source.new(input, none, none))
		if _ := lexer.advance() {
			assert false, '${input}: expected a lexer error'
		} else {
			assert err.msg().len > 0
		}
	}
}

fn test_string_escapes() ! {
	for pair in [
		['\\b', '\b'],
		['\\f', '\f'],
		['\\/', '/'],
		['\\\\', '\\'],
		['\\"', '"'],
		['\\n', '\n'],
		['\\r', '\r'],
		['\\t', '\t'],
	] {
		input := '"' + pair[0] + '"'
		mut lexer := Lexer.new(Source.new(input, none, none))
		token := lexer.advance()!
		assert token.kind == .string_value
		assert token.value? == pair[1], input
	}
}

fn assert_lex_error(input string) {
	mut lexer := Lexer.new(Source.new(input, none, none))
	if _ := lexer.advance() {
		assert false, '${input}: expected a lexer error'
	} else {
		assert err.msg().len > 0, input
	}
}

fn test_invalid_string_escapes_are_errors() {
	for input in ['"\\q"', '"\\u"', '"\\u{}"', '"\\u{zz}"', '"\\u{110000}"', '"\\u{D800}"'] {
		assert_lex_error(input)
	}
	for input in ['"\\uZZZZ"', '"\\uD800"', '"unterminated', '"line\nbreak"'] {
		assert_lex_error(input)
	}
}

fn test_surrogate_pair_escape() ! {
	mut lexer := Lexer.new(Source.new('"\\uD83D\\uDE00"', none, none))
	token := lexer.advance()!
	assert token.kind == .string_value
	assert token.value? == '😀'
}

fn test_block_strings() ! {
	mut lexer := Lexer.new(Source.new('"""abc"""', none, none))
	token := lexer.advance()!
	assert token.kind == .block_string
	assert token.value? == 'abc'

	mut multiline := Lexer.new(Source.new('"""\n a\n b\n"""', none, none))
	assert multiline.advance()!.value? == 'a\nb'

	mut crlf := Lexer.new(Source.new('"""\n a\r\n b\n"""', none, none))
	assert crlf.advance()!.value? == 'a\nb'

	mut escaped := Lexer.new(Source.new('"""a\\"""b"""', none, none))
	assert escaped.advance()!.value? == 'a"""b'
}

fn test_unterminated_block_string_is_an_error() {
	mut lexer := Lexer.new(Source.new('"""abc', none, none))
	if _ := lexer.advance() {
		assert false, 'expected an unterminated block string error'
	} else {
		assert err.msg().contains('Unterminated block string')
	}
}

fn test_unexpected_characters_are_errors() {
	for input in ['%', 'é', '..', '.'] {
		mut lexer := Lexer.new(Source.new(input, none, none))
		if _ := lexer.advance() {
			assert false, '${input}: expected a lexer error'
		} else {
			assert err.msg().contains('Unexpected character'), input
		}
	}
}

fn test_is_punctuator_token_kind() {
	assert is_punctuator_token_kind(.bang)
	assert is_punctuator_token_kind(.spread)
	assert is_punctuator_token_kind(.brace_l)
	assert !is_punctuator_token_kind(.name)
	assert !is_punctuator_token_kind(.comment)
	assert !is_punctuator_token_kind(.eof)
}

fn print_bs(value string, options BlockStringOptions) string {
	return print_block_string(value, options) or { panic('print_block_string failed') }
}

fn test_is_printable_as_block_string() {
	assert is_printable_as_block_string('')
	assert is_printable_as_block_string('abc')
	assert is_printable_as_block_string('a\nb')
	assert !is_printable_as_block_string('\na')
	assert !is_printable_as_block_string('a\n')
	assert !is_printable_as_block_string('a\r\nb')
	assert !is_printable_as_block_string('  a\n  b')
	assert !is_printable_as_block_string('\f')
	assert !is_printable_as_block_string('\b')
}

fn test_print_block_string() {
	assert print_bs('abc', BlockStringOptions{}) == '"""abc"""'
	assert print_bs('  a', BlockStringOptions{}) == '"""  a"""'
	assert print_bs('a"', BlockStringOptions{}) == '"""\na"\n"""'
	assert print_bs('a\\', BlockStringOptions{}) == '"""\na\\\n"""'
	assert print_bs('a"""b', BlockStringOptions{}) == '"""a\\"""b"""'
	long := 'x'.repeat(71)
	assert print_bs(long, BlockStringOptions{}) == '"""\n${long}\n"""'
	assert print_bs(long, BlockStringOptions{ minimize: true }) == '"""${long}"""'
}

fn test_block_string_indent_across_lines() {
	assert is_printable_as_block_string('first\n  last')
	assert is_printable_as_block_string('  first\nmiddle\n  last')
	assert !is_printable_as_block_string('  two words\n  more words')
}

fn test_minimized_block_string_keeps_indentation() ! {
	value := 'first\n  second'
	printed := print_bs(value, BlockStringOptions{ minimize: true })
	mut lexer := Lexer.new(Source.new(printed, none, none))
	assert lexer.advance()!.value? == value
}

fn test_lexer_ignores_utf8_bom_between_tokens() ! {
	bom := [u8(0xef), 0xbb, 0xbf].bytestr()
	mut lexer := Lexer.new(Source.new('${bom}{${bom}field}', none, none))
	assert lexer.advance()!.kind == .brace_l
	assert lexer.advance()!.value? == 'field'
}

fn test_lexer_preserves_utf8_bom_in_string() ! {
	bom := [u8(0xef), 0xbb, 0xbf].bytestr()
	mut lexer := Lexer.new(Source.new('"x${bom}y"', none, none))
	assert lexer.advance()!.value? == 'x${bom}y'
}
