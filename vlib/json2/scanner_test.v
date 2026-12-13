module json2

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
