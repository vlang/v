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

fn test_string_metadata_roundtrips_boundaries_unicode_and_escape_positions() ! {
	mut buffer := DecodeBuffer{}
	for size in [0, 1, 7, 8, 9, 15, 16, 17, 63, 64, 65, 255, 1023, 1024, 4096] {
		plain := 'x'.repeat(size)
		for special in ['', '"', '\\', '\x00\b\f\n\r\t', 'é😀', '/'] {
			for text in [special + plain, plain + special, plain + special + plain]! {
				for escape_unicode in [false, true] {
					wire := ' \t' + encode(text, escape_unicode: escape_unicode)
					assert decode[string](wire)! == text, 'size ${size}'
					assert decode_reuse[string](wire, mut buffer)! == text, 'size ${size}'
					check_metadata_tokens(wire, buffer)
				}
			}
		}
	}
}

fn test_string_metadata_tracks_keys_nested_values_and_reused_slots() ! {
	mut buffer := DecodeBuffer{}
	for _ in 0 .. 20 {
		for wire in [r'{"te\u0078t":"hello","nonce":"\u0061"}', '{"text":"hello","nonce":"a"}',
			r'{"ignored":["\n",{"\u006b":"\t"},false,1,null],"text":"hello","nonce":"a"}',
			'{"text":"hello","nonce":"a","ignored":[{},[],"",0]}'] {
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

fn test_string_metadata_recovers_after_malformed_escapes_and_preserves_values() ! {
	mut buffer := DecodeBuffer{}
	retained := decode_reuse[MetadataMessage](r'{"text":"\ud83d\ude00","nonce":"old"}', mut buffer)!
	for input in [r'"\x"', r'"\u12"', r'"\uQQQQ"', r'{"text":"unterminated', r'["\n"', r'{"text":"a\"'] {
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
