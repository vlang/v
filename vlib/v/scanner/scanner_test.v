module scanner

import encoding.utf8
import v.pref
import v.token

fn test_power_tokens() {
	source := 'a ** b **= c'
	mut files := token.FileSet.new()
	mut file := files.add_file('power.v', source.len)
	file.index_lines(source)
	preferences := &pref.Preferences{}
	mut scanner := new_scanner(preferences, .normal)
	scanner.init(file, source)
	assert scanner.scan() == .name
	assert scanner.scan() == .power
	assert scanner.scan() == .name
	assert scanner.scan() == .power_assign
	assert scanner.scan() == .name
	assert scanner.scan() == .semicolon
	assert scanner.scan() == .eof
}

fn test_immediate_invalid_radix_digits() {
	cases := {
		'0b2': 'this binary number has unsuitable digit `2`'
		'0o8': 'this octal number has unsuitable digit `8`'
		'0xG': 'this hexadecimal number has unsuitable digit `G`'
	}
	mut files := token.FileSet.new()
	mut scanner := new_scanner(&pref.Preferences{}, .normal)
	for source, expected_message in cases {
		mut file := files.add_file('invalid_radix.v', source.len)
		file.index_lines(source)
		scanner.init(file, source)

		assert scanner.scan() == .number
		assert scanner.lit == source
		assert scanner.offset == source.len
		assert scanner.diagnostics.len == 1
		assert scanner.diagnostics[0].offset == 2
		assert scanner.diagnostics[0].message == expected_message
	}
}

fn test_all_number_prefixed_identifiers_are_reported() {
	source := '3a := 1\n4b := 2\nprintln(3a)'
	mut files := token.FileSet.new()
	mut file := files.add_file('number_prefixed_identifiers.v', source.len)
	file.index_lines(source)
	preferences := &pref.Preferences{}
	mut scanner := new_scanner(preferences, .normal)
	scanner.init(file, source)

	for scanner.scan() != .eof {
	}
	assert scanner.diagnostics.len == 3
	assert scanner.diagnostics[0].message == 'identifier name `3a` cannot start with a number'
	assert scanner.diagnostics[1].message == 'identifier name `4b` cannot start with a number'
	assert scanner.diagnostics[2].message == 'identifier name `3a` cannot start with a number'
	assert scanner.diagnostics[0].offset == 0
	assert scanner.diagnostics[0].end == 2
	assert scanner.diagnostics[1].offset == 8
	assert scanner.diagnostics[1].end == 10
	assert scanner.diagnostics[2].offset == 24
	assert scanner.diagnostics[2].end == 26
}

fn test_malformed_exponent_suffixes_are_unsuitable_digits() {
	cases := {
		'2Ea':    'this number has unsuitable digit `a`'
		'2e+foo': 'this number has unsuitable digit `f`'
	}
	mut files := token.FileSet.new()
	mut scanner := new_scanner(&pref.Preferences{}, .normal)
	for source, expected_message in cases {
		mut file := files.add_file('malformed_exponent.v', source.len)
		file.index_lines(source)
		scanner.init(file, source)

		assert scanner.scan() == .number
		assert scanner.lit == source
		assert scanner.offset == source.len
		assert scanner.diagnostics.len == 1
		assert scanner.diagnostics[0].message == expected_message
		assert scanner.diagnostics[0].offset == if source == '2Ea' {
			2
		} else {
			3
		}
	}

	mut file := files.add_file('missing_exponent.v', 2)
	file.index_lines('2E')
	scanner.init(file, '2E')
	assert scanner.scan() == .number
	assert scanner.diagnostics.len == 1
	assert scanner.diagnostics[0].message == 'exponent has no digits'
	assert scanner.diagnostics[0].offset == 1
}

fn test_invalid_string_escapes_are_reported() {
	cases := {
		r"'\uD8FF'":     r'invalid unicode point `\uD8FF`'
		r"'\U0000D8FF'": r'invalid unicode point `\U0000D8FF`'
		r"'\U00110000'": r'invalid unicode point `\U00110000`'
	}
	mut files := token.FileSet.new()
	mut scanner := new_scanner(&pref.Preferences{}, .normal)
	for source, expected_message in cases {
		mut file := files.add_file('invalid_unicode.v', source.len)
		file.index_lines(source)
		scanner.init(file, source)

		for scanner.scan() != .eof {
		}
		assert scanner.diagnostics.len == 1
		assert scanner.diagnostics[0].message == expected_message
		assert scanner.diagnostics[0].offset == source.len - 1
	}

	source := r"'\_'"
	mut file := files.add_file('unknown_escape.v', source.len)
	file.index_lines(source)
	scanner.init(file, source)

	assert scanner.scan() == .string
	assert scanner.diagnostics.len == 1
	assert scanner.diagnostics[0].message == '`_` unknown escape sequence'
	assert scanner.diagnostics[0].offset == 2
}

fn test_js_prefixed_string_is_one_token() {
	source := "js'hello V'"
	mut files := token.FileSet.new()
	mut file := files.add_file('js_string.js.v', source.len)
	file.index_lines(source)
	preferences := &pref.Preferences{}
	mut scanner := new_scanner(preferences, .normal)
	scanner.init(file, source)

	assert scanner.scan() == .string
	assert scanner.lit == source
	assert scanner.scan() == .semicolon
	assert scanner.scan() == .eof
	assert scanner.diagnostics.len == 0
}

fn test_keyword_enum_selector_inserts_semicolon() {
	source := 'assert value == .fn\nassert value == .struct'
	mut files := token.FileSet.new()
	mut file := files.add_file('keyword_enum_selector.v', source.len)
	file.index_lines(source)
	preferences := &pref.Preferences{}
	mut scanner := new_scanner(preferences, .normal)
	scanner.init(file, source)

	for expected in [token.Token.key_assert, .name, .eq, .dot, .key_fn, .semicolon, .key_assert,
		.name, .eq, .dot, .key_struct, .semicolon, .eof] {
		assert scanner.scan() == expected
	}
}

// `module` and `type` at the end of a line are identifiers: `owner := module`.
fn test_contextual_keyword_identifier_inserts_semicolon() {
	source := 'owner := module\nkind := type\nowner += kind'
	mut files := token.FileSet.new()
	mut file := files.add_file('contextual_keyword.v', source.len)
	file.index_lines(source)
	preferences := &pref.Preferences{}
	mut scanner := new_scanner(preferences, .normal)
	scanner.init(file, source)

	for expected in [token.Token.name, .decl_assign, .key_module, .semicolon, .name, .decl_assign,
		.key_type, .semicolon, .name, .plus_assign, .name, .semicolon, .eof] {
		assert scanner.scan() == expected
	}
}

fn test_leading_dot_float_inserts_semicolon() {
	source := '.5\n.25'
	mut files := token.FileSet.new()
	mut file := files.add_file('leading_dot_float.v', source.len)
	file.index_lines(source)
	mut scanner := new_scanner(&pref.Preferences{}, .normal)
	scanner.init(file, source)

	assert scanner.scan() == .number
	assert scanner.lit == '.5'
	assert scanner.scan() == .semicolon
	assert scanner.scan() == .number
	assert scanner.lit == '.25'
	assert scanner.scan() == .semicolon
	assert scanner.scan() == .eof
}

fn char_literal_diagnostics(source string) []string {
	mut files := token.FileSet.new()
	mut scanner := new_scanner(&pref.Preferences{}, .normal)
	scan_char_literal(source, mut files, mut scanner)
	return scanner.diagnostics.map(it.message)
}

fn scan_char_literal(source string, mut files token.FileSet, mut scanner Scanner) {
	mut file := files.add_file('char_literal.v', source.len)
	file.index_lines(source)
	scanner.init(file, source)
	for scanner.scan() != .eof {
	}
}

// A character literal holds one character however it is spelled: a three-digit octal
// escape is one byte, and the byte escapes of one UTF-8 sequence are one character, the
// same as in a string.
fn test_char_literal_escapes_that_spell_one_character_are_accepted() {
	mut files := token.FileSet.new()
	mut scanner := new_scanner(&pref.Preferences{}, .normal)
	for source in [
		r'`\141`',
		r'`\x61`',
		r'`\u0061`',
		r'`\U0001F680`',
		r'`\0`',
		r'`\xc3\xa9`',
		r'`\xe2\x98\x85`',
		r'`\342\230\205`',
		r'`\342\x98\205`',
		r'`\xf0\x9f\x9a\x80`',
	] {
		scan_char_literal(source, mut files, mut scanner)
		assert scanner.diagnostics.len == 0, '${source}: ${scanner.diagnostics}'
	}
}

fn test_char_literal_with_more_than_one_character_is_still_rejected() {
	for source in [
		r'`\141b`',
		r'`\x61\x62`',
		// A lead byte whose continuation bytes are missing, invalid, or overlong is not
		// one character.
		r'`\xe2\x98`',
		r'`\xe2\x98\x41`',
		r'`\xc0\x80`',
		r'`\xc3\xa9\xa9`',
	] {
		diagnostics := char_literal_diagnostics(source)
		assert diagnostics.len == 1, source
		assert diagnostics[0].ends_with('(more than one character)'), '${source}: ${diagnostics[0]}'
	}
}

fn utf8_sequence_len(lead u8) int {
	return if lead >= 0xf0 {
		4
	} else if lead >= 0xe0 {
		3
	} else {
		2
	}
}

// Byte escapes are one character exactly when they spell one well-formed UTF-8 sequence,
// which is decided here by `encoding.utf8`, independently of the scanner. The first
// continuation byte is where the lead-specific limits live (overlong forms after `E0` and
// `F0`, surrogates after `ED`, code points above U+10FFFF after `F4`), so it walks every
// boundary of those ranges for every lead byte, together with a valid and an invalid final
// continuation byte, in both hex and octal spelling.
fn test_char_literal_byte_escapes_are_one_character_only_when_well_formed_utf8() {
	second_bytes := [u8(0x7f), 0x80, 0x8f, 0x90, 0x9f, 0xa0, 0xbf, 0xc0]
	last_bytes := [u8(0x7f), 0x80, 0xbf, 0xc0]
	mut sequences := [][]u8{}
	for lead in u8(0xc0) .. u8(0xf8) {
		for second in second_bytes {
			if utf8_sequence_len(lead) == 2 {
				sequences << [lead, second]
				continue
			}
			for last in last_bytes {
				mut bytes := [lead, second]
				for bytes.len < utf8_sequence_len(lead) - 1 {
					bytes << u8(0x80)
				}
				bytes << last
				sequences << bytes
			}
		}
	}
	for bytes in sequences {
		well_formed := utf8.validate_str(bytes.bytestr())
		hex := bytes.map('\\x${it.hex()}').join('')
		octal := bytes.map('\\${it:o}').join('')
		for spelling in [hex, octal] {
			source := '`${spelling}`'
			diagnostics := char_literal_diagnostics(source)
			if well_formed {
				assert diagnostics == [], source
			} else {
				assert diagnostics.len == 1, source
				assert diagnostics[0].ends_with('(more than one character)'), '${source}: ${diagnostics[0]}'
			}
		}
	}
}

fn test_line_directives_are_recorded_only_when_enabled() {
	source := 'a := 1\n#line 42 "gen.zbr"\nb := 2\n#line x\nc := 3\n#linex\n#include <x.h>\n'
	for enabled in [false, true] {
		mut files := token.FileSet.new()
		mut file := files.add_file('line_directive.v', source.len)
		file.index_lines(source)
		preferences := &pref.Preferences{}
		mut scanner := new_scanner(preferences, .normal)
		scanner.init(file, source)
		scanner.line_directives = enabled
		for scanner.scan() != .eof {
		}
		// A malformed directive is left to the parser to report.
		assert scanner.diagnostics.len == 0
		assert file.has_line_directives() == enabled
		// Every `#line` directive, valid or not, is noted for the parser to check where it is.
		assert scanner.line_directive_offsets == if enabled {
			[source.index('#line 42') or { -1 }, source.index('#line x') or { -1 }]
		} else {
			[]int{}
		}
		position := file.logical_position_at(source.index('b :=') or { -1 })
		if enabled {
			assert position.filename == 'gen.zbr' && position.line == 42
		} else {
			assert position.filename == 'line_directive.v' && position.line == 3
		}
	}
}

fn test_lifetimes_report_missing_ownership() {
	source := "fn borrow['a](value &'a int) &'a int { return value }"
	for defines in [[]string{}, ['unrelated_define']] {
		for mode in [Mode.normal, .scan_comments, .skip_interpolation] {
			mut files := token.FileSet.new()
			mut file := files.add_file('lifetimes_without_ownership.v', source.len)
			file.index_lines(source)
			mut lexer := new_scanner(&pref.Preferences{ user_defines: defines }, mode)
			lexer.init(file, source)
			for {
				tok := lexer.scan()
				if tok == .eof {
					break
				}
			}
			assert lexer.diagnostics.len == 3
			for diagnostic in lexer.diagnostics {
				assert diagnostic.message == 'explicit lifetimes require `-ownership`'
			}
		}
	}
}

fn test_formatter_scans_named_lifetimes() {
	source := "fn borrow['a](value &'a int) &'a int { return value }"
	mut files := token.FileSet.new()
	mut file := files.add_file('lifetimes_for_formatter.v', source.len)
	file.index_lines(source)
	mut lexer := new_scanner(&pref.Preferences{ is_fmt: true }, .scan_comments)
	lexer.init(file, source)
	mut lifetimes := []string{}
	for {
		tok := lexer.scan()
		if tok == .lifetime {
			lifetimes << lexer.lit
		}
		if tok == .eof {
			break
		}
	}
	assert lexer.diagnostics.len == 0, lexer.diagnostics.str()
	assert lifetimes == ["'a", "'a", "'a"]
}

fn test_named_lifetimes_and_quoted_strings() {
	source := "fn (buffer &'a Buffer) read['a, 'b, T]() &'a T { return &buffer.value }\n" +
		"fn (mut buffer 'long Buffer) write['long]() {}\n" +
		"m['a']; m['a, b']; m['a]']; m['hello world']; m['a,\n b']; x ^ y; x ^= y\n"
	mut files := token.FileSet.new()
	mut file := files.add_file('lifetime.v', source.len)
	file.index_lines(source)
	mut scanner := new_scanner(&pref.Preferences{ user_defines: ['ownership'] }, .normal)
	scanner.init(file, source)
	mut lifetimes := []string{}
	mut literals := []string{}
	mut ops := []token.Token{}
	for {
		tok := scanner.scan()
		match tok {
			.lifetime { lifetimes << scanner.lit }
			.string { literals << scanner.lit }
			.xor, .xor_assign { ops << tok }
			.eof { break }
			else {}
		}
	}
	assert scanner.diagnostics.len == 0
	assert lifetimes == ["'a", "'a", "'b", "'a", "'long", "'long"]
	assert literals == ["'a'", "'a, b'", "'a]'", "'hello world'", "'a,\n b'"]
	assert ops == [token.Token.xor, .xor_assign]
}

fn test_named_lifetimes_before_same_line_literals() {
	mut files := token.FileSet.new()
	mut lexer := new_scanner(&pref.Preferences{ user_defines: ['ownership'] }, .normal)
	expected := ["'a", "'a", "'a"]
	mut lifetimes := []string{cap: expected.len}
	for literal in ["'!'", "']'", "')'", "'.x'", "'[]'", "'] + x'", "''", "'$'", "'\\\\'", "'\${1}'"] {
		source := "fn show['a](value &'a int) &'a int { println(${literal}); return value }"
		mut file := files.add_file('lifetime_before_literal.v', source.len)
		file.index_lines(source)
		lexer.init(file, source)
		lifetimes.clear()
		for {
			tok := lexer.scan()
			if tok == .lifetime {
				lifetimes << lexer.lit
			}
			if tok == .eof {
				break
			}
		}
		assert lexer.diagnostics.len == 0, '${source}: ${lexer.diagnostics}'
		assert lifetimes == expected, '${source}: ${lifetimes}'
	}
}

fn test_named_lifetimes_allow_comments() {
	sources := [
		"fn borrow[/* ['] */ 'a /* nested /* ' */ comment */](value &/* before */ 'a /* after */ int) &/* result */ 'a int { return value }",
		"fn borrow[\n // declaration\n 'a\n](value & // reference\n 'a int) &'a int { return value }",
		"fn borrow['a](value &'a int) &'a int { // quote ']\n return value\n}",
		"fn (receiver Reader) borrow['a](value &'a int) &'a int { // quote ']\n return value\n}",
		"interface Reader { borrow['a](value &'a int) &'a int // quote ']\n}",
		"fn borrow['a](value Slot['a]) Slot['a] { // quote ']\n return value\n}",
	]
	for mode in [Mode.normal, .scan_comments, .skip_interpolation] {
		for source in sources {
			mut files := token.FileSet.new()
			mut file := files.add_file('lifetime_comments.v', source.len)
			file.index_lines(source)
			mut lexer := new_scanner(&pref.Preferences{ user_defines: ['ownership'] }, mode)
			lexer.init(file, source)
			mut lifetimes := []string{}
			for {
				tok := lexer.scan()
				if tok == .lifetime {
					lifetimes << lexer.lit
				}
				if tok == .eof {
					break
				}
			}
			assert lexer.diagnostics.len == 0, '${source}: ${lexer.diagnostics}'
			assert lifetimes == ["'a", "'a", "'a"], '${source}: ${lifetimes}'
		}
	}
}

fn test_lifetime_like_string_expressions_remain_strings() {
	sources := ["m['a]\n b']", "Foo['a]\n b']", "m['a,\n b']", "m['a](x)']",
		"m['a]() string { return ']", "m['a] /* comment */\n b']", "m['a, b'.to_upper()]",
		"m['a, b'[..]]", "m['a, b'[0..2]]", "m['a, b' + if cond { 'x' } else { 'y' }]",
		"m['a] \${other['x']}']", "p := &'hello\nworld'", "p := &'a int { code }'[0..]",
		"x := m['a, b'] println(x)", "m['a, b']++", "m['a, b']--", "m['a, b'] += 1",
		"println(1) m['a, b']++", "p := &'hello world' println(p)",
		"for declaration in ['a int', 'a, b int'] {}",
		// Brackets in earlier literals are text, not a generic list.
		"for s in ['', '_', ']', '][', '_b', 'x]'] {\n raw := s + 'y'\n id := raw.len\n}",
		"for s in [']', '][', 'x, y', 'x]'] {\n raw := s\n id := raw\n}",
		'for s in ["a[", \'x, y\', \'x]\'] {\n raw := s\n id := raw\n}',
		"for s in [`]`, `[`, 'x]'] {\n raw := s\n id := raw\n}",
		// The block of a statement holds any other statements.
		"for x in m['a, b'] {\n for y in x {\n println(y)\n }\n}",
		"if m['a, b'] {\n defer {\n println('x')\n }\n println(1)\n}",
		"for x in m['x]'] {\n for y in x {\n println(y)\n }\n}",
		"if m['a] b'] {\n for y in x {\n println(y)\n }\n}",
		"match m['a, b'] {\n 1 { println('one') }\n else {}\n}", "foo(m['a, b'], fn () {\n for {}\n})"]
	for defines in [[]string{}, ['ownership']] {
		for source in sources {
			mut files := token.FileSet.new()
			mut file := files.add_file('lifetime_like_strings.v', source.len)
			file.index_lines(source)
			mut lexer := new_scanner(&pref.Preferences{ user_defines: defines }, .normal)
			lexer.init(file, source)
			for {
				tok := lexer.scan()
				assert tok != .lifetime, '${source}: ${lexer.lit}'
				if tok == .eof {
					break
				}
			}
			assert lexer.diagnostics.len == 0, '${source}: ${lexer.diagnostics}'
		}
	}
}

fn test_lifetime_member_boundaries_ignore_grouped_initializer_newlines() {
	source := "struct Holder['a] {
	active bool = (yes()
		&& 'a b'.contains('b'))
	flags []bool = [yes()
		&& 'c d'.contains('d')]
	nested []bool = [(yes()
		&& 'e f'.contains('f'))]
	value &&'a int
	label string = '+'
}

interface Reader {
	first() int
	second['a](p &&'a int) &'a int
}
"
	for is_fmt in [false, true] {
		defines := if is_fmt { []string{} } else { ['ownership'] }
		for mode in [Mode.normal, .scan_comments, .skip_interpolation] {
			mut files := token.FileSet.new()
			mut file := files.add_file('grouped_member_defaults.v', source.len)
			file.index_lines(source)
			mut lexer := new_scanner(&pref.Preferences{
				is_fmt:       is_fmt
				user_defines: defines
			}, mode)
			lexer.init(file, source)
			mut lifetimes := []string{}
			mut strings := []string{}
			for {
				tok := lexer.scan()
				match tok {
					.lifetime { lifetimes << lexer.lit }
					.string { strings << lexer.lit }
					.eof { break }
					else {}
				}
			}
			assert lexer.diagnostics.len == 0, lexer.diagnostics.str()
			assert lifetimes == ["'a", "'a", "'a", "'a", "'a"], lifetimes.str()
			assert strings == ["'a b'", "'b'", "'c d'", "'d'", "'e f'", "'f'", "'+'"], strings.str()
		}
	}
}

fn test_double_reference_lifetimes_on_modified_and_grouped_fields() {
	fields := [
		'pub value',
		'mut value',
		'pub mut value',
		'pub module_mut value',
		'pub volatile value',
		"pub @[tag: 'a] b'] value",
		'x, y',
		'x, /* field */ y',
		'x,\n y',
		'pub mut x, y',
		'pub: x, y',
		'mut, y',
	]
	for is_fmt in [false, true] {
		defines := if is_fmt { []string{} } else { ['ownership'] }
		for mode in [Mode.normal, .scan_comments, .skip_interpolation] {
			for field in fields {
				// Keep the operator literal immediately after each tested field.
				source := "struct Holder['a] {\n\t${field} &&'a int\n\tlabel string = '+'\n}\n"
				mut files := token.FileSet.new()
				mut file := files.add_file('modified_member_lifetimes.v', source.len)
				file.index_lines(source)
				mut lexer := new_scanner(&pref.Preferences{
					is_fmt:       is_fmt
					user_defines: defines
				}, mode)
				lexer.init(file, source)
				mut lifetimes := []string{}
				mut strings := []string{}
				for {
					tok := lexer.scan()
					match tok {
						.lifetime { lifetimes << lexer.lit }
						.string { strings << lexer.lit }
						.eof { break }
						else {}
					}
				}
				assert lexer.diagnostics.len == 0, '${field}: ${lexer.diagnostics}'
				assert lifetimes == ["'a", "'a"], '${field}: ${lifetimes}'
				assert strings.last() == "'+'", '${field}: ${strings}'
			}
		}
	}
}

fn test_field_prefixes_do_not_give_initializer_operands_lifetime_priority() {
	fields := [
		"pub active bool = enabled && 'a b'.contains('b')",
		"active bool = accepts(flag: yes() && 'a b'.contains('b'))",
		"active bool = accepts(flag: check(enabled && 'a b'.contains('b')))",
		"pub mut active bool = accepts(first, second && 'a b'.contains('b'))",
		"active bool = (yes()\n && 'a b'.contains('b'))",
	]
	for is_fmt in [false, true] {
		defines := if is_fmt { []string{} } else { ['ownership'] }
		for field in fields {
			source := "struct Holder {\n\t${field}\n\tlabel string = '+'\n}\n"
			mut files := token.FileSet.new()
			mut file := files.add_file('modified_member_defaults.v', source.len)
			file.index_lines(source)
			mut lexer := new_scanner(&pref.Preferences{
				is_fmt:       is_fmt
				user_defines: defines
			}, .normal)
			lexer.init(file, source)
			mut strings := []string{}
			for {
				tok := lexer.scan()
				assert tok != .lifetime, '${field}: ${lexer.lit}'
				if tok == .string { strings << lexer.lit }
				if tok == .eof { break }
			}
			assert lexer.diagnostics.len == 0, '${field}: ${lexer.diagnostics}'
			assert strings == ["'a b'", "'b'", "'+'"], '${field}: ${strings}'
		}
	}
}

fn test_named_lifetimes_in_expressions() {
	for source, expected in {
		"x := Box['a, 'b]{}":                       ["'a", "'b"]
		"x := Box['a,'b, T]{ text: 'x' }":          ["'a", "'b"]
		"x := Box['a]{ text: ']' }":                ["'a"]
		"x := Box['a]{ text: 'b' }":                ["'a"]
		"f('[', Box['a, 'b]{})":                    ["'a", "'b"]
		"x := [Box['a, 'b]{}, Box['b, 'a]{}]":      ["'a", "'b", "'b", "'a"]
		"x := Box['a, /* it's */ 'b]{ text: '' }":  ["'a", "'b"]
		"if x is Box['a] { println('x') }":         ["'a"]
		"x := []&'a string{}\n println(' y')":      ["'a"]
		"x := []?&'a string{}\n println('1')":      ["'a"]
		"x := []Box['a, 'b]{}\n println(' y')":     ["'a", "'b"]
		"x := []&'a int{}\nfn f['b](y &'b int) {}": ["'a", "'b", "'b"]
	} {
		mut files := token.FileSet.new()
		mut file := files.add_file('lifetime_in_expression.v', source.len)
		file.index_lines(source)
		mut lexer := new_scanner(&pref.Preferences{ user_defines: ['ownership'] }, .normal)
		lexer.init(file, source)
		mut lifetimes := []string{}
		for {
			tok := lexer.scan()
			if tok == .lifetime {
				lifetimes << lexer.lit
			}
			if tok == .eof {
				break
			}
		}
		assert lifetimes == expected, source
	}
}

fn test_quoted_key_can_contain_a_lifetime_expression() {
	source := "m['a,' + Box['a]{text: 'b'}.text]"
	mut files := token.FileSet.new()
	mut file := files.add_file('string_and_lifetime.v', source.len)
	file.index_lines(source)
	mut lexer := new_scanner(&pref.Preferences{ user_defines: ['ownership'] }, .normal)
	lexer.init(file, source)
	mut lifetimes := []string{}
	mut literals := []string{}
	for {
		tok := lexer.scan()
		match tok {
			.lifetime { lifetimes << lexer.lit }
			.string { literals << lexer.lit }
			.eof { break }
			else {}
		}
	}
	assert lexer.diagnostics.len == 0, lexer.diagnostics.str()
	assert lifetimes == ["'a"]
	assert literals == ["'a,'", "'b'"]
}
