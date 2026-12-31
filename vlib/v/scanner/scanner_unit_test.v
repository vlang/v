module scanner

import v.pref
import v.token

struct OpCase {
	src string
	tok token.Token
}

// scan_source scans the whole source and returns the tokens, their literals and the
// diagnostics, so each test can assert on the scanner's own output.
fn scan_source(source string, mode Mode) ([]token.Token, []string, []Diagnostic) {
	mut files := token.FileSet.new()
	mut file := files.add_file('scanner_unit_test.v', source.len)
	file.index_lines(source)
	mut s := new_scanner(&pref.Preferences{}, mode)
	s.init(file, source)
	mut tokens := []token.Token{}
	mut lits := []string{}
	for {
		tok := s.scan()
		tokens << tok
		lits << s.lit
		if tok == .eof {
			break
		}
	}
	return tokens, lits, s.diagnostics
}

fn test_number_literal_forms() {
	for source in ['0xff', '0xFF_FF', '0b1010_1010', '0o7_7', '1_000', '1_000.5', '1.5e-3', '1e+10',
		'42', '3.14', '.5', '.5e-3'] {
		tokens, lits, diagnostics := scan_source(source, .normal)
		assert tokens == [token.Token.number, .semicolon, .eof], source
		assert lits[0] == source, source
		assert diagnostics == [], '${source}: ${diagnostics}'
	}
}

fn test_number_literal_errors() {
	cases := {
		'0b':    'number part of this binary is not provided'
		'0o':    'number part of this octal is not provided'
		'0x':    'number part of this hexadecimal is not provided'
		'0b102': 'this binary number has unsuitable digit `2`'
		'0x_1':  'separator `_` is only valid between digits in a numeric literal'
		'0b_1':  'separator `_` is only valid between digits in a numeric literal'
		'0o_7':  'separator `_` is only valid between digits in a numeric literal'
		'1_':    'numeric literal cannot end with a separator'
		'1__2':  'separator `_` is only valid between digits in a numeric literal'
		'1e':    'exponent has no digits'
		'1.2.3': 'too many decimal points in number'
		'.1.2':  'too many decimal points in number'
		'1e2.3': 'exponential part should be integer'
		'1abc+': 'this number has unsuitable digit `a`'
	}
	for source, expected in cases {
		_, _, diagnostics := scan_source(source, .normal)
		assert diagnostics.len == 1, '${source}: ${diagnostics}'
		assert diagnostics[0].message == expected, source
	}
}

fn test_float_without_fraction_digits_warns() {
	_, lits, diagnostics := scan_source('1. ', .normal)
	assert lits[0] == '1.'
	assert diagnostics.len == 1
	assert diagnostics[0].severity == 'warning:'
	assert diagnostics[0].message == 'float literals should have a digit after the decimal point, e.g. `1.0`'
}

fn test_number_ranges_are_not_floats() {
	tokens, lits, diagnostics := scan_source('1..2', .normal)
	assert diagnostics == []
	assert tokens == [token.Token.number, .dotdot, .number, .semicolon, .eof]
	assert lits == ['1', '', '2', '', '']
}

fn test_string_escape_sequences_are_accepted() {
	sources := [
		r"'\\'",
		r"'\''",
		'\'\\"\'',
		r"'\$'",
		r"'\{'",
		r"'\}'",
		r"'\`'",
		r"'\@'",
		r"'\?'",
		r"'\x41'",
		r"'\377'",
		r"'\77'",
		r"'\\777'",
		r"r'\777'",
		r"'\u0041'",
		r"'\U00000041'",
		r"'\n'",
		r"'\t'",
		r"'\r'",
		r"'\v'",
		r"'\a'",
		r"'\f'",
		r"'\b'",
	]
	for source in sources {
		tokens, lits, diagnostics := scan_source(source, .normal)
		assert diagnostics == [], '${source}: ${diagnostics}'
		assert tokens[0] == .string, source
		assert lits[0] == source, source
	}
}

fn test_string_escape_errors() {
	cases := {
		r"'\q'":    '`q` unknown escape sequence'
		r"'\xG1'":  r'`\x` used without two following hex digits'
		r"'\x1'":   r'`\x` used without two following hex digits'
		r"'\u12'":  r'`\u` incomplete 16 bit unicode character value'
		r"'\U123'": r'`\U` incomplete 32 bit unicode character value'
	}
	for source, expected in cases {
		_, _, diagnostics := scan_source(source, .normal)
		assert diagnostics.len == 1, '${source}: ${diagnostics}'
		assert diagnostics[0].message == expected, source
	}
}

fn test_unterminated_string_literals() {
	cases := {
		r"'abc\":         'unterminated escape in string literal'
		"'abc":           'unfinished string literal'
		'"abc\ndef\nghi': 'unfinished string literal'
		"r'abc":          'unterminated raw string literal'
	}
	for source, expected in cases {
		_, _, diagnostics := scan_source(source, .normal)
		assert diagnostics.len == 1, '${source}: ${diagnostics}'
		assert diagnostics[0].message == expected, source
	}
	// A literal spanning more than one line points back at where it started.
	_, _, diagnostics := scan_source('"abc\ndef\nghi', .normal)
	assert diagnostics[0].detail_message == 'literal started here'
	assert diagnostics[0].detail_offset == 0
}

fn test_multiline_string_literals_are_accepted() {
	for source in ["'a\nb'", "r'a\nb'"] {
		tokens, _, diagnostics := scan_source(source, .normal)
		assert diagnostics == [], '${source}: ${diagnostics}'
		assert tokens[0] == .string, source
	}
}

fn test_string_interpolation_tokens() {
	tokens, _, diagnostics := scan_source("'x \${1 + 2} y'", .normal)
	assert diagnostics == []
	assert tokens[0] == .string
	assert tokens[1] == .str_dollar
	assert tokens[2] == .lcbr
	assert tokens[3] == .number
	assert tokens[4] == .plus
	assert tokens[5] == .number
	assert tokens[6] == .rcbr
	assert tokens[7] == .string
	assert tokens[8] == .semicolon
	assert tokens[9] == .eof
}

fn test_skip_interpolation_mode_consumes_whole_string() {
	sources := [
		"'a \${'b \${c}'} d'",
		"'a \${map['x'] or { 1 }} d'",
		"'a \${'b\nc'} d'",
	]
	for source in sources {
		tokens, lits, diagnostics := scan_source(source, .skip_interpolation)
		assert diagnostics == [], '${source}: ${diagnostics}'
		assert tokens[0] == .string, source
		assert lits[0] == source, source
	}
}

fn test_char_literal_forms() {
	char_sources := ['`a`', r'`\n`', r'`\x41`', '`' + [u8(0xc3), 0xa9].bytestr() + '`']
	for source in char_sources {
		tokens, _, diagnostics := scan_source(source, .normal)
		assert diagnostics == [], '${source}: ${diagnostics}'
		assert tokens[0] == .char, source
	}
}

fn test_char_literal_errors() {
	cases := {
		'``':     'invalid empty character literal ``'
		'`a\nb`': r'invalid character literal, use `\n` instead'
		r'`\q`':  '`q` unknown escape sequence'
		'`ab':    'unterminated character literal'
		r'`\x1`': r'`\x` used without two following hex digits'
		'`ab`':   'invalid character literal `ab` => `ab` ([`a`, `b`]) (more than one character)'
	}
	for source, expected in cases {
		_, _, diagnostics := scan_source(source, .normal)
		assert diagnostics.len == 1, '${source}: ${diagnostics}'
		assert diagnostics[0].message == expected, source
	}
	// A backslash at the end of the input leaves both the escape and the literal open.
	_, _, escape_at_eof := scan_source('`\\', .normal)
	assert escape_at_eof.len == 2
	assert escape_at_eof[0].message == 'unterminated escape in character literal'
	assert escape_at_eof[1].message == 'unterminated character literal'
}

fn test_comments_line_block_and_nested() {
	source := '// line\n/* block */ x /* nested /* inner */ done */ y'
	tokens, lits, diagnostics := scan_source(source, .normal)
	assert diagnostics == []
	assert tokens == [.name, .name, .semicolon, .eof]
	assert lits[0] == 'x'
	assert lits[1] == 'y'

	// The `//*/` idiom closes a block comment instead of opening a nested one.
	_, _, idioms := scan_source('/* //*/ x', .normal)
	assert idioms == []
}

fn test_comments_are_tokens_in_scan_comments_mode() {
	tokens, lits, diagnostics := scan_source('// c', .scan_comments)
	assert diagnostics == []
	assert tokens == [.comment, .eof]
	assert lits[0] == '// c'
}

fn test_unterminated_block_comment() {
	_, _, diagnostics := scan_source('/* open', .normal)
	assert diagnostics.len == 1
	assert diagnostics[0].message == 'unterminated multiline comment'
	assert diagnostics[0].offset == 1
}

fn test_operators_and_punctuation() {
	cases := [
		OpCase{'/=', .div_assign},
		OpCase{'/', .div},
		OpCase{'.', .dot},
		OpCase{'...', .ellipsis},
		OpCase{'..', .dotdot},
		OpCase{':=', .decl_assign},
		OpCase{':', .colon},
		OpCase{'!=', .ne},
		OpCase{'!in x', .not_in},
		OpCase{'!is x', .not_is},
		OpCase{'!x', .not},
		OpCase{'==', .eq},
		OpCase{'=', .assign},
		OpCase{'++', .inc},
		OpCase{'+=', .plus_assign},
		OpCase{'+', .plus},
		OpCase{'--', .dec},
		OpCase{'-=', .minus_assign},
		OpCase{'-', .minus},
		OpCase{'%=', .mod_assign},
		OpCase{'%', .mod},
		OpCase{'**=', .power_assign},
		OpCase{'**', .power},
		OpCase{'*=', .mul_assign},
		OpCase{'*', .mul},
		OpCase{'^=', .xor_assign},
		OpCase{'^', .xor},
		OpCase{'&&=', .and_assign},
		OpCase{'&&', .and},
		OpCase{'&=', .and_assign},
		OpCase{'&', .amp},
		OpCase{'||=', .or_assign},
		OpCase{'||', .logical_or},
		OpCase{'|=', .or_assign},
		OpCase{'|', .pipe},
		OpCase{'<<=', .left_shift_assign},
		OpCase{'<<', .left_shift},
		OpCase{'<=', .le},
		OpCase{'<-', .arrow},
		OpCase{'<', .lt},
		OpCase{'>>>=', .right_shift_unsigned_assign},
		OpCase{'>>>', .right_shift_unsigned},
		OpCase{'>>=', .right_shift_assign},
		OpCase{'>>', .right_shift},
		OpCase{'>=', .ge},
		OpCase{'>', .gt},
		OpCase{'~', .bit_not},
		OpCase{',', .comma},
		OpCase{'$', .dollar},
		OpCase{'{', .lcbr},
		OpCase{'}', .rcbr},
		OpCase{'(', .lpar},
		OpCase{')', .rpar},
		OpCase{'[', .lsbr},
		OpCase{']', .rsbr},
		OpCase{';', .semicolon},
		OpCase{'?', .question},
		OpCase{'#[1]', .lsbr},
		OpCase{'#', .hash},
	]
	for case in cases {
		tokens, _, diagnostics := scan_source(case.src, .normal)
		assert diagnostics == [], '${case.src}: ${diagnostics}'
		assert tokens[0] == case.tok, '${case.src}: ${tokens[0]}'
	}
	// A gated index and a hash line keep their own literal.
	_, lits, _ := scan_source('#[1]', .normal)
	assert lits[0] == '#'
	_, hash_lits, _ := scan_source('#', .normal)
	assert hash_lits[0] == ''
}

fn test_keywords_versus_names() {
	source := 'if if_ return return_value struct struct_x mut mutable @[attr]'
	tokens, lits, diagnostics := scan_source(source, .normal)
	assert diagnostics == []
	assert tokens == [.key_if, .name, .key_return, .name, .key_struct, .name, .key_mut, .name,
		.attribute, .name, .rsbr, .semicolon, .eof]
	assert lits[1] == 'if_'
	assert lits[3] == 'return_value'
	assert lits[5] == 'struct_x'
	assert lits[7] == 'mutable'
}

fn test_token_positions_and_line_numbers() {
	source := 'a := 1\nbb := 2\n'
	mut files := token.FileSet.new()
	mut file := files.add_file('positions.v', source.len)
	file.index_lines(source)
	mut s := new_scanner(&pref.Preferences{}, .normal)
	s.init(file, source)

	assert s.scan() == .name
	assert s.pos == 0 && s.offset == 1
	assert file.position_at(s.pos).line == 1
	assert s.scan() == .decl_assign
	assert s.pos == 2 && s.offset == 4
	assert s.scan() == .number
	assert s.pos == 5 && s.offset == 6
	assert s.scan() == .semicolon
	assert s.scan() == .name
	assert s.pos == 7
	position := file.position_at(s.pos)
	assert position.line == 2 && position.column == 1
	assert s.scan() == .decl_assign
	assert s.scan() == .number
	assert s.pos == 13 && s.offset == 14
	assert s.scan() == .semicolon
	assert s.scan() == .eof
}

fn test_byte_order_mark_is_skipped() {
	source := '\xef\xbb\xbfmodule main\n'
	tokens, lits, diagnostics := scan_source(source, .normal)
	assert diagnostics == []
	assert tokens == [.key_module, .name, .semicolon, .eof]
	assert lits[0] == 'module'
}

fn test_invalid_utf8_and_unknown_characters() {
	invalid_utf8 := [u8(0xff)].bytestr()
	tokens, _, diagnostics := scan_source(invalid_utf8, .normal)
	assert tokens[0] == .unknown
	assert diagnostics.len == 1
	assert diagnostics[0].message.starts_with('invalid character')

	// A well-formed non-ASCII character is still not valid V code.
	valid_utf8 := [u8(0xc3), 0xa9].bytestr()
	tokens2, _, diagnostics2 := scan_source(valid_utf8, .normal)
	assert tokens2[0] == .unknown
	assert diagnostics2.len == 1
	assert diagnostics2[0].message == 'invalid character `é`'

	control := [u8(1)].bytestr()
	tokens3, _, diagnostics3 := scan_source(control, .normal)
	assert tokens3[0] == .unknown
	assert diagnostics3.len == 1
	assert diagnostics3[0].message.starts_with('unknown character')
}

fn test_eof_and_semicolon_insertion() {
	tokens, _, diagnostics := scan_source('', .normal)
	assert diagnostics == []
	assert tokens == [.eof]

	tokens2, _, _ := scan_source('a', .normal)
	assert tokens2 == [.name, .semicolon, .eof]

	tokens3, _, _ := scan_source('a\nb', .normal)
	assert tokens3 == [.name, .semicolon, .name, .semicolon, .eof]

	// An opening brace does not end a statement, so no semicolon is inserted.
	tokens4, _, _ := scan_source('a {', .normal)
	assert tokens4 == [.name, .lcbr, .eof]
}

fn test_skip_block_to_resumes_after_block() {
	source := 'fn f() {\n\tbody()\n}\nx := 1'
	mut files := token.FileSet.new()
	mut file := files.add_file('skip_block.v', source.len)
	file.index_lines(source)
	mut s := new_scanner(&pref.Preferences{}, .normal)
	s.init(file, source)
	for s.scan() != .lcbr {
	}
	closing := source.last_index('}') or { -1 }
	s.skip_block_to(closing + 1)
	assert s.lit == ''
	assert s.insert_semi
	// The state is what scanning the closing brace leaves: the newline ends the statement.
	assert s.scan() == .semicolon
	assert s.scan() == .name
	assert s.lit == 'x'
	assert s.scan() == .decl_assign
	assert s.scan() == .number
	assert s.scan() == .semicolon
	assert s.scan() == .eof
}

fn test_current_file_and_compile_value() {
	mut files := token.FileSet.new()
	mut file := files.add_file('api.v', 0)
	mut prefs := &pref.Preferences{
		compile_values: {
			'flag': 'on'
		}
	}
	mut s := new_scanner(prefs, .normal)
	s.init(file, '')
	assert s.current_file().name == 'api.v'
	assert s.compile_value('flag') or { '' } == 'on'
	assert s.compile_value('missing') or { 'fallback' } == 'fallback'
}

fn test_lifetime_end_at_probe() {
	assert lifetime_end_at('abc', 0) == none
	assert lifetime_end_at('', 0) == none
	assert lifetime_end_at("'a", -1) == none
	assert lifetime_end_at("'a", 1) == none
	assert lifetime_end_at("'1", 0) == none
	// A closed string is not a lifetime.
	assert lifetime_end_at("'a'", 0) == none
	// No opening context before the quote.
	assert lifetime_end_at("'a", 0) == none

	source := "fn borrow['a](value &'a int) &'a int { return value }"
	generic := source.index("'a]") or { -1 }
	end := lifetime_end_at(source, generic) or { -1 }
	assert end == generic + 2
	reference := source.index("'a int") or { -1 }
	end2 := lifetime_end_at(source, reference) or { -1 }
	assert end2 == reference + 2
}

fn test_packed_array_length_probe() {
	mut files := token.FileSet.new()
	mut file := files.add_file('packed_array.v', 0)
	mut s := new_scanner(&pref.Preferences{}, .normal)

	s.init(file, 'len: 8, packed: true}')
	assert s.scan() == .name
	assert s.packed_array_length('') or { '' } == '8'

	s.init(file, 'packed: true; len: 4}')
	assert s.scan() == .name
	assert s.packed_array_length('') or { '' } == '4'

	s.init(file, 'len: 8}')
	assert s.scan() == .name
	assert s.packed_array_length('') == none

	// A fixed length and a dynamic `len` field do not mix.
	s.init(file, 'len: 8, packed: true}')
	assert s.scan() == .name
	assert s.packed_array_length('8') == none

	s.init(file, 'other: 1}')
	assert s.scan() == .name
	assert s.packed_array_length('') == none

	s.init(file, 'packed: true, packed: true}')
	assert s.scan() == .name
	assert s.packed_array_length('') == none

	s.init(file, 'packed: false}')
	assert s.scan() == .name
	assert s.packed_array_length('') == none

	s.init(file, 'packed: true, len: x}')
	assert s.scan() == .name
	assert s.packed_array_length('') == none
}

fn test_js_string_nested_in_interpolation() {
	source := "'x \${js'y'} z'"
	tokens, _, diagnostics := scan_source(source, .normal)
	assert diagnostics == [], diagnostics.str()
	assert tokens[0] == .string
	assert tokens.contains(.str_dollar)
}

fn test_bare_line_directive_is_noted_but_not_recorded() {
	source := '#line'
	mut files := token.FileSet.new()
	mut file := files.add_file('bare_line.v', source.len)
	file.index_lines(source)
	mut s := new_scanner(&pref.Preferences{}, .normal)
	s.init(file, source)
	s.line_directives = true
	assert s.scan() == .hash
	assert s.line_directive_offsets == [0]
	assert !file.has_line_directives()
}

fn test_interpolation_format_numbers() {
	for source in ["'\${x: 10d}'", "'\${x: -10d}'"] {
		_, _, diagnostics := scan_source(source, .normal)
		assert diagnostics == [], '${source}: ${diagnostics}'
	}
	// An exponent without digits in a format spec goes back to the mantissa.
	mut files := token.FileSet.new()
	mut file := files.add_file('format.v', 0)
	mut s := new_scanner(&pref.Preferences{}, .normal)
	s.init(file, '1e')
	s.in_str_inter = true
	s.in_str_inter_format = true
	assert s.scan() == .number
	assert s.lit == '1'
	assert s.offset == 1
	assert s.diagnostics.len == 0
}
