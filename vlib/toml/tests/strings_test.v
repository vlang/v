import os
import toml

const strings_fixture = os.join_path(os.dir(@FILE), 'testdata', 'strings_test.toml')

const toml_multiline_text_1 = 'multi1 = """one"""
multi2 = """one
two"""
multi3 = """
one
two
three"""
multi4 = """
one
two
three
four
"""'

const toml_multiline_text_2 = "multi1 = '''one'''
multi2 = '''one
two'''
multi3 = '''
one
two
three'''
multi4 = '''
one
two
three
four
'''"

const toml_unicode_escapes = r'short = "\u03B4"
long = "\U000003B4"'

fn test_multiline_strings() {
	mut toml_doc := toml.parse_text(toml_multiline_text_1) or { panic(err) }

	mut value := toml_doc.value('multi1')
	assert value.string() == 'one'
	value = toml_doc.value('multi2')
	assert value.string() == 'one\ntwo'
	value = toml_doc.value('multi3')
	assert value.string() == 'one\ntwo\nthree'
	value = toml_doc.value('multi4')
	assert value.string() == 'one\ntwo\nthree\nfour\n'

	toml_doc = toml.parse_text(toml_multiline_text_2) or { panic(err) }
	value = toml_doc.value('multi1')
	assert value.string() == 'one'
	value = toml_doc.value('multi2')
	assert value.string() == 'one\ntwo'
	value = toml_doc.value('multi3')
	assert value.string() == 'one\ntwo\nthree'
	value = toml_doc.value('multi4')
	assert value.string() == 'one\ntwo\nthree\nfour\n'

	toml_doc = toml.parse_file(strings_fixture) or { panic(err) }
	value = toml_doc.value('lit_one')
	assert value.string() == "'one quote'"
	value = toml_doc.value('lit_two')
	assert value.string() == "''two quotes''"
	value = toml_doc.value('mismatch1')
	assert value.string() == 'aaa' + "'''" + 'bbb'
	value = toml_doc.value('mismatch2')
	assert value.string() == 'aaa' + '"""' + 'bbb'
}

fn test_unicode_escapes() {
	mut toml_doc := toml.parse_text(toml_unicode_escapes) or { panic(err) }

	mut value := toml_doc.value('short')
	assert value.string() == '\u03B4' // <- This escape is handled by V
	value = toml_doc.value('long')
	assert value.string() == 'δ' // <- for the long escape we compare with the unicode point
}

fn test_literal_strings() {
	toml_doc := toml.parse_file(strings_fixture) or { panic(err) }

	assert toml_doc.value('lit1').string() == r'\' // '\'
	assert toml_doc.value('lit2').string() == r'\\' // '\\'
	assert toml_doc.value('lit3').string() == r'\tricky\' // '\tricky\'

	// NOTE to Windows users: git is set to use Unix EOLs for all TOML files (*.toml) in the repo.
	// See `.gitattributes` in the project root for the rule in action.
	// These lines would look like this on Windows:
	// assert toml_doc.value('ml_lit1').string() == '\r\n\\'
	assert toml_doc.value('ml_lit1').string() == '\\'
	assert toml_doc.value('ml_lit2').string() == '\\\n\\'
	assert toml_doc.value('ml_lit3').string() == '\\\ntricky\\\n'
}

fn test_single_line_strings_reject_raw_newlines() {
	// A basic string may not span lines, and an unfinished one must be reported
	// rather than swallowing the rest of the document.
	for invalid in ['a = "one\ntwo"', 'a = "unfinished'] {
		if _ := toml.parse_text(invalid) {
			assert false, '`${invalid}` should not parse'
		}
	}
	// A backslash followed by a real newline brings the newline into the literal
	// through the escape handler instead of as a plain byte; the scanner has to
	// notice it just the same.
	if _ := toml.parse_text('a = ["x\\\ny"]\n') {
		assert false, 'a newline reaching the literal through an escape should not parse'
	} else {
		assert err.msg().contains('unfinished single-line string literal')
	}
}

fn test_long_strings_keep_their_content() {
	block := 'aA9+/'.repeat(100)
	payload := []string{len: 200, init: block}.join('')
	mut toml_doc := toml.parse_text('long = "${payload}"\nescaped = "${payload}\\t${payload}"') or {
		panic(err)
	}
	assert toml_doc.value('long').string() == payload
	assert toml_doc.value('escaped').string() == payload + '\t' + payload
}

fn test_crlf() {
	str_value := 'test string'
	mut toml_txt := 'crlf_string = "test string"\r\n
# Comment with CRLF is not allowed'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	value := toml_doc.value('crlf_string')
	assert value == toml.Any(str_value)
	assert value as string == str_value
	assert value.string() == str_value
}

fn test_crlf_is_parsable_just_like_lf() {
	crlf_content := '# a comment\r\ntitle = "TOML Example"\r\n[database]\r\nserver = "192.168.1.1"\r\nports = [ 8000, 8001, 8002 ]\r\n'
	all := [crlf_content, crlf_content.replace('\r\n', '\n')]
	for content in all {
		res := toml.parse_text(content)!
		assert res.value('title') == toml.Any('TOML Example')
		assert (res.value('database') as map[string]toml.Any)['server']! == toml.Any('192.168.1.1')
	}
}

fn test_quoted_string_crlf() {
	toml_txt := 'str1 = """tcc \\\r\nabc \\\r\n123"""'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	value := toml_doc.value('str1').string()
	assert value == 'tcc abc 123'
}

// A basic string with a Unicode escape followed by exactly 10 characters to
// its end (the closing quote not counted) made the checker slice one past
// the string and panic. The backslash is built at run time so that no V
// string literal takes the escape.
fn escaped(rest string) string {
	return 'a = "' + '\\' + rest + '"'
}

fn test_an_escape_ten_characters_from_the_end() {
	assert toml.parse_text(escaped('U0001F600a'))!.value('a').string() == '😀a'
	assert toml.parse_text(escaped('u00E9abcde'))!.value('a').string() == 'éabcde'
	if _ := toml.parse_text(escaped('u12reabcde')) {
		assert false, 'an escape that is not hexadecimal was accepted'
	}
}

// A short escape followed by exactly four hex digits at its string's end
// lost them: the decoder skipped to the string's end.
fn test_hex_digits_after_a_short_escape() {
	assert toml.parse_text(escaped('u00E9cafe'))!.value('a').string() == 'écafe'
	assert toml.parse_text(escaped('u0041BCDE'))!.value('a').string() == 'ABCDE'
}

fn test_escapes_at_every_distance_from_the_end() {
	tails := 'abcdefghijkl'
	for esc, ch in {
		'u00E9':     'é'
		'U0001F600': '😀'
	} {
		for k in 0 .. tails.len + 1 {
			got := toml.parse_text(escaped(esc + tails[..k]))!.value('a').string()
			assert got == ch + tails[..k], '${esc} followed by ${k} characters: ${got}'
		}
	}
	for k in 0 .. tails.len + 1 {
		if _ := toml.parse_text(escaped('u12re' + tails[..k])) {
			assert false, 'u12re followed by ${k} characters was accepted'
		}
	}
}
