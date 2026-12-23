module jsonc

import os
import json2
import math

struct Server {
	host string
	port int = 8080
	tls  bool
}

struct Options {
	compiler struct {
		out_dir string
		strict  bool
	}
	include  []string
}

struct OverflowingNumbers {
	positive f64
	negative f64
	finite   f64
	values   []f64
}

fn test_is_valid_accepts_jsonc() {
	assert is_valid('{"a": 1}')
	assert is_valid('{ /* c */ "a": 1 // t\n}')
	assert is_valid('{"a": [1, {"b": null}]}')
}

fn test_dynamic_any_depth_returns_a_bounded_parse_error() {
	// JSONC builds an Any tree, which has the same limit as json2's dynamic decoder.
	at_limit := '['.repeat(256) + '0' + ']'.repeat(256)
	assert is_valid(at_limit)
	assert violation(at_limit) == none
	assert parse_text(at_limit)!.root is []json2.Any

	too_deep := '['.repeat(257) + '0' + ']'.repeat(257)
	assert !is_valid(too_deep)
	assert violation(too_deep) == none
	parse_text(too_deep) or {
		assert err is json2.JsonDecodeError
		assert err.msg().contains('maximum nesting depth')
		decode_error := err as json2.JsonDecodeError
		assert decode_error.line == 1
		assert decode_error.character == 257
		return
	}
	assert false, 'expected JSONC Any nesting over the limit to return an error'
}

fn test_typed_decode_inherits_dynamic_any_validation_limit() {
	too_deep_for_any := '['.repeat(257) + '0' + ']'.repeat(257)
	if _ := decode[Server](too_deep_for_any) {
		assert false, 'expected JSONC validation to reject the dynamic Any depth'
	} else {
		assert err is json2.JsonDecodeError
		decode_error := err as json2.JsonDecodeError
		assert decode_error.line == 1
		assert decode_error.character == 257
	}

	too_deep_for_parser := '['.repeat(513) + '0' + ']'.repeat(513)
	if _ := decode[Server](too_deep_for_parser) {
		assert false, 'expected JSON5 parsing to reject depth beyond its parser limit'
	} else {
		assert err is json2.JsonScanError
		scan_error := err as json2.JsonScanError
		assert scan_error.line == 1
		assert scan_error.character == 513
	}
}

fn test_is_valid_rejects_json5_only_syntax() {
	assert !is_valid("{'a': 1}")
	assert !is_valid('{a: 1}')
	assert !is_valid('{"a": 0x10}')
	assert !is_valid('{"a": Infinity}')
	assert !is_valid('{"a": "\\v"}')
	assert !is_valid('{"a": 1,}')
}

fn test_is_valid_rejects_malformed_json() {
	// Malformed input is not valid JSONC either, even though the reason comes
	// from the JSON5 parser rather than from a dialect rule.
	assert !is_valid('{"a":')
	assert !is_valid('')
	assert !is_valid('{"a" 1}')
	assert !is_valid('/* unterminated')
}

const string_quotes = ['"', "'"]!
const ascii_newlines = ['\n', '\r', '\r\n']!
const unicode_line_separators = ['\u2028', '\u2029']!
const json5_line_terminators = ['\n', '\r', '\r\n', '\u2028', '\u2029']!

fn test_public_api_rejects_unescaped_newlines_as_syntax_errors() {
	for quote in string_quotes {
		for separator in ascii_newlines {
			text := '{"name":' + quote + 'a' + separator + 'b' + quote + '}'
			assert !is_valid(text)
			assert violation(text) == none
			parse_text(text) or {
				assert err is json2.JsonScanError
				assert err.msg().contains('unescaped line terminator')
				continue
			}
			assert false, 'expected a syntax error'
		}
	}
}

fn test_public_api_accepts_unescaped_unicode_line_separators_in_strings() {
	for separator in unicode_line_separators {
		text := '{"name":"a' + separator + 'b"}'
		assert is_valid(text)
		assert violation(text) == none
		assert parse_text(text)!.value('name').str() == 'a' + separator + 'b'
		bad := '{"name":"a' + separator + 'b",clé:1}'
		v := violation(bad) or { panic('expected an unquoted key violation') }
		assert v.pos.line == 2
		assert v.pos.col == 4
		assert bad[v.pos.offset..v.pos.end_offset] == 'clé'
	}
}

fn test_is_valid_opts_honours_trailing_comma() {
	opts := ParseOpts{
		allow_trailing_comma: true
	}
	assert is_valid_opts('{"a": 1,}', opts)
	assert !is_valid_opts('{"a": 1,}', ParseOpts{})
}

fn test_parse_text_returns_a_document() {
	doc := parse_text('{"name": "srv", "port": 1}') or { panic(err) }
	assert doc.str() == '{"name":"srv","port":1}'
	assert doc.value('name').str() == 'srv'
}

const test_overflow_render_literals = ['1e400', '-1e400', '1E+400', '-1E+400']!

fn test_parse_text_rendering_round_trips_overflowing_numbers() {
	for literal in test_overflow_render_literals {
		sign := if literal.starts_with('-') { -1 } else { 1 }
		assert is_valid(literal)
		assert violation(literal) == none
		doc := parse_text(literal)!
		assert math.is_inf(doc.root.f64(), sign)
		rendered := doc.str()
		assert is_valid(rendered), rendered
		assert math.is_inf(parse(rendered)!.f64(), sign)
		shared := json2.Doc(doc)
		assert math.is_inf(shared.decode[f64]()!, sign)
	}
}

const test_overflow_decode_literals = ['1e400', '-1e400']!

fn test_decode_any_preserves_overflowing_numbers() {
	for literal in test_overflow_decode_literals {
		sign := if literal.starts_with('-') { -1 } else { 1 }
		value := parse(literal)!
		assert math.is_inf(decode[f64](literal)!, sign)
		assert math.is_inf(decode_any[f64](value)!, sign)
		assert math.is_inf(decode_any[f32](value)!, sign)
		decode_any[i64](value) or { continue }
		assert false, 'expected integer decoding to reject infinity'
	}
}

fn test_nested_overflow_survives_rendering_and_typed_tree_decoding() {
	input := r'{"positive":1e400,"negative":-1e400,"finite":42.5,"values":[1e400,-1e400,1e-400],"Infinity":"Infinity \"NaN\" \\ -Infinity","NaN":"NaN","nested":{"value":1e400}}'
	doc := parse_text(input)!
	rendered := doc.str()
	assert is_valid(rendered), rendered
	again := parse_text(rendered)!
	assert math.is_inf(again.value('positive').f64(), 1)
	assert math.is_inf(again.value('negative').f64(), -1)
	assert math.is_inf(again.value('nested.value').f64(), 1)
	assert again.value('Infinity').str() == 'Infinity "NaN" \\ -Infinity'
	assert again.value('NaN').str() == 'NaN'
	numbers := decode_any[OverflowingNumbers](doc.to_any())!
	assert math.is_inf(numbers.positive, 1)
	assert math.is_inf(numbers.negative, -1)
	assert numbers.finite == 42.5
	assert math.is_inf(numbers.values[0], 1)
	assert math.is_inf(numbers.values[1], -1)
	assert numbers.values[2] == 0.0
	shared := json2.Doc(doc)
	assert math.is_inf(shared.decode[OverflowingNumbers]()!.positive, 1)
	assert math.is_inf(shared.reflect[OverflowingNumbers]().negative, -1)
}

fn test_overflow_rendering_with_trailing_comma_option() {
	doc := parse_text_opts('{"values":[1e400,-1e400,],}', ParseOpts{
		allow_trailing_comma: true
	})!
	assert doc.str() == '{"values":[1e999,-1e999]}'
	assert is_valid(doc.str())
	assert math.is_inf(parse_text(doc.str())!.value('values[1]').f64(), -1)
}

fn test_document_rendering_of_wrapped_nonfinite_values() {
	root := json2.Any([json2.Any(math.inf(1)), json2.Any(math.inf(-1)), json2.Any(math.nan()),
		json2.Any('Infinity NaN')])
	doc := Doc(json2.new_doc(root, json5: true))
	assert doc.str() == '[1e999,-1e999,null,"Infinity NaN"]'
	assert is_valid(doc.str())
	// JSON5 document rendering retains its own dialect.
	assert json2.Doc(doc).str() == '[Infinity,-Infinity,NaN,"Infinity NaN"]'
}

fn test_parse_text_supports_path_lookup() {
	doc := parse_text('{"a": {"b": [10, 20]}}') or { panic(err) }
	assert doc.get('a.b[1]') or { panic('no such path') }.int() == 20
}

fn test_parse_text_accepts_comments() {
	doc := parse_text('{
	// the port to bind
	"port": 8080, /* and the host */
	"host": "localhost"
}') or { panic(err) }
	assert doc.value('port').int() == 8080
	assert doc.value('host').str() == 'localhost'
}

fn test_parse_returns_the_root_value() {
	value := parse('{"a": [1, 2]}') or { panic(err) }
	assert value.as_map()['a'] or { panic('no a') }.as_array().len == 2
}

fn test_parse_opts_accepts_trailing_comma() {
	opts := ParseOpts{
		allow_trailing_comma: true
	}
	value := parse_opts('{"a": [1, 2,],}', opts) or { panic(err) }
	assert value.as_map()['a'] or { panic('no a') }.as_array().len == 2
}

fn test_decode_reads_a_struct_through_comments() {
	server := decode[Server]('{
	// where to listen
	"host": "0.0.0.0",
	/* the port */
	"port": 9090
}') or { panic(err) }
	assert server.host == '0.0.0.0'
	assert server.port == 9090
	// A key that is absent leaves the field at its default.
	assert server.tls == false
}

fn test_decode_flattens_an_embedded_struct() {
	opts := decode[Options]('{
	"compiler": {
		"out_dir": "bin",
		"strict": true
	},
	"include": ["a", "b"]
}') or { panic(err) }
	assert opts.compiler.out_dir == 'bin'
	assert opts.compiler.strict
	assert opts.include == ['a', 'b']
}

fn test_decode_enforces_the_dialect_first() {
	// An unquoted key is refused before the decoder is asked to do anything,
	// even though the struct field it names exists.
	server := decode[Server]('{host: "localhost"}') or { return }
	assert false, 'expected a rejection, got ${server.host}'
}

fn test_decode_any_converts_a_parsed_tree() {
	doc := parse_text('{"host": "h", "port": 1}') or { panic(err) }
	server := decode_any[Server](doc.to_any()) or { panic(err) }
	assert server.host == 'h'
	assert server.port == 1
}

fn test_errors_from_the_decoder_come_from_json2() {
	text := '{"port": "abc"}'
	mut expected := ''
	json2.decode[Server](text) or { expected = err.msg() }
	assert expected != ''
	decode[Server](text) or {
		assert err.msg() == expected
		return
	}
	assert false, 'expected a type error'
}

// ch returns `code` as a one-character string, so a test can name a code point
// without depending on how the source file encodes it.
fn ch(code int) string {
	return rune(code).str()
}

const test_invalid_numbers = ['1.e2', '-5.E+2', '01', '00.5', '1.', '1e', '00']!
const test_valid_numbers = ['0', '0.5', '1e2', '-0', '0e0', '10', '1.5e-3']!

fn test_public_api_rejects_incomplete_numbers() {
	// Through the public entry points, not only the internal pass.
	for bad in test_invalid_numbers {
		assert !is_valid('{"a": ' + bad + '}'), 'expected `${bad}` to be refused'
	}
	// And the valid spellings stay valid.
	for good in test_valid_numbers {
		assert is_valid('{"a": ' + good + '}'), 'expected `${good}` to be accepted'
	}
}

const test_json5_only_whitespace = [0x0B, 0x0C, 0xA0, 0x202F, 0x205F]!

fn test_public_api_rejects_json5_only_whitespace() {
	for code in test_json5_only_whitespace {
		assert !is_valid('{"a"' + ch(code) + ': 1}'), 'expected U+${code:04X} to be refused'
	}
	// The same characters are fine where they are not between tokens.
	assert is_valid(ch(0xFEFF) + '{"a": 1}')
	assert is_valid('{/*' + ch(0xA0) + '*/"a": 1}')
	assert is_valid('{"a": "' + ch(0xA0) + '"}')
}

const test_invalid_trailing_comma_objects = ['{"a": 1.e2,}', '{"a": 01,}', '{a: 1,}', '{"a": 0x10,}',
	'{"a": NaN,}', '{"a": 1e,}']!

fn test_trailing_comma_option_relaxes_nothing_else() {
	// Allowing a trailing comma must not open any of the other rules.
	opts := ParseOpts{
		allow_trailing_comma: true
	}
	for bad in test_invalid_trailing_comma_objects {
		assert !is_valid_opts(bad, opts), 'expected `${bad}` to be refused'
	}
	// And a non-RFC space is still refused with the option on.
	assert !is_valid_opts('{"a"' + ch(0xA0) + ': 1,}', opts)
	// Only the comma itself is accepted.
	assert is_valid_opts('{"a": [1, 2,],}', opts)
}

fn test_public_api_byte_range_is_a_usable_slice() {
	// The advertised range has to be safe to slice the original text with, which
	// means it must not end inside a multibyte character.
	text := '{é:1}'
	if v := violation(text) {
		assert v.pos.offset == 1
		assert v.pos.end_offset == 3
		assert text[v.pos.offset..v.pos.end_offset] == 'é'
		return
	}
	assert false, 'expected an unquoted multibyte key to be reported'
}

const token_indents = ['', '  ']!

fn test_public_api_token_positions_after_carriage_returns() {
	for separator in ascii_newlines {
		for indent in token_indents {
			text := '// heading' + separator + '{' + separator + indent + 'clé: 1}'
			start := text.index('clé') or { panic('missing key') }
			v := violation(text) or { panic('expected an unquoted key violation') }
			assert v.pos.line == 3
			assert v.pos.col == indent.len + 1
			assert v.pos.offset == start
			assert v.pos.end_offset == start + 'clé'.len
			assert v.pos.end_offset <= text.len
			assert text[v.pos.offset..v.pos.end_offset] == 'clé'
			parse_text(text) or {
				assert err is ParseError
				assert err.msg() == v.msg()
				continue
			}
			assert false, 'expected a JSONC dialect violation'
		}
	}
}

// slice_of returns the bytes the violation in `text` covers.
fn slice_of(text string) string {
	if v := violation(text) {
		assert v.pos.offset < v.pos.end_offset
		assert v.pos.end_offset <= text.len
		return text[v.pos.offset..v.pos.end_offset]
	}
	assert false, 'expected a violation in `${text}`'
	return ''
}

fn test_public_api_byte_range_covers_a_multibyte_character() {
	// The rune pass reports these, and each offending character is more than one
	// byte wide, so the range must cover the whole character.
	assert slice_of('{"a":' + ch(0xA0) + '1}') == ch(0xA0)
	assert slice_of('[1,' + ch(0x2028) + '2]') == ch(0x2028)
	assert slice_of('{"a": 1' + ch(0xFEFF) + '}') == ch(0xFEFF)
	// An escape is covered from its backslash to the end of the escaped character.
	assert slice_of('["\\é"]') == '\\é'
	assert slice_of('["\\v"]') == '\\v'
	assert slice_of('["\\u{1F600}"]') == '\\u'
	assert slice_of('["a\\' + ch(0x2028) + 'b"]') == '\\' + ch(0x2028)
	// A single-quoted string is covered whole.
	assert slice_of("{'é': 1}") == "'é'"
	if v := violation('["\\é"]') {
		assert v.pos.col == 3
		assert v.pos.offset == 2
		assert v.pos.end_offset == 5
		return
	}
	assert false, 'expected the escape to be reported'
}

fn test_violation_reports_the_first_in_the_document() {
	// The two passes each find their own kind of problem, and whichever comes
	// first in the text is the one reported, in either order.
	if v := violation('{"a": 0x10, "b": "\\v"}') {
		assert v.message.contains('hexadecimal')
		assert v.pos.col == 7
	} else {
		assert false, 'expected the hexadecimal literal to be reported'
	}
	if v := violation('{"b": "\\v", "a": 0x10}') {
		assert v.message.contains('escape')
		// The backslash, just inside the opening quote at column 7.
		assert v.pos.col == 8
	} else {
		assert false, 'expected the escape to be reported'
	}
	if v := violation("{a: 'b'}") {
		assert v.message.contains('not quoted')
		assert v.pos.col == 2
	} else {
		assert false, 'expected the unquoted key to be reported'
	}
	// parse_text reports the same one.
	parse_text("{a: 'b'}") or {
		assert err.msg() == 'jsonc: 1:2: the key `a` is not quoted, which JSON does not allow'
		return
	}
	assert false, 'expected parse_text to reject the same input'
}

fn test_parse_text_error_is_a_parse_error() {
	parse_text('{\n  "a": 1,\n  b: 2\n}') or {
		if err is ParseError {
			assert err.pos.line == 3
			assert err.pos.offset == 14
			assert err.pos.end_offset == 15
			return
		}
		assert false, 'expected a ParseError, got ${err.msg()}'
		return
	}
	assert false, 'expected an unquoted key to be rejected'
}

fn test_strip_comments_handles_invalid_utf8() {
	// A comment saved as Latin-1 carries bytes that are not UTF-8. Each one is a
	// single byte of comment, so the text after the comment must be untouched.
	mut b := '// caf'.bytes()
	b << u8(0xE9)
	b << '\n{"a": 1}'.bytes()
	head := b.bytestr()
	assert strip_comments(head) == ' '.repeat(7) + '\n{"a": 1}'
	// At the end of the text, it must not run past it.
	b = '{"a": 1} // caf'.bytes()
	b << u8(0xE9)
	tail := b.bytestr()
	assert strip_comments(tail) == '{"a": 1}' + ' '.repeat(8)
	// A real U+FFFD is three bytes, and is stripped as such.
	assert strip_comments('[1] //' + ch(0xFFFD)) == '[1]' + ' '.repeat(6)
}

fn test_violation_after_invalid_utf8_stays_in_bounds() {
	mut b := '["'.bytes()
	b << u8(0xFF)
	b << '", +1]'.bytes()
	text := b.bytestr()
	if v := violation(text) {
		assert v.message.contains('leading `+`')
		assert v.pos.offset == 6
		assert v.pos.end_offset == 8
		assert text[v.pos.offset..v.pos.end_offset] == '+1'
		return
	}
	assert false, 'expected the leading `+` to be reported'
}

fn test_violation_reports_a_valid_document_as_clean() {
	assert violation('{"a": 1 /* c */}') == none
	assert violation_opts('{"a": 1,}', ParseOpts{
		allow_trailing_comma: true
	}) == none
	// Malformed input belongs to the JSON5 parser, so there is no violation.
	assert violation('{"a":') == none
}

fn test_violation_exposes_the_position() {
	if v := violation('{a: 1}') {
		assert v.message.contains('not quoted')
		assert v.pos.line == 1
		assert v.pos.col == 2
		assert v.pos.offset == 1
		assert v.pos.end_offset == 2
		assert v.msg() == 'jsonc: 1:2: the key `a` is not quoted, which JSON does not allow'
		return
	}
	assert false, 'expected an unquoted key to be reported'
}

fn test_violation_agrees_with_the_error_from_parse_text() {
	// The two entry points must describe the same thing, because one is the
	// inspectable form of the other.
	text := '{\n  "a": 1,\n  b: 2\n}'
	if v := violation(text) {
		parse_text(text) or {
			assert err.msg() == v.msg()
			return
		}
		assert false, 'expected parse_text to reject the same input'
		return
	}
	assert false, 'expected an unquoted key to be reported'
}

fn test_strip_comments_output_parses() {
	text := '{
	// a line comment
	"host": "h" /* a block comment */
}'
	stripped := strip_comments(text)
	assert stripped.len == text.len
	value := parse(stripped) or { panic(err) }
	assert value.as_map()['host'] or { panic('no host') }.str() == 'h'
}

fn test_parse_file_and_decode_file() {
	path := os.join_path(os.temp_dir(), 'jsonc_test_${os.getpid()}.jsonc')
	mut file := os.create(path) or { panic(err) }
	file.write_string('{\n// generated\n"host": "from-disk",\n"port": 3\n}\n') or {
		panic(err)
	}
	file.close()
	defer {
		os.rm(path) or { panic(err) }
	}
	doc := parse_file(path) or { panic(err) }
	assert doc.value('host').str() == 'from-disk'
	server := decode_file[Server](path) or { panic(err) }
	assert server.port == 3
}

fn test_parse_file_reports_a_missing_file() {
	doc := parse_file('jsonc_no_such_file.jsonc') or {
		assert err.msg().contains('jsonc: could not read')
		return
	}
	assert false, 'expected a missing file to fail, got ${doc.str()}'
}

fn test_parse_error_reports_a_dialect_violation() {
	parse_text('{a: 1}') or {
		assert err.msg().contains('jsonc: 1:2:')
		assert err.msg().contains('not quoted')
		return
	}
	assert false, 'expected an unquoted key to be rejected'
}

fn test_decode_preserves_64_bit_integer_precision() {
	assert decode[u64]('18446744073709551615')! == u64(18446744073709551615)
	assert decode[i64]('9007199254740993')! == i64(9007199254740993)
}

// Exercise parse_text_opts and parse_file_opts with explicit options.
//
// Every input is a literal except the two the test writes itself into
// `os.vtmp_dir()`. The messages and positions below were read off the running
// library: the violation is reported at the offending token, and the offsets
// are recovered from the source text by the module's own `locate`.

const trailing_comma = '{"a": 1,}'

const strict_doc = '{"a": 1}'

fn write_fixture(name string, text string) !string {
	path := os.join_path(os.vtmp_dir(), name)
	os.write_file(path, text)!
	return path
}

fn test_parse_text_opts_accepts_a_trailing_comma_when_allowed() {
	doc := parse_text_opts(trailing_comma, ParseOpts{
		allow_trailing_comma: true
	})!
	// Measured: the comma is not part of the parsed tree, only a spelling.
	assert doc.str() == '{"a":1}'
	assert doc.value('a').int() == 1
	if v := doc.get('a') {
		assert v.int() == 1
	} else {
		assert false, 'the key must still resolve'
	}
}

fn test_parse_text_opts_rejects_a_trailing_comma_by_default() {
	if _ := parse_text_opts(trailing_comma, ParseOpts{}) {
		assert false, 'a trailing comma must be refused without the option'
	} else {
		assert err is ParseError
		// The violation is reported at the comma, which is line 1 column 8 of
		// `{"a": 1,}`.
		assert err.msg() == 'jsonc: 1:8: a trailing comma is not valid JSONC'
	}
}

fn test_parse_text_opts_agrees_with_parse_text_for_a_clean_document() {
	from_opts := parse_text_opts(strict_doc, ParseOpts{})!
	direct := parse_text(strict_doc)!
	assert from_opts.str() == direct.str()
	assert from_opts.root is map[string]json2.Any
	assert from_opts.value('a').int() == 1
	// The document decodes into a plain V type through the JSON5 decoder.
	assert decode[map[string]int](strict_doc)! == {
		'a': 1
	}
}

fn test_parse_text_opts_still_enforces_the_dialect_with_the_option_set() {
	// `allow_trailing_comma` relaxes exactly one rule: an unquoted key is
	// still refused, at the key rather than at the end of the object.
	if _ := parse_text_opts('{a: 1,}', ParseOpts{
		allow_trailing_comma: true
	}) {
		assert false, 'an unquoted key must be refused'
	} else {
		assert err.msg() == 'jsonc: 1:2: the key `a` is not quoted, which JSON does not allow'
	}
}

fn test_parse_text_opts_returns_the_json5_error_for_malformed_input() {
	// A document that is not well formed JSON never reaches a dialect rule.
	if _ := parse_text_opts('{"a":', ParseOpts{
		allow_trailing_comma: true
	}) {
		assert false, 'malformed input must be refused'
	} else {
		if err is json2.JsonScanError {
			assert err.line == 1
			assert err.character == 6
			assert err.message.contains('value')
		} else {
			assert false, err.msg()
		}
	}
}

fn test_parse_file_opts_reads_a_document_from_disk() {
	path := write_fixture('x_jsonc_opts_test_clean.jsonc', '{"a": 1,\n "b": 2}\n')!
	defer {
		os.rm(path) or {}
	}
	doc := parse_file_opts(path, ParseOpts{})!
	assert doc.str() == '{"a":1,"b":2}'
	assert doc.value('b').int() == 2
}

fn test_parse_file_opts_honours_the_option_on_a_file() {
	path := write_fixture('x_jsonc_opts_test_trailing.jsonc', trailing_comma)!
	defer {
		os.rm(path) or {}
	}
	// Same file, same caller: the option is the only difference.
	assert parse_file_opts(path, ParseOpts{ allow_trailing_comma: true })!.value('a').int() == 1
	if _ := parse_file_opts(path, ParseOpts{}) {
		assert false, 'the strict read must refuse the same file'
	} else {
		assert err.msg() == 'jsonc: 1:8: a trailing comma is not valid JSONC'
	}
}

fn test_parse_file_opts_names_the_file_in_a_read_error() {
	missing := os.join_path(os.vtmp_dir(), 'x_jsonc_opts_test_missing.jsonc')
	if _ := parse_file_opts(missing, ParseOpts{}) {
		assert false, 'a missing file must error'
	} else {
		assert err.msg().starts_with('jsonc: could not read')
		assert err.msg().contains(missing)
	}
}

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
	for separator in json5_line_terminators {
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

fn test_lex_accepts_rfc_whitespace() {
	assert first_violation('{"a"' + ch(0x20) + ':' + ch(0x09) + '1' + ch(0x0A) +
		'}') == ''
	// An empty document is only whitespace, and it is the parser that refuses it.
	assert first_violation(ch(0x20) + ch(0x0A) + ch(0x0D) + ch(0x09)) == ''
}

const test_non_json_whitespace = [0x0B, 0x0C, 0xA0, 0x1680, 0x2000, 0x2001, 0x200A, 0x2028, 0x2029,
	0x202F, 0x205F, 0x3000]!

fn test_lex_rejects_json5_only_whitespace() {
	// The shared scanner skips all of these as trivia, so the token pass never
	// sees them and the raw walk is the only place they can be caught. Vertical
	// tab and form feed are the ASCII pair and U+00A0 is named in the shared
	// `is_whitespace`; the rest are Unicode space separators and line terminators.
	for code in test_non_json_whitespace {
		assert first_violation('{"a"' + ch(code) + ': 1}').contains('not whitespace between JSON tokens')
	}
}

fn test_lex_rejects_an_interior_byte_order_mark() {
	// The documented exception is a leading mark, which new_cursor steps over.
	assert first_violation(ch(0xFEFF) + '{"a": 1}') == ''
	assert first_violation('{"a"' + ch(0xFEFF) + ': 1}').contains('U+FEFF')
	assert first_violation('{"a": 1' + ch(0xFEFF) + '}').contains('U+FEFF')
}

const test_comment_whitespace = [0x0B, 0x0C, 0xA0, 0x3000]!

fn test_lex_allows_json5_whitespace_inside_comments_and_strings() {
	// Inside a comment the text is opaque, and inside a string the string rules
	// decide, so none of these is a whitespace question.
	for code in test_comment_whitespace {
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
	for separator in json5_line_terminators {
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
	for separator in json5_line_terminators {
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

const test_truncated_utf8_suffixes = ['\xe2', '\xe2\x80']!

fn test_strip_comments_handles_unterminated_block_comment() {
	// Everything after the opening delimiter is comment, to the end of input.
	out := strip_comments('{"a": 1 /* rest')
	assert out.len == 15
	assert out.starts_with('{"a": 1 ')
	assert !out.contains('r')
	assert !out.contains('e')
	assert !out.contains('s')
	assert !out.contains('t')
	for suffix in test_truncated_utf8_suffixes {
		text := '/* tail' + suffix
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
	return unsafe { validate(text, opts) }
}

// violation_in returns the ParseError that `validate` finds in `text`.
fn violation_in(text string) &ParseError {
	return unsafe { validate(text, ParseOpts{}) }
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

const escaped_unquoted_keys = [r'\u0061', r'clé\u0031', r'\u0074rue', r'Inf\u0069nity']!

fn test_validate_escaped_unquoted_keys_keep_original_spans() {
	for key in escaped_unquoted_keys {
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

const test_leading_zero_documents = ['{"a": 01}', '{"a": 00.5}', '{"a": -01}', '{"a": 00}', '[01]']!

fn test_validate_leaves_leading_zero_errors_to_scanner() {
	for text in test_leading_zero_documents {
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
	for separator in json5_line_terminators {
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
