import io
import json2 as json

struct ChunkedReader {
	data       []u8
	chunk_size int
mut:
	pos int
}

fn (mut r ChunkedReader) read(mut buf []u8) !int {
	if r.pos >= r.data.len {
		return io.Eof{}
	}
	mut n := r.chunk_size
	remaining := r.data.len - r.pos
	if n > remaining {
		n = remaining
	}
	if n > buf.len {
		n = buf.len
	}
	read := copy(mut buf[..n], r.data[r.pos..r.pos + n])
	r.pos += read
	return read
}

fn test_public_scanner_iterates_tokens() {
	mut scanner := json.new_scanner('{"items":[1,true,null,"x"]}')
	mut got := []string{}
	for {
		token := scanner.next()!
		got << '${token.kind}:${token.literal()}'
		if token.is_eof() {
			break
		}
	}
	assert got == [
		'lcbr:',
		'str:items',
		'colon:',
		'lsbr:',
		'int:1',
		'comma:',
		'bool:true',
		'comma:',
		'null:null',
		'comma:',
		'str:x',
		'rsbr:',
		'rcbr:',
		'eof:',
	]
}

fn test_reader_scanner_iterates_tokens() {
	mut reader := ChunkedReader{
		data:       '[10,true,"chunked",null]'.bytes()
		chunk_size: 2
	}
	mut scanner := json.new_reader_scanner(reader: reader, buffer_size: 3)
	defer {
		scanner.free()
	}
	mut got := []string{}
	for {
		token := scanner.next()!
		got << '${token.kind}:${token.literal()}'
		if token.is_eof() {
			break
		}
	}
	assert got == [
		'lsbr:',
		'int:10',
		'comma:',
		'bool:true',
		'comma:',
		'str:chunked',
		'comma:',
		'null:null',
		'rsbr:',
		'eof:',
	]
}

fn test_reader_scanner_reports_errors() {
	mut reader := ChunkedReader{
		data:       r'["\z"]'.bytes()
		chunk_size: 1
	}
	mut scanner := json.new_reader_scanner(reader: reader, buffer_size: 1)
	defer {
		scanner.free()
	}
	assert scanner.next()!.kind == .lsbr
	scanner.next() or {
		assert err.msg().contains('invalid backslash escape')
		return
	}
	assert false
}

const replacement = 'efbfbd'

struct StringCase {
	json string
	hex  string
}

const string_cases = [
	StringCase{
		json: r'"\ud83d\ude00"'
		hex:  'f09f9880'
	},
	StringCase{
		json: r'"\uD83D\uDE00"'
		hex:  'f09f9880'
	},
	StringCase{
		json: r'"\ud800\udc00"'
		hex:  'f0908080'
	},
	StringCase{
		json: r'"\udbff\udfff"'
		hex:  'f48fbfbf'
	},
	StringCase{
		json: r'"abc\ud83d\ude00"'
		hex:  '616263f09f9880'
	},
	StringCase{
		json: r'"\ud83d\ude00abc"'
		hex:  'f09f9880616263'
	},
	StringCase{
		json: r'"\ud83d\ude00\ud83d\ude01"'
		hex:  'f09f9880f09f9881'
	},
	StringCase{
		json: r'"\ud83d"'
		hex:  replacement
	},
	StringCase{
		json: r'"\ude00"'
		hex:  replacement
	},
	StringCase{
		json: r'"a\ud83db"'
		hex:  '61' + replacement + '62'
	},
	StringCase{
		json: r'"\ude00\ud83d"'
		hex:  replacement + replacement
	},
	StringCase{
		json: r'"\ud83d\ud83d\ude00"'
		hex:  replacement + 'f09f9880'
	},
	StringCase{
		json: r'"\ud83d\ude00\ude00"'
		hex:  'f09f9880' + replacement
	},
	StringCase{
		json: r'"\ud83dx\ude00"'
		hex:  replacement + '78' + replacement
	},
	StringCase{
		json: r'"\ud83d\n\ude00"'
		hex:  replacement + '0a' + replacement
	},
	StringCase{
		json: r'"\ud83d\u0041"'
		hex:  replacement + '41'
	},
	StringCase{
		json: r'"\u0041\u00e9\u20ac\ud7ff\ue000\uffff"'
		hex:  '41c3a9e282aced9fbfee8080efbfbf'
	},
	StringCase{
		json: '"plain é € 😀"'
		hex:  'plain é € 😀'.bytes().hex()
	},
]

fn test_scanner_joins_surrogate_pair_escapes() {
	for c in string_cases {
		mut scanner := json.new_scanner(c.json)
		token := scanner.next()!
		assert token.kind == .str, c.json
		assert token.lit.hex() == c.hex, c.json
		assert scanner.next()!.is_eof(), c.json

		mut from_bytes := json.new_scanner_from_bytes(c.json.bytes())
		assert from_bytes.next()!.lit.hex() == c.hex, c.json
	}
}

fn test_reader_scanner_joins_surrogate_pair_escapes() {
	for chunk_size in [1, 5, 4096] {
		for c in string_cases {
			mut reader := ChunkedReader{
				data:       c.json.bytes()
				chunk_size: chunk_size
			}
			mut scanner := json.new_reader_scanner(reader: reader, buffer_size: chunk_size)
			token := scanner.next()!
			assert token.kind == .str, '${c.json} in chunks of ${chunk_size}'
			assert token.lit.hex() == c.hex, '${c.json} in chunks of ${chunk_size}'
			assert scanner.next()!.is_eof(), '${c.json} in chunks of ${chunk_size}'
			scanner.free()
		}
	}
}

const array_json = r'["\ud83d\ude00", 7, "\ud83d", true]'
const array_tokens = ['lsbr:', 'str:f09f9880', 'comma:', 'int:37', 'comma:', 'str:efbfbd', 'comma:',
	'bool:74727565', 'rsbr:', 'eof:']

fn test_scanner_goes_on_after_a_surrogate_pair() {
	mut scanner := json.new_scanner(array_json)
	mut got := []string{}
	for {
		token := scanner.next()!
		got << '${token.kind}:${token.lit.hex()}'
		if token.is_eof() {
			break
		}
	}
	assert got == array_tokens
}

fn test_reader_scanner_goes_on_after_a_surrogate_pair() {
	mut reader := ChunkedReader{
		data:       array_json.bytes()
		chunk_size: 3
	}
	mut scanner := json.new_reader_scanner(reader: reader, buffer_size: 3)
	defer {
		scanner.free()
	}
	mut got := []string{}
	for {
		token := scanner.next()!
		got << '${token.kind}:${token.lit.hex()}'
		if token.is_eof() {
			break
		}
	}
	assert got == array_tokens
}

const error_cases = {
	r'"\ud83d\ude0"':  'unicode escape must have 4 hex digits'
	r'"\ud83d\ude0x"': 'is not a hex digit'
	r'"\ud83d\uDE00':  'missing double quotes in string closing'
}

fn test_scanner_still_reports_malformed_escapes() {
	for text, message in error_cases {
		mut scanner := json.new_scanner(text)
		if token := scanner.next() {
			assert false, '${text} gave the token ${token.lit.hex()}'
		} else {
			assert err.msg().contains(message), text
		}
	}
}

fn test_reader_scanner_still_reports_malformed_escapes() {
	for text, message in error_cases {
		mut reader := ChunkedReader{
			data:       text.bytes()
			chunk_size: 1
		}
		mut scanner := json.new_reader_scanner(reader: reader, buffer_size: 1)
		if token := scanner.next() {
			assert false, '${text} gave the token ${token.lit.hex()}'
		} else {
			assert err.msg().contains(message), text
		}
		scanner.free()
	}
}

fn test_raw_decode_string() {
	str := json.decode[json.Any]('"Hello!"')!
	assert str.str() == 'Hello!'
}

fn test_raw_decode_string_escape() {
	jstr := json.decode[json.Any]('"\\u001b"')!
	str := jstr.str()
	assert str.len == 1
	assert str[0] == 27
}

fn test_raw_decode_number() {
	num := json.decode[json.Any]('123')!
	assert num.int() == 123
}

fn test_raw_decode_array() {
	raw_arr := json.decode[json.Any]('["Foo", 1]')!
	arr := raw_arr.as_array()
	assert arr[0] or { 0 }.str() == 'Foo'
	assert arr[1] or { 0 }.int() == 1
}

fn test_raw_decode_bool() {
	bol := json.decode[json.Any]('false')!
	assert bol.bool() == false
}

fn test_raw_decode_map() {
	raw_mp := json.decode[json.Any]('{"name":"Bob","age":20}')!
	mp := raw_mp.as_map()
	assert mp['name'] or { 0 }.str() == 'Bob'
	assert mp['age'] or { 0 }.int() == 20
}

fn test_raw_decode_invalid() {
	json.decode[json.Any]('1z') or {
		assert err.msg().contains('1:2: Invalid json: Syntax: invalid value. Unexpected character after number end')
		return
	}
	assert false
}

fn test_raw_decode_string_with_dollarsign() {
	str := json.decode[json.Any](r'"Hello $world"')!
	assert str.str() == r'Hello $world'
}

fn test_raw_decode_map_with_escaped_backslashes_before_string_end() {
	content := r'{"some_name": "some_value \n [ ] { } ( ) , ; ? * = ! \\@ \\"}'
	raw_mp := json.decode[json.Any](content)!
	mp := raw_mp.as_map()
	assert mp['some_name'] or { 0 }.str() == 'some_value \n [ ] { } ( ) , ; ? * = ! \\@ \\'
}

fn test_raw_decode_map_with_whitespaces() {
	raw_mp := json.decode[json.Any](' \n\t{"name":"Bob","age":20}\n\t')!
	mp := raw_mp.as_map()
	assert mp['name'] or { 0 }.str() == 'Bob'
	assert mp['age'] or { 0 }.int() == 20
}

fn test_raw_decode_map_invalid() {
	json.decode[json.Any]('{"name","Bob","age":20}') or {
		assert err.msg().contains('1:8: Invalid json: Syntax: expected `:`, got `,`')
		return
	}
	assert false
}

fn test_raw_decode_array_invalid() {
	json.decode[json.Any]('["Foo", 1,}') or {
		assert err.msg().contains('1:11: Invalid json: Syntax: unknown value kind')
		return
	}
	assert false
}

struct Foo {
	int  []int
	str  []string
	f32  []f32
	oint []?int
}

// fn test_decode_array_fields() {
//	input := '{"int":[0, 1], "str":["2", "3"], "f32": [4.0, 5.0], "oint": [6, null]}'
//	foo := json.decode[Foo](input)!
//	assert foo.int == [0, 1]
//	assert foo.str == ['2', '3']
//	assert foo.f32 == [f32(4.0), 5.0]
//	a, b := foo.oint[0], foo.oint[1]
//	assert a? == 6
//	assert b? == 0
//}

struct ContactItem {
	description string
	telnr       string
}

struct User {
	name    string
	age     int
	contact ContactItem
}

fn test_decode_missing_comma() {
	data := '{
				"name": "Frodo",
				"age": 25
				"contact": {
					"description": "descr",
					"telnr": "+32333"
				}
			}'
	_ := json.decode[User](data) or { return }
	assert false
}

pub struct Stru {
	val  int
	val2 string
	val3 Stru2
}

pub struct Stru2 {
	a               int
	brazilian_steak string
}

struct StructType[T] {
mut:
	val T
}

struct StructTypeOption[T] {
mut:
	val ?T
}

struct StructTypePointer[T] {
mut:
	val &T
}

fn test_array_of_strings() {
	// Structs
	assert json.decode[StructType[string]]('{"val": "2"}')! == StructType{
		val: '2'
	}
	assert json.decode[StructType[int]]('{"val": 2}')! == StructType{
		val: 2
	}

	// maps
	assert json.decode[map[string]string]('{"val": "2"}')! == {
		'val': '2'
	}
	assert json.decode[map[string]int]('{"val": 2}')! == {
		'val': 2
	}

	// nested map
	assert json.decode[map[string]map[string]string]('{"val": {"val2": "2"}}')! == {
		'val': {
			'val2': '2'
		}
	}

	// nested struct
	assert json.decode[Stru]('{"val": 1, "val2": "lala", "val3": {"a": 2, "brazilian_steak": "leleu"}}')! == Stru{
		val:  1
		val2: 'lala'
		val3: Stru2{
			a:               2
			brazilian_steak: 'leleu'
		}
	}

	// pretty print
	assert json.decode[Stru]('{
		"val": 1,
		"val2": "lala",
		"val3": {
			"a": 2,
			"brazilian_steak": "leleu"
		}
	}')! == Stru{
		val:  1
		val2: 'lala'
		val3: Stru2{
			a:               2
			brazilian_steak: 'leleu'
		}
	}
}

fn test_check_if_json_match() {
	// /* Test wrong string values */
	mut has_error := false

	json.decode[string]('{"key": "value"}') or {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 1
			assert err.message == 'Data: Expected string, but got object'
		}
		has_error = true
	}
	assert has_error, 'Expected error'
	has_error = false

	json.decode[map[string]string]('"value"') or {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 1
			assert err.message == 'Data: Expected object, but got string'
		}
		has_error = true
	}
	assert has_error, 'Expected error'
	has_error = false

	json.decode[[]int]('{"key": "value"}') or {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 1
			assert err.message == 'Data: Expected array, but got object'
		}
		has_error = true
	}
	assert has_error, 'Expected error'
	has_error = false

	json.decode[string]('[1, 2, 3]') or {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 1
			assert err.message == 'Data: Expected string, but got array'
		}
		has_error = true
	}
	assert has_error, 'Expected error'
	has_error = false

	json.decode[int]('{"key": "value"}') or {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 1
			assert err.message == 'Data: Expected number, but got object'
		}
		has_error = true
	}
	assert has_error, 'Expected error'
	has_error = false

	json.decode[bool]('{"key": "value"}') or {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 1
			assert err.message == 'Data: Expected boolean, but got object'
		}
		has_error = true
	}
	assert has_error, 'Expected error'
	has_error = false

	// /* Right string values */
	json.decode[string]('"value"') or { assert false }

	json.decode[map[string]string]('{"key": "value"}') or { assert false }

	json.decode[[]int]('[1, 2, 3]') or { assert false }

	json.decode[string]('"string"') or { assert false }

	json.decode[int]('123') or { assert false }

	json.decode[bool]('true') or { assert false }

	json.decode[bool]('false') or { assert false }
}

fn test_check_json_format() {
	json_and_error_message := [
		{
			'json':  ']'
			'error': 'Syntax: unknown value kind'
		},
		{
			'json':  '}'
			'error': 'Syntax: unknown value kind'
		},
		{
			'json':  'truely'
			'error': 'Syntax: invalid value. Unexpected character after boolean end'
		},
		{
			'json':  '0[1]'
			'error': 'Syntax: invalid value. Unexpected character after number end'
		},
		{
			'json':  'null}'
			'error': 'Syntax: invalid value. Unexpected character after null end'
		},
		{
			'json':  'true, []]'
			'error': 'Syntax: invalid value. Unexpected character after boolean end'
		},
		{
			'json':  '1}0'
			'error': 'Syntax: invalid value. Unexpected character after number end'
		},
		{
			'json':  '"a":'
			'error': 'Syntax: invalid value. Unexpected character after string end'
		},
		{
			'json':  '[1] ]'
			'error': 'Syntax: invalid value. Unexpected character after array end'
		},
		{
			'json':  '{"a": 1}}'
			'error': 'Syntax: invalid value. Unexpected character after object end'
		},
		{
			'json':  '[1, 2, g3]'
			'error': 'Syntax: unknown value kind'
		},
		{
			'json':  '[1, 2,, 3]'
			'error': 'Syntax: unknown value kind'
		},
		{
			'json':  '{"key": 123'
			'error': 'Syntax: expected object end'
		},
		{
			'json':  '{"key": 123,'
			'error': 'Syntax: EOF: expected object key'
		},
		{
			'json':  '{"key": 123, "key2": 456,}'
			'error': 'Syntax: Cannot use `,`, before `}`'
		},
		{
			'json':  '[[1, 2, 3], [4, 5, 6],]'
			'error': 'Syntax: Cannot use `,`, before `]`'
		},
		{
			'json':  '    '
			'error': 'Syntax: EOF: empty json'
		},
		{
			'json':  '"'
			'error': 'Syntax: EOF: string not closed'
		},
		{
			'json':  '"not closed'
			'error': 'Syntax: EOF: string not closed'
		},
		{
			'json':  '"\\"'
			'error': 'Syntax: EOF: string not closed'
		},
		{
			'json':  '"\\u8"'
			'error': 'Syntax: short unicode escape sequence \\u8'
		},
		{
			'json':  '['
			'error': 'Syntax: EOF: expected array end'
		},
		{
			'json':  '[    '
			'error': 'Syntax: EOF: expected array end'
		},
		{
			'json':  '{'
			'error': 'Syntax: EOF: expected object end'
		},
		{
			'json':  '{    '
			'error': 'Syntax: EOF: expected object end'
		},
		{
			'json':  '{"key": "value"    '
			'error': 'Syntax: EOF: expected object end'
		},
		{
			'json':  '{\n"a": 1\n'
			'error': 'Syntax: EOF: expected object end'
		},
	]

	for json_and_error in json_and_error_message {
		mut has_error := false

		json.decode[json.Any](json_and_error['json']) or {
			if err is json.JsonDecodeError {
				assert err.message == json_and_error['error'], '${json_and_error['json']}: ${err.message}'
			}
			has_error = true
		}
		assert has_error, 'Expected error ${json_and_error['error']}'
	}
}
