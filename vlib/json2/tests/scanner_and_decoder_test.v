import io
import json2 as json

fn scanner_bytes(text string) []u8 {
	// The scanners only read these bytes, and the fixtures outlive the scanners.
	return unsafe { text.str.vbytes(text.len) }
}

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
		data:       scanner_bytes('[10,true,"chunked",null]')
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
		data:       scanner_bytes(r'["\z"]')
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

const replacement = '\ufffd'

struct StringCase {
	json string
	want string
}

const string_cases = [
	StringCase{
		json: r'"\ud83d\ude00"'
		want: '😀'
	},
	StringCase{
		json: r'"\uD83D\uDE00"'
		want: '😀'
	},
	StringCase{
		json: r'"\ud800\udc00"'
		want: '\U00010000'
	},
	StringCase{
		json: r'"\udbff\udfff"'
		want: '\U0010ffff'
	},
	StringCase{
		json: r'"abc\ud83d\ude00"'
		want: 'abc😀'
	},
	StringCase{
		json: r'"\ud83d\ude00abc"'
		want: '😀abc'
	},
	StringCase{
		json: r'"\ud83d\ude00\ud83d\ude01"'
		want: '😀😁'
	},
	StringCase{
		json: r'"\ud83d"'
		want: replacement
	},
	StringCase{
		json: r'"\ude00"'
		want: replacement
	},
	StringCase{
		json: r'"a\ud83db"'
		want: 'a' + replacement + 'b'
	},
	StringCase{
		json: r'"\ude00\ud83d"'
		want: replacement + replacement
	},
	StringCase{
		json: r'"\ud83d\ud83d\ude00"'
		want: replacement + '😀'
	},
	StringCase{
		json: r'"\ud83d\ude00\ude00"'
		want: '😀' + replacement
	},
	StringCase{
		json: r'"\ud83dx\ude00"'
		want: replacement + 'x' + replacement
	},
	StringCase{
		json: r'"\ud83d\n\ude00"'
		want: replacement + '\n' + replacement
	},
	StringCase{
		json: r'"\ud83d\u0041"'
		want: replacement + 'A'
	},
	StringCase{
		json: r'"\u0041\u00e9\u20ac\ud7ff\ue000\uffff"'
		want: 'Aé€\ud7ff\ue000\uffff'
	},
	StringCase{
		json: '"plain é € 😀"'
		want: 'plain é € 😀'
	},
]

fn test_scanner_joins_surrogate_pair_escapes() {
	for c in string_cases {
		want := scanner_bytes(c.want)
		mut scanner := json.new_scanner(c.json)
		token := scanner.next()!
		assert token.kind == .str, c.json
		assert token.lit == want, c.json
		assert scanner.next()!.is_eof(), c.json

		mut from_bytes := json.new_scanner_from_bytes(scanner_bytes(c.json))
		assert from_bytes.next()!.lit == want, c.json
	}
}

fn test_reader_scanner_joins_surrogate_pair_escapes() {
	for chunk_size in [1, 5, 4096] {
		for c in string_cases {
			mut reader := ChunkedReader{
				data:       scanner_bytes(c.json)
				chunk_size: chunk_size
			}
			mut scanner := json.new_reader_scanner(reader: reader, buffer_size: chunk_size)
			token := scanner.next()!
			assert token.kind == .str, '${c.json} in chunks of ${chunk_size}'
			assert token.lit == scanner_bytes(c.want), '${c.json} in chunks of ${chunk_size}'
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
		data:       scanner_bytes(array_json)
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
			data:       scanner_bytes(text)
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

pub struct NestedRecord {
	val  int
	val2 string
	val3 NestedValue
}

pub struct NestedValue {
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
	assert json.decode[NestedRecord]('{"val": 1, "val2": "lala", "val3": {"a": 2, "brazilian_steak": "leleu"}}')! == NestedRecord{
		val:  1
		val2: 'lala'
		val3: NestedValue{
			a:               2
			brazilian_steak: 'leleu'
		}
	}

	// pretty print
	assert json.decode[NestedRecord]('{
		"val": 1,
		"val2": "lala",
		"val3": {
			"a": 2,
			"brazilian_steak": "leleu"
		}
	}')! == NestedRecord{
		val:  1
		val2: 'lala'
		val3: NestedValue{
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

fn test_decode_arrays_of_primitives() {
	assert json.decode[[]int]('[1, 2, 3]')! == [1, 2, 3]

	assert json.decode[[]string]('["a", "b", "c"]')! == ['a', 'b', 'c']

	assert json.decode[[]bool]('[true, false, true]')! == [true, false, true]

	assert json.decode[[]f64]('[1.1, 2.2, 3.3]')! == [1.1, 2.2, 3.3]

	// nested arrays
	assert json.decode[[][]int]('[[1, 22], [333, 4444]]')! == [
		[1, 22],
		[333, 4444],
	]

	assert json.decode[[][]string]('[["a", "b"], ["c", "d"]]')! == [
		['a', 'b'],
		['c', 'd'],
	]

	assert json.decode[[][]bool]('[[true, false], [false, true]]')! == [
		[true, false],
		[false, true],
	]
}

fn test_array_of_struct() {
	assert json.decode[[]StructType[int]]('[{"val": 1}, {"val": 2}, {"val": 3}, {"val": 4}]')! == [
		StructType{
			val: 1
		},
		StructType{
			val: 2
		},
		StructType{
			val: 3
		},
		StructType{
			val: 4
		},
	]
}

struct Data {
	name string
	data [][]f64
}

fn test_nested_float_arrays_in_struct() {
	json_data := '{"name":"test","data":[[1,2,3],[4,5,6]]}'
	info := json.decode[Data](json_data)!
	assert info.name == 'test'
	assert info.data == [[1.0, 2, 3], [4.0, 5, 6]]
}

struct Dataset {
	values [][]string
}

struct Dataset2 {
	values [][]u8
}

fn test_nested_string_array_round_trip() {
	d := Dataset{
		values: [
			['a', 'b', 'c'],
			['d', 'e', 'f'],
		]
	}
	s := json.encode(d)
	d2 := json.decode[Dataset](s)!
	assert d2.values == d.values
}

fn test_nested_u8_array_round_trip() {
	d := Dataset2{
		values: [
			[u8(1), 2, 3, 4, 5],
			[u8(2), 3, 4, 5, 6],
		]
	}
	s := json.encode(d)
	d2 := json.decode[Dataset2](s)!
	assert d2.values == d.values
}

struct FixedElem {
	value int = 7
}

struct FixedFields {
mut:
	nums  [3]int = [1, 2, 3]!
	elems [2]FixedElem
	ptrs  [2]&FixedElem
	grid  [2][2]int
}

fn test_fixed_array() {
	mut expected := [3]int{}
	expected[0] = 1
	expected[1] = 2
	expected[2] = 3
	assert json.decode[[3]int]('[1, 2, 3]')! == expected
}

fn test_fixed_array_to_few() {
	json.decode[[4]int]('[1, 2, 3]', strict: true) or {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 8
			assert err.message == 'Data: Fixed size array expected 4 elements but got 3 elements'
		}

		return
	}
	assert false
}

fn test_fixed_array_to_many() {
	json.decode[[2]int]('[1, 2, 3]', strict: true) or {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 8
			assert err.message == 'Data: Fixed size array expected 2 elements but got 3 elements'
		}

		return
	}
	assert false
}

fn test_fixed_array_null_in_strict_mode() {
	json.decode[FixedFields]('{"nums":null}', strict: true) or {
		assert err.msg().contains('Expected array, but got null')
		return
	}
	assert false
}

fn test_fixed_array_lenient_lengths() {
	assert json.decode[[4]int]('[1, 2, 3]')! == [1, 2, 3, 0]!
	assert json.decode[[2]int]('[1, 2, 3, {"skipped": [4]}]')! == [1, 2]!

	short := json.decode[FixedFields]('{"nums":[9],"elems":[{"value":4}],"ptrs":[{"value":5}],"grid":[[1],[2,3,4]]}')!
	assert short.nums == [9, 2, 3]!
	assert short.elems[0].value == 4
	assert short.elems[1].value == 7
	assert short.ptrs[0].value == 5
	assert short.ptrs[1] == unsafe { nil }
	assert short.grid == [[1, 0]!, [2, 3]!]!
}

fn test_fixed_array_lenient_null() {
	decoded := json.decode[FixedFields]('{"nums":null,"elems":null,"ptrs":[null,{"value":1}],"grid":[null,[3,4]]}')!
	assert decoded.nums == [1, 2, 3]!
	assert decoded.elems[0].value == 7
	assert decoded.ptrs[0] == unsafe { nil }
	assert decoded.ptrs[1].value == 1
	assert decoded.grid == [[0, 0]!, [3, 4]!]!
}

fn test_fixed_array_rejects_other_values() {
	json.decode[FixedFields]('{"nums":"123"}') or {
		assert err.msg().contains('Expected array, but got string')
		return
	}
	assert false
}

fn test_json_escape_low_chars() {
	assert json.decode[string](r'"\u001b"')! == '\u001b'
	assert json.decode[string](r'"\u000f"')! == '\u000f'
	assert json.decode[string](r'" "')! == '\u0020'
	assert json.decode[string](r'"\u0000"')! == '\u0000'
}

fn test_decode_escaped_string_round_trip() {
	escaped_strings := ['test', 'test\\sd', 'test\nsd', '\ntest', 'test\\"', 'test\\', 'test\u1234ps',
		'test\u1234', '\u1234\\\t"', '', '\uff0f', 'test \uff0f test', '😀', 'text 😀 text']

	json_string := json.encode[[]string](escaped_strings)
	decoded_strings := json.decode[[]string](json_string)!

	assert escaped_strings == decoded_strings
}

fn test_surrogate() {
	assert json.decode[string](r'"\ud83d\ude00"')! == '😀'
	assert json.decode[string](r'"\ud83d\ude00 text"')! == '😀 text'
}

// Lone `\uXXXX` surrogate escapes decode to their WTF-8 3-byte form instead of
// erroring (see https://github.com/vlang/v/issues/32389). RFC 8259 section 7
// allows any `\uXXXX` escape, JavaScript `JSON.parse` accepts lone surrogates,
// and `JSON.stringify` can emit them, so rejecting them made such input
// unreadable. A head surrogate directly followed by a trail surrogate escape
// still decodes as one code point (see test_surrogate).
fn test_lone_surrogate_decodes_as_wtf8() {
	assert json.decode[string](r'"\ud800"')! == '\xed\xa0\x80'
	assert json.decode[string](r'"\ud83d"')! == '\xed\xa0\xbd'
	assert json.decode[string](r'"\udc00"')! == '\xed\xb0\x80'
	assert json.decode[string](r'"\ude00"')! == '\xed\xb8\x80'
	assert json.decode[string](r'"a\udc00b"')! == 'a\xed\xb0\x80b'
	// A head surrogate only joins a trail surrogate escape directly after it;
	// otherwise each half is kept on its own, like JavaScript engines do.
	assert json.decode[string](r'"\ud83d\ud83d\ude00"')! == '\xed\xa0\xbd😀'
	assert json.decode[string](r'"\ud83d\ude00\ude00"')! == '😀\xed\xb8\x80'
	assert json.decode[string](r'"\ud83d\n\n\n\n"')! == '\xed\xa0\xbd\n\n\n\n'
	assert json.decode[string](r'"\ud83dx\ude00"')! == '\xed\xa0\xbdx\xed\xb8\x80'
	assert json.decode[string](r'"\ud83d\u0041"')! == '\xed\xa0\xbdA'
	// The report in #32389, via the generic value type.
	value := json.decode[json.Any]('["\\ud800", "a\\udc00b"]')!
	assert value.as_array().map(it.str()) == ['\xed\xa0\x80', 'a\xed\xb0\x80b']
}

// A preserved WTF-8 surrogate must encode as `\uXXXX` in both default and
// `escape_unicode` modes, so decode/encode/decode round-trips instead of
// emitting invalid UTF-8 (default) or three U+FFFD (escaped).
fn test_lone_surrogate_encode_roundtrip() {
	combo := json.decode[string](r'"\ud83d\ud83d\ude00"')!
	pair := json.decode[string](r'"\ud83d\ude00"')!
	for escape_unicode in [false, true] {
		// Lone units keep their lowercase escape in both modes.
		for raw in [r'"\ud800"', r'"\udc00"', r'"a\udc00b"'] {
			decoded := json.decode[string](raw)!
			encoded := json.encode(decoded, escape_unicode: escape_unicode)
			assert encoded == raw
			assert json.decode[string](encoded)! == decoded
		}
		// A lone head before a valid pair escapes on its own; the pair stays
		// one code point (raw emoji by default, surrogate pair when escaped).
		assert combo == '\xed\xa0\xbd😀'
		encoded_combo := json.encode(combo, escape_unicode: escape_unicode)
		if escape_unicode {
			assert encoded_combo == r'"\ud83d\uD83D\ude00"'
		} else {
			assert encoded_combo == '"\\ud83d😀"'
		}
		assert json.decode[string](encoded_combo)! == combo
		// Valid-pair control: no lone unit, so default keeps raw UTF-8.
		assert pair == '😀'
		encoded_pair := json.encode(pair, escape_unicode: escape_unicode)
		if escape_unicode {
			assert encoded_pair == r'"\uD83D\ude00"'
		} else {
			assert encoded_pair == '"😀"'
		}
		assert json.decode[string](encoded_pair)! == pair
		// The generic value type carries the same WTF-8 bytes as strings.
		any_value := json.decode[json.Any](r'"\ud800"')!
		encoded_any := json.encode(any_value, escape_unicode: escape_unicode)
		assert encoded_any == r'"\ud800"'
		assert json.decode[json.Any](encoded_any)!.str() == '\xed\xa0\x80'
		// Map keys go through the same string encoder, so they round-trip too.
		key_map := json.decode[map[string]string](r'{"\ud800":"v","a\udc00b":"w","ok":"x"}')!
		assert key_map.keys().len == 3
		encoded_map := json.encode(key_map, escape_unicode: escape_unicode)
		assert encoded_map.contains(r'\ud800')
		assert encoded_map.contains(r'\udc00')
		assert json.decode[map[string]string](encoded_map)! == key_map
	}
}

struct Inner {
mut:
	ok string
}

struct Outer {
mut:
	strings map[string]string
	inner   Inner
}

struct Base {
mut:
	id int
}

struct WithEmbed {
	Base
mut:
	name string
}

fn test_escaped_struct_and_map_keys() {
	o := json.decode[Outer](r'{"str\u0069ngs":{"o\u006b":"OK"},"\u0069nner":{"ok":"yes"}}')!
	assert o.strings['ok'] == 'OK'
	assert o.inner.ok == 'yes'
}

fn test_escaped_key_with_embed() {
	w := json.decode[WithEmbed](r'{"\u0069d": 7, "nam\u0065": "x"}')!
	assert w.id == 7
	assert w.name == 'x'
}

fn test_escaped_map_keys() {
	m := json.decode[map[string]string](r'{"\u006bey": "value", "a\"b\n": "c"}')!
	assert m['key'] == 'value'
	assert m['a"b\n'] == 'c'
	assert m.len == 2
}

fn test_unescaped_keys_still_match() {
	o := json.decode[Outer]('{"strings":{"ok":"OK"},"inner":{"ok":"yes"}}')!
	assert o.strings['ok'] == 'OK'
	assert o.inner.ok == 'yes'
}

fn test_escaped_key_roundtrip() {
	original := {
		'a"b\n': 1
	}
	assert json.decode[map[string]int](json.encode(original))! == original
}

fn test_json_string() {
	assert json.decode[string](r'"te\u2714st"')! == 'te✔st'
	assert json.decode[string](r'"te✔st"')! == 'te✔st'
	assert json.decode[string]('""')! == ''
}

fn test_json_string_emoji() {
	assert json.decode[string](r'"🐈"')! == '🐈'
	assert json.decode[string](r'"💀"')! == '💀'
	assert json.decode[string](r'"🐈💀"')! == '🐈💀'
}

fn test_json_string_non_ascii() {
	assert json.decode[string](r'"\u3072\u3089\u304c\u306a"')! == 'ひらがな'
	assert json.decode[string]('"a\\u3072b\\u3089c\\u304cd\\u306ae fgh"')! == 'aひbらcがdなe fgh'
	assert json.decode[string]('"\\u3072\\u3089\\u304c\\u306a"')! == 'ひらがな'
}

fn test_utf8_strings_are_not_modified() {
	assert json.decode[string]('"ü"')! == 'ü'
	assert json.decode[string]('"Schilddrüsenerkrankungen"')! == 'Schilddrüsenerkrankungen'
}

fn test_complete_unicode_escape_missing_closing_quote() {
	json.decode[string](r'"\u1234') or {
		assert err.msg().contains('EOF: string not closed')
		return
	}
	assert false
}

fn test_json_string_invalid_escapes() {
	mut has_error := false

	json.decode[string](r'"\x"') or {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 3
			assert err.message == 'Syntax: unknown escape sequence'
		}
		has_error = true
	} // Invalid escape

	assert has_error, 'Expected error'
	has_error = false

	json.decode[string](r'"\u123"') or {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 3
			assert err.message == 'Syntax: short unicode escape sequence \\u123'
		}
		has_error = true
	} // Incomplete Unicode

	assert has_error, 'Expected error'
}

fn test_json_string_whitespace() {
	// Test strings with whitespace
	assert json.decode[string]('"   "')! == '   '
	assert json.decode[string](r'"\t\n\r"')! == '\t\n\r'
	assert json.decode[string]('\t\n"ok"\r')! == 'ok'
}

fn test_json_string_rejects_unescaped_controls() ! {
	for ch in 0 .. 0x20 {
		value := 'a' + u8(ch).ascii_str() + 'b'
		if _ := json.decode[string]('"${value}"') {
			assert false, 'accepted raw control byte ${ch}'
		}
		assert json.decode[string](json.encode(value))! == value
	}
	if _ := json.decode[json.Any]('{"a\tb":1}') {
		assert false, 'accepted a raw tab in a key'
	}
}

type Prices = Price | []Price

pub struct ShopResponseData {
	attributes Attributes
}

struct Attributes {
	price ?Prices
}

struct Price {
	net f64
}

pub type Animal = Cat | Dog

pub struct Cat {
	cat_name string
}

pub struct Dog {
	dog_name string
}

type Sum = int | string | bool | []string

type StructSumTypes = Stru | Stru2

type Mixed = Cat | int | map[string]int

type Maybes = ?int | ?string

type MultiArray = []int
	| []bool
	| [][]string
	| []map[string]map[string][]int
	| map[string]json.Any
	| string

type StructLists = Cat | []Cat | map[string]Dog

type SumAlias = Sum

struct AliasWrap {
	val SumAlias
}

struct Empty1 {
	a ?string @[omitempty]
}

type Elem1 = int | Empty1

pub struct Stru {
	val  int
	val2 string
	val3 Stru2
	val4 int
	val5 int
}

pub struct Stru2 {
	a     int
	steak string
}

type NewAny = int | string | bool | []NewAny | map[string]NewAny | ?int

fn test_simple_sum_type() {
	assert json.decode[Sum]('1')! == Sum(1)

	assert json.decode[Sum]('"hello"')! == Sum('hello')

	assert json.decode[Sum]('true')! == Sum(true)
	assert json.decode[Sum]('false')! == Sum(false)

	assert json.decode[Sum]('["1", "2", "3"]')! == Sum(['1', '2', '3'])
}

fn test_any_sum_type() {
	assert json.decode[json.Any]('1')! == json.Any(f64(1))
	assert json.decode[json.Any]('123321')! == json.Any(f64(123321))

	assert json.decode[json.Any]('"hello"')! == json.Any('hello')

	assert json.decode[json.Any]('true')! == json.Any(true)
	assert json.decode[json.Any]('false')! == json.Any(false)

	assert json.decode[json.Any]('1.1')! == json.Any(f64(1.1))

	assert json.decode[[]json.Any]('["1", "2", "3"]')! == [json.Any('1'), json.Any('2'), json.Any('3')]
	assert json.decode[json.Any]('["1", "2", "3"]')! == json.Any([json.Any('1'), json.Any('2'),
		json.Any('3')])

	assert json.decode[[]json.Any]('[true, false, true]')! == [json.Any(true), json.Any(false),
		json.Any(true)]
	assert json.decode[json.Any]('[true, false, true]')! == json.Any([json.Any(true), json.Any(false),
		json.Any(true)])

	assert json.decode[json.Any]('{"hello": "world"}')! == json.Any({
		'hello': json.Any('world')
	})

	assert json.decode[map[string]json.Any]('{"hello": "world"}')! == {
		'hello': json.Any('world')
	}

	assert json.decode[json.Any]('{"hello1": {"hello2": "world"}}')! == json.Any({
		'hello1': json.Any({
			'hello2': json.Any('world')
		})
	})

	assert json.decode[NewAny]('{"name": null, "value": "hi"}')! == NewAny({
		'name':  NewAny(?int(none))
		'value': NewAny('hi')
	})

	assert json.decode[json.Any]('[]')! == json.Any([]json.Any{})
	assert json.decode[json.Any]('{}')! == json.Any(map[string]json.Any{})
}

fn test_sum_type_struct() {
	if _ := json.decode[Animal]('{"cat_name": "Tom"}') {
		assert false
	}
	if _ := json.decode[Animal]('{"dog_name": "Rex"}') {
		assert false
	}
	assert json.decode[Animal]('{"dog_name": "Rex", "_type": "Dog"}')! == Animal(Dog{'Rex'})

	// struct sumtype in random order
	assert json.decode[StructSumTypes]('{"_type": "Stru", "val": 1, "val2": "lala", "val3": {"a": 2, "steak": "leleu"}, "val4": 2147483000, "val5": 2147483000}')! == StructSumTypes(Stru{1, 'lala', Stru2{2, 'leleu'}, 2147483000, 2147483000})
}

fn test_sum_type_array_with_single_struct_variant() {
	assert json.decode[Elem1]('{"a":"b"}')! == Elem1(Empty1{
		a: 'b'
	})

	assert json.decode[[]Elem1]('[0, {"a":"b"}, 2]')! == [Elem1(0), Elem1(Empty1{
		a: 'b'
	}), Elem1(2)]
}

fn test_sum_type_mixed() {
	assert json.decode[Mixed]('{"key":0}')! == Mixed({
		'key': 0
	})
	assert json.decode[Mixed]('10')! == Mixed(10)
}

// to be implemented
fn test_sum_type_options() {
	assert json.decode[Maybes]('null')! == Maybes(?int(none))
	// A value goes to the option variant whose payload takes it, like in the removed
	// `json` module.
	number := json.decode[Maybes]('99')!
	assert number.type_name() == '?int'
	assert json.encode(number) == '99'
	text := json.decode[Maybes]('"hi"')!
	assert text.type_name() == '?string'
	assert json.encode(text) == '"hi"'
	if _ := json.decode[Maybes]('hi') {
		assert false
	}
	if _ := json.decode[Maybes]('true') {
		assert false
	}
}

fn test_sum_type_alias() {
	assert json.decode[SumAlias]('99')! == SumAlias(99)
	assert json.decode[SumAlias]('"hi"')! == SumAlias('hi')
	assert json.decode[SumAlias]('true')! == SumAlias(true)
	assert json.decode[SumAlias]('["hi", "bye"]')! == SumAlias(['hi', 'bye'])

	assert json.decode[AliasWrap]('{"val": 99}')! == AliasWrap{
		val: SumAlias(99)
	}
	assert json.decode[[]SumAlias]('[99, "hi", true, ["bye"]]')! == [SumAlias(99), SumAlias('hi'),
		SumAlias(true), SumAlias(['bye'])]
}

fn scanner_number_literals(text string) ![]string {
	mut scanner := json.new_scanner(text)
	mut got := []string{}
	for {
		token := scanner.next()!
		if token.is_eof() {
			break
		}
		if token.kind == .int || token.kind == .float {
			got << token.literal()
		}
	}
	return got
}

fn reader_scanner_number_literals(text string) ![]string {
	mut reader := ChunkedReader{
		data:       scanner_bytes(text)
		chunk_size: 1
	}
	mut scanner := json.new_reader_scanner(reader: reader, buffer_size: 1)
	defer {
		scanner.free()
	}
	mut got := []string{}
	for {
		token := scanner.next()!
		if token.is_eof() {
			break
		}
		if token.kind == .int || token.kind == .float {
			got << token.literal()
		}
	}
	return got
}

fn test_scanner_does_not_join_numbers_across_whitespace() {
	assert scanner_number_literals('1\n2')! == ['1', '2']
	assert scanner_number_literals('1\t2')! == ['1', '2']
	assert scanner_number_literals('1.5\n2')! == ['1.5', '2']
	assert scanner_number_literals('-3\n4')! == ['-3', '4']
	assert scanner_number_literals('1e2\n3')! == ['1e2', '3']
}

fn test_reader_scanner_does_not_join_numbers_across_whitespace() {
	assert reader_scanner_number_literals('1\n2')! == ['1', '2']
	assert reader_scanner_number_literals('1\t2')! == ['1', '2']
	assert reader_scanner_number_literals('1.5\n2')! == ['1.5', '2']
	assert reader_scanner_number_literals('1e2\n3')! == ['1e2', '3']
}

fn test_scanner_tab_is_not_a_newline() {
	mut scanner := json.new_scanner('[\t1]')
	scanner.next()!
	token := scanner.next()!
	assert token.literal() == '1'
	assert token.line == 1
	mut scanner2 := json.new_scanner('[\n\t1]')
	scanner2.next()!
	token2 := scanner2.next()!
	assert token2.literal() == '1'
	assert token2.line == 2
}

fn test_reader_scanner_tab_is_not_a_newline() {
	mut reader := ChunkedReader{
		data:       scanner_bytes('[\t1]')
		chunk_size: 1
	}
	mut scanner := json.new_reader_scanner(reader: reader, buffer_size: 1)
	defer {
		scanner.free()
	}
	scanner.next()!
	token := scanner.next()!
	assert token.literal() == '1'
	assert token.line == 1
}

fn test_scanner_counts_newlines_after_numbers() {
	for whitespace, line in {
		'\n':      2
		'\r':      2
		'\r\n':    2
		'\n \t\n': 3
		'\t':      1
	} {
		mut scanner := json.new_scanner('[1${whitespace},2]')
		scanner.next()!
		number := scanner.next()!
		assert number.literal() == '1'
		assert number.line == 1
		comma := scanner.next()!
		assert comma.kind == .comma
		assert comma.line == line
	}
}
