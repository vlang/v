// vtest vflags: -w
module main

import json2

struct TestTwin {
	id     int
	seed   string
	pubkey string
}

struct TestTwins {
mut:
	twins []TestTwin @[required]
}

fn test_json_decode_fails_to_decode_unrecognised_array_of_dicts() {
	data := '[{"twins":[{"id":123,"seed":"abcde","pubkey":"xyzasd"},{"id":456,"seed":"dfgdfgdfgd","pubkey":"skjldskljh45sdf"}]}]'
	json2.decode[TestTwins](data) or {
		assert err.msg().contains('Expected object, but got array')
		return
	}
	assert false
}

fn test_json_decode_works_with_a_dict_of_arrays() {
	data := '{"twins":[{"id":123,"seed":"abcde","pubkey":"xyzasd"},{"id":456,"seed":"dfgdfgdfgd","pubkey":"skjldskljh45sdf"}]}'
	res := json2.decode[TestTwins](data) or {
		assert false
		return
	}
	assert res.twins[0].id == 123
	assert res.twins[0].seed == 'abcde'
	assert res.twins[0].pubkey == 'xyzasd'
	assert res.twins[1].id == 456
	assert res.twins[1].seed == 'dfgdfgdfgd'
	assert res.twins[1].pubkey == 'skjldskljh45sdf'
}

struct Mount {
	size u64
}

fn test_decode_u64() {
	data := '{"size": 10737418240}'
	m := json2.decode[Mount](data)!
	assert m.size == 10737418240
	// println(m)
}

fn test_decode_large_u64_from_decimal_json() {
	cases := [
		u64(9007199254740991),
		u64(9007199254740992),
		u64(9007199254740993),
		u64(9223372036854775807),
		u64(9223372036854775808),
		u64(9223372036854775809),
		u64(18446744073709551614),
		u64(18446744073709551615),
	]
	for want in cases {
		got := json2.decode[[]u64]('[${want}]')!
		assert got.len == 1
		assert got[0] == want
	}
}

fn test_encode_decode_large_u64_roundtrip() {
	cases := [
		u64(9007199254740991),
		u64(9007199254740992),
		u64(9007199254740993),
		u64(9223372036854775807),
		u64(9223372036854775808),
		u64(9223372036854775809),
		u64(18446744073709551614),
		u64(18446744073709551615),
	]
	for want in cases {
		encoded := json2.encode([want], escape_unicode: true)
		assert encoded == '[${want}]'
		got := json2.decode[[]u64](encoded)!
		assert got.len == 1
		assert got[0] == want
	}
}

//

pub struct Comment {
pub mut:
	id      string
	comment string
}

pub struct Task {
mut:
	description    string
	id             int
	total_comments int
	file_name      string    @[skip]
	comments       []Comment @[skip]
	skip_field     string    @[json: '-']
}

fn test_skip_fields_should_be_initialised_by_json_decode() {
	data := '{"total_comments": 55, "id": 123}'
	mut task := json2.decode[Task](data)!
	assert task.id == 123
	assert task.total_comments == 55
	assert task.comments == []
}

fn test_skip_should_be_ignored() {
	data := '{"total_comments": 55, "id": 123, "skip_field": "foo"}'
	mut task := json2.decode[Task](data)!
	assert task.id == 123
	assert task.total_comments == 55
	assert task.comments == []
	assert task.skip_field == ''
}

//

struct DbConfig {
	host   string
	dbname string
	user   string
}

fn test_decode_error_message_should_have_enough_context_empty() {
	json2.decode[DbConfig]('') or {
		assert err.msg().contains('1:1: Invalid json: empty string')
		return
	}
	assert false
}

fn test_decode_error_message_should_have_enough_context_just_brace() {
	json2.decode[DbConfig]('{') or {
		assert err.msg().contains('1:1: Invalid json: Syntax: EOF: expected object end')
		return
	}
	assert false
}

fn test_decode_error_message_should_have_enough_context_trailing_comma_at_end() {
	txt := '{
    "host": "localhost",
    "dbname": "alex",
    "user": "alex",
}'
	json2.decode[DbConfig](txt) or {
		assert err.msg().contains('5:1: Invalid json: Syntax: Cannot use `,`, before `}`')
		return
	}
	assert false
}

fn test_decode_error_message_should_have_enough_context_in_the_middle() {
	txt := '{"host": "localhost", "dbname": "alex" "user": "alex", "port": "1234"}'
	json2.decode[DbConfig](txt) or {
		assert err.msg().contains('1:40: Invalid json: Syntax: invalid value. Unexpected character after string end')
		assert err.msg().contains('{"host": "localhost", "dbname": "alex" ')
		return
	}
	assert false
}

struct Test {
	a string
}

fn test_decode_array_of_pointers() {
	x := json2.decode[[]&Test]('[{"a":"a"}]')!
	assert x[0].a == 'a'
}

struct MyStruct {
	name   string // should fail
	age    ?int
	active bool
}

struct TestStructOne {
	property_one string @[json: 'propertyOne']
	property_two string @[json: 'propertyTwo']
}

fn test_decode_primitive_field_types() {
	mut errors := 0
	json2.decode[MyStruct]('{ "name": 1}') or {
		errors++
		assert err.msg().contains('1:11: Invalid json: Data: Expected string, but got number')
	}
	json2.decode[MyStruct]('{ "name": "John Doe", "age": ""}') or {
		errors++
		assert err.msg().contains('empty string')
	}
	json2.decode[MyStruct]('{ "name": "John Doe", "age": 1, "active": ""}') or {
		errors++
		assert err.msg().contains('1:43: Invalid json: Data: Expected boolean, but got string')
	}
	res := json2.decode[MyStruct]('{ "name": "John Doe", "age": "1"}') or { panic(err) }
	assert errors == 3
	assert res.name == 'John Doe'
}

fn test_decode_object_into_string_field() {
	payload := '{"propertyOne":"property_two should stay a regular string {}","propertyTwo":{}}'
	res := json2.decode[TestStructOne](payload) or { panic(err) }
	assert res.property_one == 'property_two should stay a regular string {}'
	assert res.property_two == '{}'
}

fn test_decode_anonymous_struct() {
	json_text := '{ "a": "b" }'
	b := json2.decode[struct {
		a string
	}](json_text)!.a
	assert dump(b) == 'b'
}

pub struct Response {
pub:
	results []Result = []Result{len: 0} @[json: list]
	tags    []string = []string{len: 0} @[json: tags]
	kind    string                      @[json: result_type]
}

pub struct Result {
pub:
	id            int      @[json: defid]
	author        string   @[json: author]
	definition    string   @[json: definition]
	link          string   @[json: permalink]
	thumbs_down   int      @[json: thumbs_down]
	thumbs_up     int      @[json: thumbs_up]
	word          string   @[json: word]
	date          string   @[json: written_on]
	audio_samples []string @[json: sound_urls]
	example       string   @[json: example]
}

// define decodes a response that omits fields with default values.
pub fn define(word string) !&Response {
	resp := '{"list":[{"defid":3439287}]}'
	response := json2.decode[Response](resp) or { return err }
	return &response
}

fn test_decode_struct_with_defaults() {
	response := define('')!
	assert response.results.len > 0
	assert response.results[0].id == 3439287
}
