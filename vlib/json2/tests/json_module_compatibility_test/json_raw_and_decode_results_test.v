// vtest vflags: -w
import json2

struct TestOptionalRawString {
	id   int
	data ?string @[raw]
}

struct TestRawStringifiedObject {
	metadata string @[raw]
}

fn test_raw_opt() {
	test := TestOptionalRawString{
		id:   1
		data: r'"t\ne\ns\nt"'
	}
	encoded := json2.encode(test, escape_unicode: true)
	assert encoded == r'{"id":1,"data":"t\ne\ns\nt"}'
	assert json2.decode[TestOptionalRawString](encoded)!.data? == r'"t\ne\ns\nt"'
}

fn test_raw_none() {
	test := TestOptionalRawString{
		id:   1
		data: none
	}
	encoded := json2.encode(test, escape_unicode: true)
	r := json2.decode[TestOptionalRawString](encoded)!.data
	assert r == none
}

fn test_raw_empty_string() {
	test := TestOptionalRawString{
		id:   1
		data: ''
	}
	encoded := json2.encode(test, escape_unicode: true)
	r := json2.decode[TestOptionalRawString](encoded)!.data or { 'z' }
	assert r == '""'
}

fn test_stringified_object_returns_error_for_raw_field() {
	stringified_json :=
		json2.encode('{"metadata":{"topLevelProperty":{"nestedProperty1":"Value 1"}}}',
			escape_unicode: true
		)
	json2.decode[TestRawStringifiedObject](stringified_json) or {
		assert err.msg().contains('Invalid json: Data: Expected object, but got string')
		return
	}
	assert false
}

pub struct Dto {
pub:
	key      string  @[raw]
	key2     string  @[raw]
	data     ?string @[raw]
	optional ?string @[raw]
}

fn test_main() {
	raw_json := '{
        "key": [1, 2, "test"],
        "key2": { "test": 1 },
        "data": { "test": 1 },
        "optional": "test"
    }'

	dto := json2.decode[Dto](raw_json)!

	println(dto)
	// json2 keeps the raw JSON text as written.
	assert dto.data? == '{ "test": 1 }'
}

fn test_none() {
	raw_json := '{
        "key": [1, 2, "test"],
        "optional": "test"
    }'

	dto := json2.decode[Dto](raw_json)!

	println(dto)
	assert dto.data == none
	assert dto.optional? == '"test"'
}

fn test_null() {
	raw_json := '{
        "key": [1, 2, "test"],
       \t"key2": null,
        "data": null,
        "optional": "test"
    }'

	dto := json2.decode[Dto](raw_json)!

	println(dto)
	assert dto.key2 == 'null'
	assert dto.data? == 'null'
}

fn test_not_set() {
	raw_json := '{
    }'

	dto := json2.decode[Dto](raw_json)!

	println(dto)
	assert dto.data == none
	assert dto.optional == none
}

struct DecodePropagationPerson {
	name string
	age  int
}

fn decode_propagation_person(s string) !DecodePropagationPerson {
	p := json2.decode[DecodePropagationPerson](s)!
	return p
}

fn test_json_decode_result_propagation_in_test_fn() {
	p := json2.decode[DecodePropagationPerson]('{"name":"a","age":3}')!
	assert p.name == 'a'
	assert p.age == 3
	people := json2.decode[[]DecodePropagationPerson]('[{"name":"b"},{"name":"c"}]')!
	assert people.map(it.name) == ['b', 'c']
}

fn test_json_decode_result_propagation_in_result_fn() {
	p := decode_propagation_person('{"name":"d","age":4}')!
	assert p.name == 'd'
	assert p.age == 4
	if _ := decode_propagation_person('{') {
		assert false
	} else {
		assert err.msg().len > 0
	}
}

fn test_json_decode_result_or_block() {
	p := json2.decode[DecodePropagationPerson]('{"name":"e"}') or {
		DecodePropagationPerson{
			name: 'fallback'
		}
	}
	assert p.name == 'e'
	q := json2.decode[DecodePropagationPerson]('not json') or {
		DecodePropagationPerson{
			name: 'fallback'
		}
	}
	assert q.name == 'fallback'
}
