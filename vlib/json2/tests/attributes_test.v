import json2 as json

struct StruWithJsonAttribute {
	a     int
	name2 string @[json: 'name']
	b     int
}

struct StruWithSkipAttribute {
	a    int
	name ?string @[skip]
	b    int
}

struct StruWithJsonSkipAttribute {
	a    int
	name ?string @[json: '-']
	b    int
}

struct StruWithSkippedSharedFields {
	name      string
	data      shared string @[skip]
	json_data shared string @[json: '-']
}

struct StruWithOmitemptyAttribute {
	a    int
	name ?string @[omitempty]
	b    int
}

struct StruWithRawAttribute {
	a      int
	name   string @[raw]
	object string @[raw]
	b      int
}

struct StruWithOptionalRawAttribute {
	data ?string @[raw]
}

struct StruWithRequiredAttribute {
	a                 int
	name              string  @[required]
	skip_and_required ?string @[required; skip]
	b                 int
}

struct Foo {
	a int @[required]
}

struct JsonNullAttrBar {
	name ?string @[json_null]
}

struct JsonNullAttrFoo {
	name   ?string @[json_null]
	age    ?int    @[json_null]
	text   ?string
	other  ?JsonNullAttrBar
	other2 ?JsonNullAttrBar @[json_null]
}

fn test_last_field_requiered() {
	assert json.decode[Foo]('{"a":0}')! == Foo{
		a: 0
	}
}

fn test_json_null_attribute() {
	assert json.encode(JsonNullAttrFoo{}) == '{"name":null,"age":null,"other2":null}'
	assert json.encode(JsonNullAttrFoo{ name: '' }) == '{"name":"","age":null,"other2":null}'
	assert json.encode(JsonNullAttrFoo{ age: 10 }) == '{"name":null,"age":10,"other2":null}'
	assert json.encode(JsonNullAttrFoo{
		age:    10
		other2: JsonNullAttrBar{
			name: none
		}
	}) == '{"name":null,"age":10,"other2":{"name":null}}'
	assert json.decode[JsonNullAttrFoo](json.encode(JsonNullAttrFoo{}))! == JsonNullAttrFoo{}
}

fn test_skip_and_rename_attributes() {
	assert json.decode[StruWithJsonAttribute]('{"name": "hola1", "a": 2, "b": 3}')! == StruWithJsonAttribute{
		a:     2
		name2: 'hola1'
		b:     3
	}, '`json` attribute not working'

	assert json.decode[StruWithSkipAttribute]('{"name": "hola2", "a": 2, "b": 3}')! == StruWithSkipAttribute{
		a:    2
		name: none
		b:    3
	}, '`skip` attribute not working'

	assert json.decode[StruWithJsonSkipAttribute]('{"name": "hola3", "a": 2, "b": 3}')! == StruWithJsonSkipAttribute{
		a:    2
		name: none
		b:    3
	}, " `json: '-'` skip attribute not working"

	// `omitempty` only affects encoding, so an explicit empty value is still decoded.
	assert json.decode[StruWithOmitemptyAttribute]('{"name": "", "a": 2, "b": 3}')! == StruWithOmitemptyAttribute{
		a:    2
		name: ''
		b:    3
	}, '`omitempty` attribute not working'

	assert json.decode[StruWithOmitemptyAttribute]('{"a": 2, "b": 3}')! == StruWithOmitemptyAttribute{
		a:    2
		name: none
		b:    3
	}, '`omitempty` attribute not working'

	assert json.decode[StruWithOmitemptyAttribute]('{"name": "hola", "a": 2, "b": 3}')! == StruWithOmitemptyAttribute{
		a:    2
		name: 'hola'
		b:    3
	}, '`omitempty` attribute not working'
}

fn test_decode_skipped_shared_fields() {
	value := StruWithSkippedSharedFields{
		name:      'foo'
		data:      'bar'
		json_data: 'baz'
	}
	assert json.encode(value) == '{"name":"foo"}'
	decoded := json.decode[StruWithSkippedSharedFields]('{"name":"foo","data":"ignored","json_data":"ignored"}')!
	assert decoded.name == value.name
}

fn test_raw_attribute() {
	assert json.decode[StruWithRawAttribute]('{"name": "hola", "a": 2, "object": {"c": 4, "d": 5}, "b": 3}')! == StruWithRawAttribute{
		a:      2
		name:   '"hola"'
		object: '{"c": 4, "d": 5}'
		b:      3
	}, '`raw` attribute not working'
}

fn test_raw_attribute_encodes_verbatim() {
	value := StruWithRawAttribute{
		a:      2
		name:   '"hola"'
		object: '{"c": 4, "d": 5}'
		b:      3
	}
	encoded := json.encode(value)
	assert encoded == '{"a":2,"name":"hola","object":{"c": 4, "d": 5},"b":3}'
	assert json.decode[StruWithRawAttribute](encoded)! == value
}

fn test_optional_raw_attribute_encodes_verbatim() {
	value := StruWithOptionalRawAttribute{
		data: '{"test": 1}'
	}
	encoded := json.encode(value)
	assert encoded == '{"data":{"test": 1}}'
	assert json.decode[StruWithOptionalRawAttribute](encoded)! == value
	assert json.encode(StruWithOptionalRawAttribute{}) == '{}'
	// An empty raw field holds no JSON text; it is written as an empty JSON string.
	assert json.encode(StruWithOptionalRawAttribute{
		data: ''
	}) == '{"data":""}'
}

fn test_optional_raw_attribute_preserves_source_bytes() {
	raw_json := '{
        "data": { "test": 1 }
    }'
	dto := json.decode[StruWithOptionalRawAttribute](raw_json)!
	assert dto.data? == '{ "test": 1 }'
}

fn test_required_attribute() {
	assert json.decode[StruWithRequiredAttribute]('{"name": "hola", "a": 2, "skip_and_required": "hola", "b": 3}')! == StruWithRequiredAttribute{
		a:                 2
		name:              'hola'
		skip_and_required: none
		b:                 3
	}, '`required` attribute not working'

	mut has_error := false

	json.decode[StruWithRequiredAttribute]('{"name": "hola", "a": 2, "b": 3}') or {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 31
			assert err.message == 'Data: missing required field `skip_and_required`'
		}
		has_error = true
	}

	assert has_error, '`required` attribute not working. It should have failed'
	has_error = false
}

fn test_required_skipped_attribute_with_escaped_key() {
	assert json.decode[StruWithRequiredAttribute](r'{"name":"hola","a":2,"\u0073kip_and_required":"hola","b":3}')! == StruWithRequiredAttribute{
		a:                 2
		name:              'hola'
		skip_and_required: none
		b:                 3
	}
}
