import json2

struct PlainStructEncoding {
	name     string @[json: 'display"name']
	optional ?int
	zero     int    @[omitempty]
	hidden   string @[skip]
	ignored  string @[json: '-']
	forced   ?bool  @[required]
}

struct PlainStructEnvelope[T] {
	value T
}

struct PlainStructSibling {
	name string @[json: 'other_name']
}

fn test_plain_struct_encoding_keeps_metadata_and_nested_wrappers() {
	value := PlainStructEncoding{
		name:    'quoted'
		hidden:  'must not appear'
		ignored: 'must not appear either'
		forced:  none
	}
	expected := '{"display\\"name":"quoted","forced":null}'
	assert json2.encode(value) == expected
	assert json2.encode(PlainStructEnvelope[PlainStructEncoding]{ value: value }) == '{"value":${expected}}'
	assert json2.encode(PlainStructEnvelope[PlainStructSibling]{ value: PlainStructSibling{ name: 'sibling' } }) == '{"value":{"other_name":"sibling"}}'
	mut appended := 'prefix:'.bytes()
	json2.encode_append(value, mut appended)
	assert appended.bytestr() == 'prefix:${expected}'
	pretty := json2.encode(value, prettify: true)
	assert pretty == '{\n    "display\\"name": "quoted",\n    "forced": null\n}'
}

struct BuiltinNamedFields {
	i64    i64
	u64    u64
	f32    f32
	f64    f64
	int    int
	i8     i8
	u8     u8
	i16    i16
	bool   bool
	string string
	rest   []string
}

struct SingleBuiltinNamedField {
	i64 i64 @[json: 'number']
}

struct EmbeddedBuiltinNamedFields {
	BuiltinNamedFields
	extra string
}

fn test_encode_fields_named_after_builtin_types() {
	value := BuiltinNamedFields{
		i64:    1
		u64:    2
		f32:    3
		f64:    4
		int:    5
		i8:     6
		u8:     7
		i16:    8
		bool:   true
		string: 'text'
		rest:   ['a']
	}
	expected := '{"i64":1,"u64":2,"f32":3,"f64":4,"int":5,"i8":6,"u8":7,"i16":8,"bool":true,"string":"text","rest":["a"]}'
	assert json2.encode(value) == expected
	assert json2.encode(SingleBuiltinNamedField{ i64: 9 }) == '{"number":9}'
	assert json2.encode(EmbeddedBuiltinNamedFields{
		BuiltinNamedFields: value
		extra:              'z'
	}) == expected[..expected.len - 1] + ',"extra":"z"}'
	$for field in BuiltinNamedFields.fields {
		assert !field.is_embed
	}
}
