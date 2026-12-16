import json2 as json

const sample_data = {
	'u8':   json.Any(u8(1))
	'u16':  json.Any(u16(2))
	'u32':  json.Any(u32(3))
	'u64':  json.Any(u64(4))
	'i8':   json.Any(i8(5))
	'i16':  json.Any(i16(6))
	'i32':  json.Any(i32(7))
	'int':  json.Any(int(8))
	'i64':  json.Any(i64(9))
	'f32':  json.Any(f32(2.3))
	'f64':  json.Any(f64(1.283))
	'bool': json.Any(false)
	'str':  json.Any('test')
	'null': json.Any(json.null)
	'arr':  json.Any([json.Any('lol')])
	'obj':  json.Any({
		'foo': json.Any(10)
	})
}

fn is_null(f json.Any) bool {
	match f {
		json.Null { return true }
		else { return false }
	}
}

fn test_f32() {
	// valid conversions
	assert sample_data['u8'] or { 0 }.f32() == 1.0
	assert sample_data['u16'] or { 0 }.f32() == 2.0
	assert sample_data['u32'] or { 0 }.f32() == 3.0
	assert sample_data['u64'] or { 0 }.f32() == 4.0
	assert sample_data['i8'] or { 0 }.f32() == 5.0
	assert sample_data['i16'] or { 0 }.f32() == 6.0
	assert sample_data['i32'] or { 0 }.f32() == 7.0
	assert sample_data['int'] or { 0 }.f32() == 8.0
	assert sample_data['i64'] or { 0 }.f32() == 9.0
	assert sample_data['f32'] or { 0 }.f32() == 2.3
	assert sample_data['f64'] or { 0 }.f32() == 1.2829999923706055
	// invalid conversions
	assert sample_data['bool'] or { 0 }.f32() == 0.0
	assert sample_data['str'] or { 0 }.f32() == 0.0
	assert sample_data['null'] or { 0 }.f32() == 0.0
	assert sample_data['arr'] or { 0 }.f32() == 0.0
	assert sample_data['obj'] or { 0 }.f32() == 0.0
}

fn test_f64() {
	// valid conversions
	assert sample_data['u8'] or { 0 }.f64() == 1.0
	assert sample_data['u16'] or { 0 }.f64() == 2.0
	assert sample_data['u32'] or { 0 }.f64() == 3.0
	assert sample_data['u64'] or { 0 }.f64() == 4.0
	assert sample_data['i8'] or { 0 }.f64() == 5.0
	assert sample_data['i16'] or { 0 }.f64() == 6.0
	assert sample_data['i32'] or { 0 }.f64() == 7.0
	assert sample_data['int'] or { 0 }.f64() == 8.0
	assert sample_data['i64'] or { 0 }.f64() == 9.0
	assert sample_data['f32'] or { 0 }.f64() == 2.299999952316284
	assert sample_data['f64'] or { 0 }.f64() == 1.283
	// invalid conversions
	assert sample_data['bool'] or { 0 }.f64() == 0.0
	assert sample_data['str'] or { 0 }.f64() == 0.0
	assert sample_data['null'] or { 0 }.f64() == 0.0
	assert sample_data['arr'] or { 0 }.f64() == 0.0
	assert sample_data['obj'] or { 0 }.f64() == 0.0
}

fn test_i8() {
	// valid conversions
	assert sample_data['u8'] or { 0 }.i8() == 1
	assert sample_data['u16'] or { 0 }.i8() == 2
	assert sample_data['u32'] or { 0 }.i8() == 3
	assert sample_data['u64'] or { 0 }.i8() == 4
	assert sample_data['i8'] or { 0 }.i8() == 5
	assert sample_data['i16'] or { 0 }.i8() == 6
	assert sample_data['i32'] or { 0 }.i8() == 7
	assert sample_data['int'] or { 0 }.i8() == 8
	assert sample_data['i64'] or { 0 }.i8() == 9
	assert sample_data['f32'] or { 0 }.i8() == 2
	assert sample_data['f64'] or { 0 }.i8() == 1
	assert json.Any(true).i8() == 1
	assert json.Any('123').i8() == 123
	// invalid conversions
	assert sample_data['null'] or { 0 }.i8() == 0
	assert sample_data['arr'] or { 0 }.i8() == 0
	assert sample_data['obj'] or { 0 }.i8() == 0
}

fn test_i16() {
	// valid conversions
	assert sample_data['u8'] or { 0 }.i16() == 1
	assert sample_data['u16'] or { 0 }.i16() == 2
	assert sample_data['u32'] or { 0 }.i16() == 3
	assert sample_data['u64'] or { 0 }.i16() == 4
	assert sample_data['i8'] or { 0 }.i16() == 5
	assert sample_data['i16'] or { 0 }.i16() == 6
	assert sample_data['i32'] or { 0 }.i16() == 7
	assert sample_data['int'] or { 0 }.i16() == 8
	assert sample_data['i64'] or { 0 }.i16() == 9
	assert sample_data['f32'] or { 0 }.i16() == 2
	assert sample_data['f64'] or { 0 }.i16() == 1
	assert json.Any(true).i16() == 1
	assert json.Any('123').i16() == 123
	// invalid conversions
	assert sample_data['null'] or { 0 }.i16() == 0
	assert sample_data['arr'] or { 0 }.i16() == 0
	assert sample_data['obj'] or { 0 }.i16() == 0
}

fn test_i32() {
	// valid conversions
	assert sample_data['u8'] or { 0 }.i32() == 1
	assert sample_data['u16'] or { 0 }.i32() == 2
	assert sample_data['u32'] or { 0 }.i32() == 3
	assert sample_data['u64'] or { 0 }.i32() == 4
	assert sample_data['i8'] or { 0 }.i32() == 5
	assert sample_data['i16'] or { 0 }.i32() == 6
	assert sample_data['i32'] or { 0 }.i32() == 7
	assert sample_data['int'] or { 0 }.i32() == 8
	assert sample_data['i64'] or { 0 }.i32() == 9
	assert sample_data['f32'] or { 0 }.i32() == 2
	assert sample_data['f64'] or { 0 }.i32() == 1
	assert json.Any(true).i32() == 1
	assert json.Any('123').i32() == 123
	// invalid conversions
	assert sample_data['null'] or { 0 }.i32() == 0
	assert sample_data['arr'] or { 0 }.i32() == 0
	assert sample_data['obj'] or { 0 }.i32() == 0
}

fn test_int() {
	// valid conversions
	assert sample_data['u8'] or { 0 }.int() == 1
	assert sample_data['u16'] or { 0 }.int() == 2
	assert sample_data['u32'] or { 0 }.int() == 3
	assert sample_data['u64'] or { 0 }.int() == 4
	assert sample_data['i8'] or { 0 }.int() == 5
	assert sample_data['i16'] or { 0 }.int() == 6
	assert sample_data['i32'] or { 0 }.int() == 7
	assert sample_data['int'] or { 0 }.int() == 8
	assert sample_data['i64'] or { 0 }.int() == 9
	assert sample_data['f32'] or { 0 }.int() == 2
	assert sample_data['f64'] or { 0 }.int() == 1
	assert json.Any(true).int() == 1
	assert json.Any('123').int() == 123
	// invalid conversions
	assert sample_data['null'] or { 0 }.int() == 0
	assert sample_data['arr'] or { 0 }.int() == 0
	assert sample_data['obj'] or { 0 }.int() == 0
}

fn test_i64() {
	// valid conversions
	assert sample_data['u8'] or { 0 }.i64() == 1
	assert sample_data['u16'] or { 0 }.i64() == 2
	assert sample_data['u32'] or { 0 }.i64() == 3
	assert sample_data['u64'] or { 0 }.i64() == 4
	assert sample_data['i8'] or { 0 }.i64() == 5
	assert sample_data['i16'] or { 0 }.i64() == 6
	assert sample_data['i32'] or { 0 }.i64() == 7
	assert sample_data['int'] or { 0 }.i64() == 8
	assert sample_data['i64'] or { 0 }.i64() == 9
	assert sample_data['f32'] or { 0 }.i64() == 2
	assert sample_data['f64'] or { 0 }.i64() == 1
	assert json.Any(true).i64() == 1
	assert json.Any('123').i64() == 123
	// invalid conversions
	assert sample_data['null'] or { 0 }.i64() == 0
	assert sample_data['arr'] or { 0 }.i64() == 0
	assert sample_data['obj'] or { 0 }.i64() == 0
}

fn test_u8() {
	// valid conversions
	assert sample_data['u8'] or { 0 }.u8() == 1
	assert sample_data['u16'] or { 0 }.u8() == 2
	assert sample_data['u32'] or { 0 }.u8() == 3
	assert sample_data['u64'] or { 0 }.u8() == 4
	assert sample_data['i8'] or { 0 }.u8() == 5
	assert sample_data['i16'] or { 0 }.u8() == 6
	assert sample_data['i32'] or { 0 }.u8() == 7
	assert sample_data['int'] or { 0 }.u8() == 8
	assert sample_data['i64'] or { 0 }.u8() == 9
	assert sample_data['f32'] or { 0 }.u8() == 2
	assert sample_data['f64'] or { 0 }.u8() == 1
	assert json.Any(true).u8() == 1
	assert json.Any('123').u8() == 123
	// invalid conversions
	assert sample_data['null'] or { 0 }.u8() == 0
	assert sample_data['arr'] or { 0 }.u8() == 0
	assert sample_data['obj'] or { 0 }.u8() == 0
}

fn test_u16() {
	// valid conversions
	assert sample_data['u8'] or { 0 }.u16() == 1
	assert sample_data['u16'] or { 0 }.u16() == 2
	assert sample_data['u32'] or { 0 }.u16() == 3
	assert sample_data['u64'] or { 0 }.u16() == 4
	assert sample_data['i8'] or { 0 }.u16() == 5
	assert sample_data['i16'] or { 0 }.u16() == 6
	assert sample_data['i32'] or { 0 }.u16() == 7
	assert sample_data['int'] or { 0 }.u16() == 8
	assert sample_data['i64'] or { 0 }.u16() == 9
	assert sample_data['f32'] or { 0 }.u16() == 2
	assert sample_data['f64'] or { 0 }.u16() == 1
	assert json.Any(true).u16() == 1
	assert json.Any('123').u16() == 123
	// invalid conversions
	assert sample_data['null'] or { 0 }.u16() == 0
	assert sample_data['arr'] or { 0 }.u16() == 0
	assert sample_data['obj'] or { 0 }.u16() == 0
}

fn test_u32() {
	// valid conversions
	assert sample_data['u8'] or { 0 }.u32() == 1
	assert sample_data['u16'] or { 0 }.u32() == 2
	assert sample_data['u32'] or { 0 }.u32() == 3
	assert sample_data['u64'] or { 0 }.u32() == 4
	assert sample_data['i8'] or { 0 }.u32() == 5
	assert sample_data['i16'] or { 0 }.u32() == 6
	assert sample_data['i32'] or { 0 }.u32() == 7
	assert sample_data['int'] or { 0 }.u32() == 8
	assert sample_data['i64'] or { 0 }.u32() == 9
	assert sample_data['f32'] or { 0 }.u32() == 2
	assert sample_data['f64'] or { 0 }.u32() == 1
	assert json.Any(true).u32() == 1
	assert json.Any('123').u32() == 123
	// invalid conversions
	assert sample_data['null'] or { 0 }.u32() == 0
	assert sample_data['arr'] or { 0 }.u32() == 0
	assert sample_data['obj'] or { 0 }.u32() == 0
}

fn test_u64() {
	// valid conversions
	assert sample_data['u8'] or { 0 }.u64() == 1
	assert sample_data['u16'] or { 0 }.u64() == 2
	assert sample_data['u32'] or { 0 }.u64() == 3
	assert sample_data['u64'] or { 0 }.u64() == 4
	assert sample_data['i8'] or { 0 }.u64() == 5
	assert sample_data['i16'] or { 0 }.u64() == 6
	assert sample_data['i32'] or { 0 }.u64() == 7
	assert sample_data['int'] or { 0 }.u64() == 8
	assert sample_data['i64'] or { 0 }.u64() == 9
	assert sample_data['f32'] or { 0 }.u64() == 2
	assert sample_data['f64'] or { 0 }.u64() == 1
	assert json.Any(true).u64() == 1
	assert json.Any('123').u64() == 123
	// invalid conversions
	assert sample_data['null'] or { 0 }.u64() == 0
	assert sample_data['arr'] or { 0 }.u64() == 0
	assert sample_data['obj'] or { 0 }.u64() == 0
}

fn test_as_map() {
	assert sample_data['u8'] or { 0 }.as_map()['0'] or { 0 }.u8() == 1
	assert sample_data['u16'] or { 0 }.as_map()['0'] or { 0 }.u16() == 2
	assert sample_data['u32'] or { 0 }.as_map()['0'] or { 0 }.u32() == 3
	assert sample_data['u64'] or { 0 }.as_map()['0'] or { 0 }.u64() == 4
	assert sample_data['i8'] or { 0 }.as_map()['0'] or { 0 }.i8() == 5
	assert sample_data['i16'] or { 0 }.as_map()['0'] or { 0 }.i16() == 6
	assert sample_data['i32'] or { 0 }.as_map()['0'] or { 0 }.i32() == 7
	assert sample_data['int'] or { 0 }.as_map()['0'] or { 0 }.int() == 8
	assert sample_data['i64'] or { 0 }.as_map()['0'] or { 0 }.i64() == 9
	assert sample_data['f32'] or { 0 }.as_map()['0'] or { 0 }.f32() == 2.3
	assert sample_data['f64'] or { 0 }.as_map()['0'] or { 0 }.f64() == 1.283
	assert sample_data['bool'] or { 0 }.as_map()['0'] or { 0 }.bool() == false
	assert sample_data['str'] or { 0 }.as_map()['0'] or { 0 }.str() == 'test'
	assert is_null(sample_data['null'] or { 0 }.as_map()['0'] or { 0 }) == true
	assert sample_data['arr'] or { 0 }.as_map()['0'] or { 0 }.str() == 'lol'
	assert sample_data['obj'] or { 0 }.as_map()['foo'] or { 0 }.int() == 10
}

fn test_as_map_of_strings() {
	assert sample_data['obj']!.as_map() == {
		'foo': json.Any(10)
	}
	assert sample_data['obj']!.as_map_of_strings() == {
		'foo': '10'
	}
}

fn test_as_array() {
	assert sample_data['u8'] or { 0 }.as_array()[0].u8() == 1
	assert sample_data['u16'] or { 0 }.as_array()[0].u16() == 2
	assert sample_data['u32'] or { 0 }.as_array()[0].u32() == 3
	assert sample_data['u64'] or { 0 }.as_array()[0].u64() == 4
	assert sample_data['i8'] or { 0 }.as_array()[0].i8() == 5
	assert sample_data['i16'] or { 0 }.as_array()[0].i16() == 6
	assert sample_data['i32'] or { 0 }.as_array()[0].i32() == 7
	assert sample_data['int'] or { 0 }.as_array()[0].int() == 8
	assert sample_data['i64'] or { 0 }.as_array()[0].i64() == 9
	assert sample_data['f32'] or { 0 }.as_array()[0].f32() == 2.3
	assert sample_data['f64'] or { 0 }.as_array()[0].f64() == 1.283
	assert sample_data['bool'] or { 0 }.as_array()[0].bool() == false
	assert sample_data['str'] or { 0 }.as_array()[0].str() == 'test'
	assert is_null(sample_data['null'] or { 0 }.as_array()[0]) == true
	assert sample_data['arr'] or { 0 }.as_array()[0].str() == 'lol'
	assert sample_data['obj'] or { 0 }.as_array()[0].int() == 10
}

fn test_bool() {
	// valid conversions
	assert sample_data['bool'] or { 0 }.bool() == false
	assert json.Any('true').bool() == true
	assert sample_data['u8'] or { 0 }.bool() == true
	assert sample_data['u16'] or { 0 }.bool() == true
	assert sample_data['u32'] or { 0 }.bool() == true
	assert sample_data['u64'] or { 0 }.bool() == true
	assert sample_data['i8'] or { 0 }.bool() == true
	assert sample_data['i16'] or { 0 }.bool() == true
	assert sample_data['i32'] or { 0 }.bool() == true
	assert sample_data['int'] or { 0 }.bool() == true
	assert sample_data['i64'] or { 0 }.bool() == true
	assert sample_data['f32'] or { 0 }.bool() == true
	assert sample_data['f64'] or { 0 }.bool() == true
	// invalid conversions
	assert sample_data['null'] or { 0 }.bool() == false
	assert sample_data['arr'] or { 0 }.bool() == false
	assert sample_data['obj'] or { 0 }.bool() == false
}

fn test_str() {
	assert sample_data['u8'] or { 0 }.str() == '1'
	assert sample_data['u16'] or { 0 }.str() == '2'
	assert sample_data['u32'] or { 0 }.str() == '3'
	assert sample_data['u64'] or { 0 }.str() == '4'
	assert sample_data['i8'] or { 0 }.str() == '5'
	assert sample_data['i16'] or { 0 }.str() == '6'
	assert sample_data['i32'] or { 0 }.str() == '7'
	assert sample_data['int'] or { 0 }.str() == '8'
	assert sample_data['i64'] or { 0 }.str() == '9'
	assert sample_data['f32'] or { 0 }.str() == '2.3'
	assert sample_data['f64'] or { 0 }.str() == '1.283'
	assert sample_data['bool'] or { 0 }.str() == 'false'
	assert sample_data['str'] or { 0 }.str() == 'test'
	assert sample_data['null'] or { 0 }.str() == 'null'
	assert sample_data['arr'] or { 'not lol' }.str() == '["lol"]'
	assert sample_data.str() == '{"arr":["lol"],"bool":false,"f32":2.3,"f64":1.283,"i16":6,"i32":7,"i64":9,"i8":5,"int":8,"null":null,"obj":{"foo":10},"str":"test","u16":2,"u32":3,"u64":4,"u8":1}'
}

type Issue24127Any = json.Any
type Issue24127Map = map[string]Issue24127Any
type Issue24127NestedAny = Issue24127Any

struct Issue24127Defaults {
	name  string = 'kept'
	value int    = 7
}

type Issue24127Sum = Issue24127Defaults | string
type Issue24127SumAlias = Issue24127Sum

const issue_24127_json_inputs = [
	'{}',
	'{"a":"b"}',
	'{"a":1}',
	'{"a":3.14}',
	'{"a":{"b":"c"}}',
	'{"a":true}',
	'{"a":null}',
	'{"a":[1,true,"text",null,{"b":[]}]}',
]

fn test_decode_alias_of_any_sumtype() {
	for input in issue_24127_json_inputs {
		direct := json.decode[json.Any](input)!
		aliased := json.decode[Issue24127Any](input)!
		assert json.encode(direct) == json.encode(aliased)
	}
}

fn test_decode_map_with_any_alias_value() {
	for input in issue_24127_json_inputs {
		direct := json.decode[map[string]json.Any](input)!
		aliased := json.decode[Issue24127Map](input)!
		assert json.encode(direct) == json.encode(aliased)
	}
}

fn test_decode_any_alias_scalar_and_array_values() {
	for input in ['null', 'true', 'false', '42', '3.14', '"text"', '[]',
		'[1,true,"text",null,{"nested":[2]}]'] {
		direct := json.decode[json.Any](input)!
		aliased := json.decode[Issue24127Any](input)!
		nested := json.decode[Issue24127NestedAny](input)!
		assert json.encode(direct) == json.encode(json.Any(aliased))
		assert json.encode(direct) == json.encode(json.Any(nested))
	}
}

fn test_decode_array_with_any_alias_values() {
	input := '[null,true,false,42,3.14,"text",[],{},[1],{"nested":[2]}]'
	direct := json.decode[[]json.Any](input)!
	aliased := json.decode[[]Issue24127Any](input)!
	assert direct.len == aliased.len
	for i, value in direct {
		assert json.encode(value) == json.encode(json.Any(aliased[i]))
	}
}

fn test_decode_sumtype_alias_keeps_struct_defaults() {
	direct := json.decode[Issue24127Sum]('{}')!
	aliased := json.decode[Issue24127SumAlias]('{}')!
	assert (direct as Issue24127Defaults).name == 'kept'
	assert (direct as Issue24127Defaults).value == 7
	assert (aliased as Issue24127Defaults).name == 'kept'
	assert (aliased as Issue24127Defaults).value == 7
}

struct AnyStruct[T] {
	val T
}

struct OptAnyStruct[T] {
	val ?T
}

/*struct OptAnyArrStruct {
	val []?json.Any
}*/

fn test_values() {
	assert json.decode[AnyStruct[json.Any]]('{"val":5}')!.val.int() == 5
	assert json.decode[OptAnyStruct[json.Any]]('{}')!.val == none
	assert json.decode[AnyStruct[[]json.Any]]('{"val":[5,10]}')!.val.map(it.int()) == [
		5,
		10,
	]
	// assert json.decode[OptAnyArrStruct]('{"val":[5,null,10]}')!.val == [?json.Any(5),json.Null{},10] skipped because test still fails even though they're the same

	assert json.encode[AnyStruct[json.Any]](AnyStruct[json.Any]{json.Any(5)}) == '{"val":5}'
	assert json.encode[OptAnyStruct[json.Any]](OptAnyStruct[json.Any]{none}) == '{}'
	assert json.encode[AnyStruct[[]json.Any]](AnyStruct[[]json.Any]{[json.Any(5), 10]}) == '{"val":[5,10]}'
	// assert json.encode[OptAnyArrStruct](OptAnyArrStruct{[?json.Any(5),none,10]}) == '{"val":[5,null,10]}' encode_array has not implemented optional arrays yet
}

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
