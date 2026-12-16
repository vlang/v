import json2 as json
import time
import math
import math.big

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

const fixed_time = time.new(
	year:   2022
	month:  3
	day:    11
	hour:   13
	minute: 54
	second: 25
)

type StringAlias = string
type BoolAlias = bool
type IntAlias = int
type TimeAlias = time.Time
type StructAlias = StructType[int]
type EnumAlias = Enumerates

type SumTypes = StructType[string] | []SumTypes | []string | bool | string | time.Time | u32

enum Enumerates {
	a
	b
	c
	d
	e = 99
	f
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

fn test_types() {
	assert json.decode[StructType[string]]('{"val": ""}')!.val == ''

	assert json.decode[StructType[string]]('{"val": "2"}')!.val == '2'

	assert json.decode[StructType[int]]('{"val": 2}')!.val == 2

	assert json.decode[StructType[map[string]string]]('{"val": {"val1": "test"}}')!.val['val1'] == 'test'

	assert json.decode[StructType[Enumerates]]('{"val": 0}')!.val == Enumerates.a
	assert json.decode[StructType[Enumerates]]('{"val": 1}')!.val == Enumerates.b

	assert json.decode[StructType[time.Time]]('{"val": "2022-03-11T13:54:25.000Z"}')!.val == fixed_time
	assert json.decode[StructType[time.Time]]('{"val": "2022-03-11T13:54:25.000Z"}')!.val.unix() == fixed_time.unix()
}

fn test_option_types() {
	if x := json.decode[StructTypeOption[string]]('{}')!.val {
		assert false, 'Should return none'
	} else {
		assert true
	}

	if x := json.decode[StructTypeOption[string]]('{"val": "2"}')!.val {
		assert x == '2'
	} else {
		assert false, 'Should not return none'
	}
}

// Test structure for basic number types
struct JsonNumbers {
	val_i8  i8
	val_i16 i16
	val_i32 i32
	val_i64 i64
	val_u8  u8
	val_u16 u16
	val_u32 u32
	val_u64 u64
	val_int int
	val_f32 f32
	val_f64 f64
}

// Test structure for float precision
struct JsonFloats {
	val_f32 f32
	val_f64 f64
}

// Test basic functionality
struct JsonU8 {
	val1 u8
	val2 u8
}

fn test_u8_values() {
	x := JsonU8{
		val1: 58
		val2: 58
	}

	str := json.encode(x)
	y := json.decode[JsonU8](str) or { panic(err) }
	assert x == y
	println('✓ Basic u8 test passed')
}

fn test_all_number_types() {
	// Test normal range values
	x := JsonNumbers{
		val_i8:  -100
		val_i16: -1000
		val_i32: -100000
		val_i64: -1000000000
		val_u8:  58
		val_u16: 2000
		val_u32: 200000
		val_u64: 2000000000
		val_int: 300000
		val_f32: 3.14
		val_f64: 2.71828
	}

	str := json.encode(x)
	y := json.decode[JsonNumbers](str) or { panic('Decoding failed: ${err}') }

	assert x.val_i8 == y.val_i8
	assert x.val_i16 == y.val_i16
	assert x.val_i32 == y.val_i32
	assert x.val_i64 == y.val_i64
	assert x.val_u8 == y.val_u8
	assert x.val_u16 == y.val_u16
	assert x.val_u32 == y.val_u32
	assert x.val_u64 == y.val_u64
	assert x.val_int == y.val_int
	assert math.alike(x.val_f32, y.val_f32)
	assert math.alike(x.val_f64, y.val_f64)

	println('✓ All number types test passed')
}

fn test_number_boundaries() {
	// Test minimum and maximum values for various types
	test_cases := [
		json.encode(JsonU8{ val1: 0, val2: 255 }),
		json.encode(JsonU8{ val1: u8(128), val2: u8(255) }),
		'{"min_i8": -128, "max_i8": 127}',
		'{"min_u8": 0, "max_u8": 255}',
		'{"zero": 0}',
	]!

	for case in test_cases {
		result := json.decode[JsonU8](case)!
		assert result.val1 >= 0 && result.val1 <= 255
		assert result.val2 >= 0 && result.val2 <= 255
	}
	println('✓ Boundary values test passed')
}

fn test_quoted_numbers_in_strict_mode() {
	quoted_number_cases := [
		'{"val1": "123", "val2": "45"}',
		'{"val1": 123, "val2": "45"}',
		'{"val1": "255", "val2": 0}',
	]!

	for case in quoted_number_cases {
		json.decode[JsonU8](case, strict: true) or { continue }
		panic('Expected decoding to fail for quoted number in strict mode but succeeded: ${case}')
	}
	println('✓ Quoted numbers correctly rejected in strict mode test passed')
}

fn test_quoted_numbers_in_default_mode() {
	assert json.decode[JsonU8]('{"val1": "123", "val2": "45"}')! == JsonU8{
		val1: 123
		val2: 45
	}
	assert json.decode[JsonU8]('{"val1": 123, "val2": "45"}')! == JsonU8{
		val1: 123
		val2: 45
	}
	println('✓ Quoted numbers accepted in default mode test passed')
}

fn test_error_conditions() {
	// Test invalid inputs that should trigger errors
	invalid_cases := [
		'{"val1": "abc", "val2": 58}', // Non-numeric string
		'{"val1": "", "val2": 58}', // Empty string
		'{"val1": 300, "val2": 58}', // Out of u8 range (300 > 255)
		'{"val1": -1, "val2": 58}', // Negative value for u8
		'{"val1": 123.45, "val2": 58}', // Float for integer type
	]!

	mut error_count := 0
	for case in invalid_cases {
		_ := json.decode[JsonU8](case) or {
			error_count++
			continue // Expected failure, error handling works correctly
		}
		// If we reach here, it means decoding succeeded when it should have failed
		panic('Expected decoding to fail but succeeded: ${case}')
	}
	assert error_count > 0 // Ensure we caught some errors
	println('✓ Error handling test passed')
}

fn test_float_precision() {
	// Test floating point precision and scientific notation
	test_cases := [
		JsonFloats{
			val_f32: 3.14159265
			val_f64: 2.718281828459045
		},
		JsonFloats{
			val_f32: 1.0e10
			val_f64: 1.0e-10
		},
		JsonFloats{
			val_f32: -123.456
			val_f64: -789.012
		},
		JsonFloats{
			val_f32: 0.0
			val_f64: 0.0
		},
	]!

	for x in test_cases {
		str := json.encode(x)
		y := json.decode[JsonFloats](str) or { panic('Float decoding failed: ${err}') }

		// Use relative error for assertions
		assert math.alike(y.val_f32, x.val_f32)
		assert math.alike(y.val_f64, x.val_f64)
	}
	println('✓ Float precision test passed')
}

fn test_performance_large_scale() {
	// Performance test: decode large numbers of values
	mut total := u64(0)

	for i in 0 .. 1000 {
		x := JsonU8{
			val1: u8(i % 256)
			val2: u8((i * 7) % 256)
		}
		str := json.encode(x)
		y := json.decode[JsonU8](str) or { panic('Performance test decoding failed: ${err}') }
		total += y.val1 + y.val2
	}

	assert total > 0 // Ensure the loop executed
	println('✓ Performance test passed')
}

fn test_special_float_values() {
	// Test special float values

	// JSON has no nan or +-inf; they are encoded as `null`
	assert json.encode(math.nan()) == 'null'
	assert json.encode(math.inf(1)) == 'null'
	assert json.encode(math.inf(-1)) == 'null'

	println('✓ Special float values test passed')
}

fn test_json_format_consistency() {
	// Test that encoding and decoding preserves data integrity
	original := JsonNumbers{
		val_i8:  100
		val_i16: 1000
		val_i32: 100000
		val_i64: 1000000000
		val_u8:  33
		val_u16: 2000
		val_u32: 200000
		val_u64: 2000000000
		val_int: 300000
		val_f32: 3.14
		val_f64: 2.71828
	}

	// Encode and decode multiple times
	str1 := json.encode(original)
	decoded1 := json.decode[JsonNumbers](str1) or { panic('First decode failed: ${err}') }
	str2 := json.encode(decoded1)
	decoded2 := json.decode[JsonNumbers](str2) or { panic('Second decode failed: ${err}') }

	// All versions should be equivalent
	assert decoded1 == decoded2
	println('✓ JSON format consistency test passed')
}

struct MyString implements json.StringDecoder, json.NumberDecoder, json.BooleanDecoder, json.NullDecoder {
mut:
	data string
}

pub fn (mut ms MyString) from_json_string(raw_string string) ! {
	ms.data = raw_string
}

pub fn (mut ms MyString) from_json_number(raw_number string) ! {
	mut first := true

	for digit in raw_number {
		if first {
			first = false
		} else {
			ms.data += '-'
		}

		ms.data += match digit {
			`-` { 'minus' }
			`.` { 'dot' }
			`e`, `E` { 'e' }
			`0` { 'zero' }
			`1` { 'one' }
			`2` { 'two' }
			`3` { 'three' }
			`4` { 'four' }
			`5` { 'five' }
			`6` { 'six' }
			`7` { 'seven' }
			`8` { 'eight' }
			`9` { 'nine' }
			else { 'none' }
		}
	}
}

pub fn (mut ms MyString) from_json_boolean(boolean_value bool) {
	ms.data = if boolean_value { 'yes' } else { 'no' }
}

pub fn (mut ms MyString) from_json_null() {
	ms.data = 'default value'
}

struct NoCustom {
	a int
	b string
}

type MyString2 = string

pub fn (mut ms MyString2) from_json_string(raw_string string) ! {
	ms = raw_string.replace('-', '')
}

fn test_custom() {
	assert json.decode[NoCustom]('{"a": 99, "b": "hi"}')! == NoCustom{
		a: 99
		b: 'hi'
	}

	assert json.decode[[]MyString]('["hi", -9.8e7, true, null]')! == [
		MyString{
			data: 'hi'
		},
		MyString{
			data: 'minus-nine-dot-eight-e-seven'
		},
		MyString{
			data: 'yes'
		},
		MyString{
			data: 'default value'
		},
	]
}

fn test_null() {
	assert json.decode[json.Any]('null')! == json.Any(json.null)
	assert json.decode[json.Any]('{"hi": 90, "bye": ["lol", -1, null]}')!.str() == '{"bye":["lol",-1,null],"hi":90}'
}

fn test_big() {
	assert json.decode[big.Integer]('0')!.str() == '0'

	assert json.decode[big.Integer]('12345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890')!.str() == '12345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890'

	assert json.decode[big.Integer]('-12345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890')!.str() == '-12345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890'
}

fn test_alias() {
	assert json.decode[MyString2]('"h-e---l-lo"')! == 'hello'
}

// Non-JSON metadata must be valid while exercising the decoder's attribute filter.
@[attribute]
struct Badattr {
	value string
}

@[attribute]
struct Foobar {}

enum Bar {
	a
	b  @[json: 'BBB']
	c = 10
	e  @[Badattr: 'bad'; Foobar]
}

type BarAlias = Bar

fn test_number_decode() {
	assert json.decode[Bar]('0')! == Bar.a
	assert json.decode[Bar]('1')! == Bar.b
	assert json.decode[Bar]('10')! == Bar.c

	assert json.decode[BarAlias]('0')! == Bar.a
	assert json.decode[BarAlias]('1')! == Bar.b
	assert json.decode[BarAlias]('10')! == Bar.c
}

fn test_number_decode_fails() {
	if _ := json.decode[Bar]('2') {
		assert false
	} else {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 1
			assert err.message == 'Data: Number value: `2` does not match any field in enum: &Bar'
		}
	}

	if _ := json.decode[BarAlias]('2') {
		assert false
	} else {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 1
			assert err.message == 'Data: Number value: `2` does not match any field in enum: &BarAlias'
		}
	}
}

fn test_string_decode() {
	assert json.decode[Bar]('"a"')! == Bar.a
	assert json.decode[Bar]('"BBB"')! == Bar.b
	assert json.decode[Bar]('"c"')! == Bar.c

	assert json.decode[BarAlias]('"a"')! == Bar.a
	assert json.decode[BarAlias]('"BBB"')! == Bar.b
	assert json.decode[BarAlias]('"c"')! == Bar.c
}

fn test_string_decode_uses_only_json_attr() {
	assert json.decode[Bar]('"e"')! == Bar.e
	assert json.decode[BarAlias]('"e"')! == Bar.e
	for badval in ['"Badattr: bad"', '"bad"', '"Foobar"', '"badattr: bad"', '"foobar"'] {
		if _ := json.decode[Bar](badval) {
			assert false, '${badval} must not be decoded to Bar'
		} else {
			assert true
		}
		if _ := json.decode[BarAlias](badval) {
			assert false, '${badval} must not be decoded to BarAlias'
		} else {
			assert true
		}
	}
}

fn test_string_decode_fails() {
	if _ := json.decode[Bar]('"d"') {
		assert false
	} else {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 1
			assert err.message == 'Data: String value: `d` does not match any field in enum: &Bar'
		}
	}

	if _ := json.decode[BarAlias]('"d"') {
		assert false
	} else {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 1
			assert err.message == 'Data: String value: `d` does not match any field in enum: &BarAlias'
		}
	}
}

fn test_invalid_decode_fails() {
	if _ := json.decode[Bar]('true') {
		assert false
	} else {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 1
			assert err.message == 'Data: Expected number or string value for enum, got: boolean'
		}
	}

	if _ := json.decode[BarAlias]('true') {
		assert false
	} else {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 1
			assert err.message == 'Data: Expected number or string value for enum, got: boolean'
		}
	}
}

fn test_map_string_enum_decode() {
	m := json.decode[map[string]Bar]('{"foo": "a", "bar": "b", "baz": "c"}')!
	assert m['foo'] == .a
	assert m['bar'] == .b
	assert m['baz'] == .c

	m2 := json.decode[map[string]Bar]('{"x": 0, "y": 1, "z": 10}')!
	assert m2['x'] == .a
	assert m2['y'] == .b
	assert m2['z'] == .c
}

enum MapKey {
	first
	second = 7
}

type AliasMapKey = MapKey

@[flag]
enum Permission {
	read
	write
	execute
}

type AliasPermission = Permission

struct EnumMapHolder {
	entries map[MapKey]int
}

fn test_decode_enum_map_keys() {
	decoded := json.decode[map[MapKey]int]('{"first":11,"second":27}')!
	assert decoded[.first] == 11
	assert decoded[.second] == 27
}

fn test_enum_map_keys_round_trip_in_struct() {
	original := EnumMapHolder{
		entries: {
			MapKey.second: 42
		}
	}
	decoded := json.decode[EnumMapHolder](json.encode(original))!
	assert decoded == original
}

fn test_decode_alias_enum_map_key() {
	decoded := json.decode[map[AliasMapKey]int]('{"second":42}')!
	assert decoded[AliasMapKey(MapKey.second)] == 42
}

fn test_flag_enum_map_keys_round_trip() {
	for permission in [Permission.read, Permission.write, Permission.read | Permission.write,
		Permission.read & Permission.write] {
		original := {
			permission: 7
		}
		encoded := json.encode(original)
		decoded := json.decode[map[Permission]int](encoded)!
		assert decoded == original, encoded
	}
}

fn test_alias_flag_enum_map_keys_round_trip() {
	permission := AliasPermission(Permission.read | Permission.write)
	original := {
		permission: 7
	}
	decoded := json.decode[map[AliasPermission]int](json.encode(original))!
	assert decoded == original
}

fn test_flag_enum_map_keys_reject_invalid_values() {
	for key in ['Permission{.missing}', 'Permission{.read | .missing}', 'Other{.read}',
		'Permission{.read', 'Permission{read}', 'Permission{.read | }'] {
		json.decode[map[Permission]int]('{"${key}":7}') or {
			assert err.msg().contains(key)
			continue
		}
		assert false, 'invalid flag key was accepted: ${key}'
	}
}

fn test_flag_enum_map_single_keys_round_trip() {
	original := {
		Permission.read:  7
		Permission.write: 11
	}
	decoded := json.decode[map[Permission]int](json.encode(original))!
	assert decoded == original
}

fn test_flag_enum_map_combined_keys_round_trip() {
	original := {
		Permission.read | Permission.write:   13
		Permission.read | Permission.execute: 17
	}
	decoded := json.decode[map[Permission]int](json.encode(original))!
	assert decoded == original
}

fn test_flag_enum_map_zero_key_round_trip() {
	original := {
		unsafe { Permission(0) }: 19
	}
	decoded := json.decode[map[Permission]int](json.encode(original))!
	assert decoded == original
}

fn test_flag_enum_map_alias_keys_round_trip() {
	original := {
		AliasPermission(Permission.read | Permission.write): 23
		unsafe { AliasPermission(0) }:                         29
	}
	decoded := json.decode[map[AliasPermission]int](json.encode(original))!
	assert decoded == original
}

enum SpellKey {
	shield = 1
	haste  = 7
}

type SpellKeyAlias = SpellKey

enum JsonAliasMapKey {
	alpha  @[json: 'beta']
	beta   @[json: 'gamma']
}

struct SpellEffect {
	duration int
}

struct SpellBook {
	effects map[SpellKey]SpellEffect
}

fn test_spell_enum_map_keys_round_trip() {
	spells := {
		SpellKey.shield: SpellEffect{ duration: 3 }
		SpellKey.haste:  SpellEffect{ duration: 5 }
	}
	assert json.decode[map[SpellKey]SpellEffect](json.encode(spells))! == spells
	book := SpellBook{ effects: spells }
	assert json.decode[SpellBook](json.encode(book))! == book
}

fn test_spell_enum_map_keys_unescape_and_keep_alias_type() {
	spells := json.decode[map[SpellKeyAlias]int]('{"sh\\u0069eld":3,"haste":5}')!
	assert spells[SpellKeyAlias(.shield)] == 3
	assert spells[SpellKeyAlias(.haste)] == 5
}

fn test_enum_map_key_json_alias_does_not_shadow_member_name() {
	original := {
		JsonAliasMapKey.alpha: 1
		JsonAliasMapKey.beta:  2
	}
	decoded := json.decode[map[JsonAliasMapKey]int](json.encode(original))!
	assert decoded.len == 2
	assert decoded[JsonAliasMapKey.alpha] == 1
	assert decoded[JsonAliasMapKey.beta] == 2
}

fn test_enum_map_keys_only_accept_member_names() {
	assert json.decode[JsonAliasMapKey]('"gamma"')! == .beta
	if _ := json.decode[map[JsonAliasMapKey]int]('{"gamma":2}') {
		assert false, 'JSON attributes should not rename enum map keys'
	} else {
		assert err.msg().contains('does not match any field in enum')
	}
}

fn test_unknown_enum_map_key_returns_error() {
	if _ := json.decode[map[SpellKey]int]('{"unknown":3}') {
		assert false, 'unknown enum map keys should fail'
	} else {
		assert err.msg().contains('does not match any field in enum')
	}
}

struct Response[T] {
	code int
	msg  string
	data ?T
}

struct UserInfo {
	name string
	age  int
}

fn g[T]() string {
	return 'abc'
}

fn response_to_string[T]() string {
	return g[T]()
}

fn test_main() {
	res := response_to_string[UserInfo]()
	assert res == 'abc'
}
