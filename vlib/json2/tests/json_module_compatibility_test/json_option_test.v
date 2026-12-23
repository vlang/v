// vtest vflags: -w
import json2

pub struct MyStruct {
pub mut:
	valuea int
}

pub struct MyStruct2 {
pub mut:
	valuea int
	valueb ?MyStruct
}

struct Node {
	location NodeLocation @[json: 'loc']
}

struct NodeLocation {
	source_file ?SourceFile @[json: 'includedFrom']
}

struct SourceFile {
	path string @[json: 'file']
}

fn test_encode_decode() {
	assert json2.encode(MyStruct2{ valuea: 1 }, escape_unicode: true) == '{"valuea":1}'

	assert json2.decode[MyStruct2]('{"valuea": 1}')! == MyStruct2{
		valuea: 1
		valueb: none
	}
}

fn test_encode_decode2() {
	assert json2.encode(MyStruct2{ valuea: 1, valueb: none }, escape_unicode: true) == '{"valuea":1}'

	assert json2.decode[MyStruct2]('{"valuea": 1}')! == MyStruct2{
		valuea: 1
		valueb: none
	}
}

fn test_encode_decode3() {
	assert json2.encode(MyStruct2{
		valuea: 1
		valueb: MyStruct{
			valuea: 123
		}
	}, escape_unicode: true) == '{"valuea":1,"valueb":{"valuea":123}}'

	assert json2.decode[MyStruct2]('{"valuea": 1}')! == MyStruct2{
		valuea: 1
		valueb: none
	}
}

fn test_main() {
	node := json2.decode[Node]('{"loc": { "includedFrom": { "file": "/bin/foo" } } }')!

	source_file := node.location.source_file or {
		SourceFile{
			path: '-'
		}
	}

	assert source_file.path == '/bin/foo'
}

struct Empty {}

struct SomeStruct {
	random_field_a ?string
	random_field_b ?string
	empty_field    ?Empty
}

type Alias = SomeStruct

fn test_json_decode_option_alias() {
	data := json2.decode[Alias]('{"empty_field":{}}')!
	assert data.str() == 'Alias(SomeStruct{
    random_field_a: Option(none)
    random_field_b: Option(none)
    empty_field: Option(Empty{})
})'
}

enum Lang {
	en = 1
}

struct Request {
	lang ?Lang // ?string, ?int are ok
}

fn test_json_decode_option_enum() {
	assert dump(json2.decode[Request]('{}')!) == Request{
		lang: ?Lang(none)
	}
	assert dump(json2.decode[Request]('{"lang": "en"}')!) == Request{
		lang: .en
	}
}

type Any = string | f32 | bool | ?int

fn test_json_decode_sumtype_option() {
	x := json2.decode[[]Any]('["hi", -9.8e7, true, null]')!
	assert dump(x) == [Any('hi'), Any(f32(-9.8e+7)), Any(true), Any(?int(none))]
}

struct Foo {
	name string
	num  ?int
}

fn test_json_encode_struct_with_option_field() {
	f1 := Foo{
		name: 'hello'
	}
	ret1 := json2.encode(f1, escape_unicode: true)
	println(ret1)
	assert ret1 == '{"name":"hello"}'

	ret2 := json2.encode(f1)
	println(ret2)
	assert ret2 == '{"name":"hello"}'

	f2 := Foo{'hello', 22}
	ret3 := json2.encode(f2, escape_unicode: true)
	println(ret3)
	assert ret3 == '{"name":"hello","num":22}'

	ret4 := json2.encode(f2)
	println(ret4)
	assert ret4 == '{"name":"hello","num":22}'
}

struct Test {
	optional_alias  ?MyAlias  // primitive
	optional_struct ?MyAlias2 // complex
}

struct Complex {
	a int = 3
}

type MyAlias = int
type MyAlias2 = Complex

fn test_empty() {
	test := Test{}
	encoded := json2.encode(test, escape_unicode: true)
	assert dump(encoded) == '{}'
	assert json2.decode[Test]('{}')! == test
}

fn test_value() {
	test := Test{
		optional_alias: 1
	}
	encoded := json2.encode(test, escape_unicode: true)
	assert dump(encoded) == '{"optional_alias":1}'
	assert json2.decode[Test]('{"optional_alias":1}')! == test
}

fn test_value_2() {
	test := Test{
		optional_alias:  1
		optional_struct: Complex{
			a: 1
		}
	}
	encoded := json2.encode(test, escape_unicode: true)
	assert dump(encoded) == '{"optional_alias":1,"optional_struct":{"a":1}}'
	assert json2.decode[Test]('{"optional_alias":1,"optional_struct":{"a":1}}')! == test
}

struct Struct {
	a int
}

struct OptionalFields {
	a ?int
	b ?string
	c ?Struct
}

fn test_decode_optional_fields() {
	a := json2.decode[OptionalFields]('{"a": 1, "b": "foo"}')!
	dump(a)

	assert a.a != none
	assert a.b != none

	b := json2.decode[OptionalFields]('{"a": 1}')!
	dump(b)
	assert b.a != none
	assert b.b == none

	c := json2.decode[OptionalFields]('{"a": 1, "b": null}')!
	dump(b)
	assert c.a != none
	assert c.b == none

	d := json2.decode[OptionalFields]('{"a": null, "b": null}')!
	dump(d)
	assert d.a == none
	assert d.b == none

	e := json2.decode[OptionalFields]('{"a": null, "b": null, "c": null}')!
	dump(e)
	assert e.a == none
	assert e.b == none
	assert e.c == none

	f := json2.decode[OptionalFields]('{"a": null, "b": null, "c": {"a":1}}')!
	dump(f)
	assert f.a == none
	assert f.b == none
	assert f.c != none
}

struct Req {
	height ?int
	width  ?i32
}

fn test_decode_missing_optional_alias_fields() {
	r := json2.decode[Req]('{}') or { panic(err) }
	assert r.height == none
	assert r.width == none
}

struct OptionalString {
	id ?string
}

fn test_encode_default_optional_string() {
	assert json2.encode(OptionalString{}, escape_unicode: true) == '{}'
}

struct Bar {
	name ?string @[json_null]
}

struct NullableFields {
	name   ?string @[json_null]
	age    ?int    @[json_null]
	text   ?string
	other  ?Bar
	other2 ?Bar @[json_null]
}

fn test_encode_nullable_fields() {
	assert json2.encode(NullableFields{}, escape_unicode: true) == '{"name":null,"age":null,"other2":null}'
	assert json2.encode(NullableFields{ name: '' }, escape_unicode: true) == '{"name":"","age":null,"other2":null}'
	assert json2.encode(NullableFields{ age: 10 }, escape_unicode: true) == '{"name":null,"age":10,"other2":null}'
	assert json2.encode(NullableFields{
		age:    10
		other2: Bar{
			name: none
		}
	}, escape_unicode: true) == '{"name":null,"age":10,"other2":{"name":null}}'
	assert json2.decode[NullableFields](json2.encode(NullableFields{}, escape_unicode: true))! == NullableFields{}
}

pub struct OptionalResult[T] {
pub mut:
	result ?T
	id     string
}

fn test_gn_struct_string() ! {
	a := OptionalResult[string]{
		result: 'test'
		id:     'some id'
	}

	encoded_string := json2.encode(a, escape_unicode: true)
	dump(encoded_string)
	test := json2.decode[OptionalResult[string]](encoded_string)!
	dump(test)
	assert a == test
}

fn test_gn_struct_int() ! {
	a := OptionalResult[int]{
		result: 1
		id:     'some id'
	}

	encoded_string := json2.encode(a, escape_unicode: true)
	dump(encoded_string)
	test := json2.decode[OptionalResult[int]](encoded_string)!
	dump(test)
	assert a == test
}

fn test_gn_struct_f64() ! {
	a := OptionalResult[f64]{
		result: 1.2
		id:     'some id'
	}

	encoded_string := json2.encode(a, escape_unicode: true)
	dump(encoded_string)
	test := json2.decode[OptionalResult[f64]](encoded_string)!
	dump(test)
	assert a == test
}
