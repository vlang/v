// vtest vflags: -w
import json2

struct Struct {
	a int
}

struct Test {
	a ?int
	b ?string
	c ?Struct
}

fn test_decode_optional_fields() {
	a := json2.decode[Test]('{"a": 1, "b": "foo"}')!
	dump(a)

	assert a.a != none
	assert a.b != none

	b := json2.decode[Test]('{"a": 1}')!
	dump(b)
	assert b.a != none
	assert b.b == none

	c := json2.decode[Test]('{"a": 1, "b": null}')!
	dump(b)
	assert c.a != none
	assert c.b == none

	d := json2.decode[Test]('{"a": null, "b": null}')!
	dump(d)
	assert d.a == none
	assert d.b == none

	e := json2.decode[Test]('{"a": null, "b": null, "c": null}')!
	dump(e)
	assert e.a == none
	assert e.b == none
	assert e.c == none

	f := json2.decode[Test]('{"a": null, "b": null, "c": {"a":1}}')!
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

struct Foo {
	name   ?string @[json_null]
	age    ?int    @[json_null]
	text   ?string
	other  ?Bar
	other2 ?Bar @[json_null]
}

fn test_main() {
	assert json2.encode(Foo{}, escape_unicode: true) == '{"name":null,"age":null,"other2":null}'
	assert json2.encode(Foo{ name: '' }, escape_unicode: true) == '{"name":"","age":null,"other2":null}'
	assert json2.encode(Foo{ age: 10 }, escape_unicode: true) == '{"name":null,"age":10,"other2":null}'
	assert json2.encode(Foo{
		age:    10
		other2: Bar{
			name: none
		}
	}, escape_unicode: true) == '{"name":null,"age":10,"other2":{"name":null}}'
	assert json2.decode[Foo](json2.encode(Foo{}, escape_unicode: true))! == Foo{}
}

pub struct MyStruct[T] {
pub mut:
	result ?T
	id     string
}

fn test_gn_struct_string() ! {
	a := MyStruct[string]{
		result: 'test'
		id:     'some id'
	}

	encoded_string := json2.encode(a, escape_unicode: true)
	dump(encoded_string)
	test := json2.decode[MyStruct[string]](encoded_string)!
	dump(test)
	assert a == test
}

fn test_gn_struct_int() ! {
	a := MyStruct[int]{
		result: 1
		id:     'some id'
	}

	encoded_string := json2.encode(a, escape_unicode: true)
	dump(encoded_string)
	test := json2.decode[MyStruct[int]](encoded_string)!
	dump(test)
	assert a == test
}

fn test_gn_struct_f64() ! {
	a := MyStruct[f64]{
		result: 1.2
		id:     'some id'
	}

	encoded_string := json2.encode(a, escape_unicode: true)
	dump(encoded_string)
	test := json2.decode[MyStruct[f64]](encoded_string)!
	dump(test)
	assert a == test
}
