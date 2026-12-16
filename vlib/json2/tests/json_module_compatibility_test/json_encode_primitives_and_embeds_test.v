// vtest vflags: -w
import json2

struct Test {
	field MySumType
}

type MyInt = int
type MyString = string
type MySumType = MyString | int | string

struct UnicodeString {
	emoji string
}

fn test_alias_to_primitive() {
	mut test := Test{
		field: MyString('foo')
	}
	mut encoded := json2.encode(test, escape_unicode: true)
	assert dump(encoded) == '{"field":"foo"}'
	assert json2.decode[Test]('{"field":	"foo"}')!.field == MySumType('foo')

	test = Test{
		field: 'foo'
	}
	encoded = json2.encode(test, escape_unicode: true)
	assert dump(encoded) == '{"field":"foo"}'
	assert json2.decode[Test]('{"field":"foo"}')! == test

	test = Test{
		field: 1
	}
	encoded = json2.encode(test, escape_unicode: true)
	assert dump(encoded) == '{"field":1}'
	assert json2.decode[Test]('{"field":1}')! == test

	mut test2 := MyString('foo')
	encoded = json2.encode(test2, escape_unicode: true)
	assert dump(encoded) == '"foo"'

	mut test3 := MyInt(1000)
	encoded = json2.encode(test3, escape_unicode: true)
	assert dump(encoded) == '1000'
}

fn test_encode_unicode_as_ascii_escape_sequences() {
	valid_json := r'{"emoji":"\u3007"}'
	decoded := json2.decode[UnicodeString](valid_json)!
	assert decoded.emoji == '〇'
	assert json2.encode(UnicodeString{
		emoji: '〇'
	},
		escape_unicode: true
	) == valid_json
	assert json2.encode('😀', escape_unicode: true) == r'"\uD83D\ude00"'
}

pub struct StructB {
	kind  string
	value i32
}

fn test_json_i32() {
	struct_b := json2.decode[StructB]('{"kind": "Int32", "value": 100}')!
	assert struct_b == StructB{
		kind:  'Int32'
		value: 100
	}

	assert json2.encode(struct_b, escape_unicode: true) == '{"kind":"Int32","value":100}'
}

struct Json3 {
	embed f64
}

struct Json2 {
	Json3
	inner []f64
}

struct Json {
	Json2
	test f64
}

fn test_main() {
	str := '{"inner": [1, 2, 3, 4, 5],"test": 1.0, "embed": 2.0}'
	data := json2.decode[Json](str) or {
		eprintln('Failed to decode json, error: ${err}')
		return
	}
	println(data)
	assert data.inner.len == 5
	assert data.inner[0] == 1.0
	assert data.inner[4] == 5.0
	assert data.test == 1.0
	assert data.embed == 2.0

	assert dump(json2.encode(data, escape_unicode: true)) == '{"embed":2,"inner":[1,2,3,4,5],"test":1}'
}
