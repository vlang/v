// vtest vflags: -w
import json2

enum Foo {
	yay  @[json: 'A'; primary]
	foo  @[unique; json: 'B']
}

struct FooStruct {
	item Foo
}

fn test_comptime() {
	$for f in Foo.values {
		println(f)
		if f.value == Foo.yay {
			assert f.attrs[0] == "json: 'A'"
			assert f.attrs[1] == 'primary'
		}
		if f.value == Foo.foo {
			assert f.attrs[1] == "json: 'B'"
			assert f.attrs[0] == 'unique'
		}
	}
}

fn test_json_encode() {
	assert dump(json2.encode(Foo.yay, escape_unicode: true)) == '"A"'
	assert dump(json2.encode(Foo.foo, escape_unicode: true)) == '"B"'

	assert dump(json2.encode(FooStruct{ item: Foo.yay }, escape_unicode: true)) == '{"item":"A"}'
	assert dump(json2.encode(FooStruct{ item: Foo.foo }, escape_unicode: true)) == '{"item":"B"}'
}

fn test_json_decode() {
	dump(json2.decode[FooStruct]('{"item": "A"}')!)
	dump(json2.decode[FooStruct]('{"item": "B"}')!)
}

// JSON enum and field names preserve decoded backslashes when encoded and decoded.
enum JsonAttrHazardEnum {
	red
	blue  @[json: 'A\x5cnB']
}

struct JsonAttrHazardWrap {
	c JsonAttrHazardEnum
}

struct JsonFieldAttrHazard {
	value string @[json: 'C\x5cnD']
}

fn test_json_enum_attr_arg_with_decoded_backslash() {
	encoded := json2.encode(JsonAttrHazardWrap{ c: .blue }, escape_unicode: true)
	// the true attr value is 4 bytes (A, 0x5C, 'n', B); a spec-compliant JSON encoding of that
	// must double the backslash - a single backslash means the byte was corrupted before encode.
	assert encoded.bytes() == [u8(123), 34, 99, 34, 58, 34, 65, 92, 92, 110, 66, 34, 125]

	decoded := json2.decode[JsonAttrHazardWrap]('{"c":"A\\\\nB"}') or { panic(err) }
	assert decoded.c == .blue
}

fn test_json_field_attr_arg_with_decoded_backslash() {
	encoded := json2.encode(JsonFieldAttrHazard{ value: 'ok' }, escape_unicode: true)
	assert encoded.bytes() == [u8(123), 34, 67, 92, 92, 110, 68, 34, 58, 34, 111, 107, 34, 125]

	decoded := json2.decode[JsonFieldAttrHazard]('{"C\\\\nD":"ok"}') or { panic(err) }
	assert decoded.value == 'ok'
}
