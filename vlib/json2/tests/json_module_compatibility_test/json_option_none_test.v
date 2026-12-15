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
