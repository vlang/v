const a = 100
const b = 200

@[_allow_multiple_values]
enum Example {
	a = a
	b = b
	c = .a
	d = .b
}

fn test_enum_self_reference() {
	assert int(Example.a) == 100
	assert int(Example.b) == 200
	assert int(Example.c) == 100
	assert int(Example.d) == 200
}

@[_allow_multiple_values]
enum Offset {
	base = 100
	same = .base
	plus = .base + 2
	next
}

fn test_enum_value_expression_refers_to_an_earlier_field() {
	assert int(Offset.same) == 100
	assert int(Offset.plus) == 102
	assert int(Offset.next) == 103
}

enum Foo {
	a = c
	b = 1
	c = 2
}

const c = 0

fn test_enum_with_const() {
	mut foo := Foo.c
	foo = .a
	ret := match foo {
		.a { 'a' }
		.b { 'b' }
		.c { 'c' }
	}

	println(ret)
	assert ret == 'a'
}

const enum_value = $if linux { 1 } $else { 2 }

pub enum Test {
	a = enum_value
}

fn test_enum_with_comptime_const() {
	println(Test.a)
	assert true
}
