const example_first = 100
const example_second = 200

@[_allow_multiple_values]
enum Example {
	example_first  = example_first
	example_second = example_second
	c              = .example_first
	d              = .example_second
}

fn test_enum_self_reference() {
	assert int(Example.example_first) == 100
	assert int(Example.example_second) == 200
	assert int(Example.c) == 100
	assert int(Example.d) == 200
}

@[_allow_multiple_values]
enum Offset {
	start_offset = 100
	same         = .start_offset
	plus         = .start_offset + 2
	next
}

fn test_enum_value_expression_refers_to_an_earlier_field() {
	assert int(Offset.same) == 100
	assert int(Offset.plus) == 102
	assert int(Offset.next) == 103
}

enum Foo {
	a           = later_value
	b           = 1
	later_value = 2
}

const later_value = 0

fn test_enum_with_const() {
	mut foo := Foo.later_value
	foo = .a
	ret := match foo {
		.a { 'a' }
		.b { 'b' }
		.later_value { 'c' }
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
