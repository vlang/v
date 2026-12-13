struct Example {
}

fn test_str_reference_struct() {
	c1 := Example{}
	println((&c1).str())
	assert (&c1).str() == '&Example{}'

	c2 := &Example{}
	println(c2.str())
	assert c2.str() == '&Example{}'
}

struct Node {
	val   int
	left  &Node = unsafe { nil }
	right &Node = unsafe { nil }
}

fn test_string_ref_struct_with_nil_instead_of_0() {
	n := Node{123, unsafe { nil }, unsafe { nil }}
	println(n.left)
	assert '${n.left}' == '&nil'
}

struct Name {
	age int = 222
}

fn (n &Name) str() string {
	return n.age.str()
}

fn test_str_method_with_ptr() {
	name := &Name{}
	mut mp := map[string]&Name{}
	mp['aaa'] = name

	assert mp.str() == "{'aaa': 222}"
	assert name.str() == '222'
}

struct Foo {
	bar int
}

fn (f &Foo) str() string {
	return '${f.bar}'
}

struct Bar {
	foo &Foo
}

fn test_interpolation_with_custom_ref_str() {
	foo := Foo{}
	bar := Bar{&foo}
	println(bar)
	assert '${bar}'.contains('Bar{')
	assert '${bar}'.contains('foo: &0')
	assert '${bar}'.contains('}')
}
