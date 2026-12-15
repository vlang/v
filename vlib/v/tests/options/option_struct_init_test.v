pub struct MyStruct {
pub mut:
	valueb ?int
}

pub struct MyStruct2 {
pub mut:
	valuea int
	valueb ?MyStruct
}

fn test_omitted_optional_struct_field() {
	a := MyStruct2{
		valuea: 1
	}
	assert a.str() == 'MyStruct2{
    valuea: 1
    valueb: Option(none)
}'
}

struct Node {
mut:
	next ?&Node
}

fn test_struct_nested_option() {
	mut b := Node{}
	mut a := Node{
		next: &b
	}
	dump(a)
	dump(a.next)
	dump(a.next?.next)
	assert a.next?.next == none
}

struct Bar {
mut:
	a int
}

struct Foo {
	field ?&Bar
}

fn t(mut opt ?&Bar) {
	v := Foo{
		field: opt
	}
	if opt == none {
		assert opt == none
		assert v.field == none
	} else {
		assert opt.a == 123
		assert v.field != none
	}
	if opt != none {
		opt.a = 321
	}
}

fn test_init_with_none_reference() {
	mut var := ?&Bar(none)
	t(mut var)
	assert var == none
}

fn test_init_with_mutable_reference() {
	mut var := ?&Bar(&Bar{
		a: 123
	})
	t(mut var)
	assert var != none
	assert var?.a == 321
}

interface IPerson {
	name string
	age  int
}

struct PersonImpl {
	name string
	age  int
}

struct Person {
	other ?IPerson = PersonImpl{}
}

fn test_optional_interface_field_default() {
	a := Person{}
	assert a.other != none
}
