struct Queue {
	head ?&Node
}

struct Node {
	next ?&Node
}

fn test_optional_pointer_field_defaults_to_none() {
	q := Queue{}
	assert q.head == none
}

pub struct Test {
	a int = 10
	b int = 5
}

pub struct ABC {
	test  ?&Test
	test2 ?Test
}

fn test_optional_fields_use_struct_defaults() {
	abc := ABC{
		test:  &Test{} // non option init
		test2: Test{}  // non option init
	}

	if ttt := abc.test {
		assert ttt.a == 10
		assert ttt.b == 5
	} else {
		assert false
	}

	if ttt := abc.test2 {
		assert ttt.a == 10
		assert ttt.b == 5
	} else {
		assert false
	}
}

struct Foo {
	name ?&string
}

struct Foo2 {
mut:
	name ?&string
}

fn test_init_optional_pointer_with_nil() {
	_ := Foo{
		name: unsafe { nil }
	}
}

fn test_assign_nil_to_optional_pointer() {
	mut foo := Foo2{}
	unsafe {
		foo.name = nil
	}
}

struct One {
	thing string = 'thing 1'
}

struct Two {
	maybe_one ?&One
}

fn test_dump_option_ptr() {
	a := Two{}
	println(a)
	println(Two{})
	dump(Two{})
}
