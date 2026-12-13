type MySumType = MyStructA | MyStructB

struct MyStructA {
mut:
	test bool
}

struct MyStructB {
}

fn test_mutable_sumtype_argument() {
	mut my_struct := MySumType(MyStructA{ test: true })
	assert (my_struct as MyStructA).test
	but_why(mut my_struct)
	assert !(my_struct as MyStructA).test
}

fn but_why(mut passed MySumType) {
	if mut passed is MyStructA {
		passed.test = false
	}
}

pub type Foo = Bar | Baz

fn (mut f Foo) set_baz() {
	f = Baz{}
}

pub struct Bar {}

pub struct Baz {}

fn test_mut_receiver_of_sumtype() {
	mut x := Foo(Bar{})
	x.set_baz()

	println(x)
	assert '${x}' == 'Foo(Baz{})'
}
