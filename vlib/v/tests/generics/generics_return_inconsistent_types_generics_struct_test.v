// test generics function that return generics struct
pub struct Optional[T] {
mut:
	value T
	some  bool
	typ   string
}

pub fn new_some[T, B](value T, b B) Optional[T] {
	return Optional[T]{
		value: value
		some:  true
		typ:   typeof(b).name
	}
}

pub fn some[T](opt Optional[T]) bool {
	return opt.some
}

pub fn get_value[T](opt Optional[T]) T {
	return opt.value
}

pub fn get_typ[T](opt Optional[T]) string {
	return opt.typ
}

pub fn set[T, B](mut opt Optional[T], value T, b B) {
	opt.value = value
	opt.some = true
	opt.typ = typeof(b).name
}

fn test_inconsistent_types_generics_fn_return_generics_struct() {
	mut o := new_some[int, string](23, 'aaa')
	println(some[int](o))
	assert some[int](o) == true

	println(get_value[int](o))
	assert get_value[int](o) == 23

	set[int, string](mut o, 42, 'aaa')
	println(get_value[int](o))
	assert get_value[int](o) == 42

	println(get_typ[int](o))
	assert get_typ[int](o) == 'string'
}

// test generics method that return generics struct
pub struct Foo {
	foo int
}

pub fn (f Foo) new_some[T, B](value T, b B) Optional[T] {
	return Optional[T]{
		value: value
		some:  true
		typ:   typeof(b).name
	}
}

pub fn (f Foo) some[T](opt Optional[T]) bool {
	return opt.some
}

pub fn (f Foo) get_value[T](opt Optional[T]) T {
	return opt.value
}

pub fn (f Foo) get_typ[T](opt Optional[T]) string {
	return opt.typ
}

pub fn (f Foo) set[T, B](mut opt Optional[T], value T, b B) {
	opt.value = value
	opt.some = true
	opt.typ = typeof(b).name
}

fn test_inconsistent_types_generics_method_return_generics_struct() {
	foo := Foo{}
	mut o := foo.new_some[int, string](23, 'aaa')
	println(foo.some[int](o))
	assert foo.some[int](o) == true

	println(foo.get_value[int](o))
	assert foo.get_value[int](o) == 23

	foo.set[int, string](mut o, 42, 'aaa')
	println(foo.get_value[int](o))
	assert foo.get_value[int](o) == 42

	println(foo.get_typ[int](o))
	assert foo.get_typ[int](o) == 'string'
}

struct Pair[A, B] {
mut:
	a A
	b B
}

fn new_pair[A, B](a A, b B) Pair[A, B] {
	return Pair[A, B]{
		a: a
		b: b
	}
}

fn get_a[A, B](opt Pair[A, B]) A {
	return opt.a
}

fn get_b[A, B](opt Pair[A, B]) B {
	return opt.b
}

fn set_pair[A, B](mut opt Pair[A, B], a A, b B) {
	opt.a = a
	opt.b = b
}

fn test_generics_return_multiple_generics_struct() {
	mut o1 := new_pair[int, string](23, 'aaa')
	println(get_a[int, string](o1))
	assert get_a[int, string](o1) == 23
	println(get_b[int, string](o1))
	assert get_b[int, string](o1) == 'aaa'
	set_pair[int, string](mut o1, 42, 'bbb')
	println(get_a[int, string](o1))
	assert get_a[int, string](o1) == 42
	println(get_b[int, string](o1))
	assert get_b[int, string](o1) == 'bbb'

	mut o2 := new_pair[string, int]('bbb', 22)
	println(get_a[string, int](o2))
	assert get_a[string, int](o2) == 'bbb'
	println(get_b[string, int](o2))
	assert get_b[string, int](o2) == 22
	set_pair[string, int](mut o2, 'bbb', 42)
	println(get_a[string, int](o2))
	assert get_a[string, int](o2) == 'bbb'
	println(get_b[string, int](o2))
	assert get_b[string, int](o2) == 42

	mut o3 := new_pair[int, bool](23, true)
	println(get_a[int, bool](o3))
	assert get_a[int, bool](o3) == 23
	println(get_b[int, bool](o3))
	assert get_b[int, bool](o3) == true
	set_pair[int, bool](mut o3, 42, false)
	println(get_a[int, bool](o3))
	assert get_a[int, bool](o3) == 42
	println(get_b[int, bool](o3))
	assert get_b[int, bool](o3) == false
}

fn init_type[T]() T {
	return T{}
}

fn test_generics_return_fixed_array() {
	r1 := init_type[[3]int]()
	println(r1)
	assert '${r1}' == '[0, 0, 0]'
}

fn init_local_array[T]() {
	_ := T{}
}

fn test_generic_fixed_array_initialization_in_local() {
	init_local_array[[3]int]()
	assert true
}
