fn takes_quad_ref(x &&&&int) {
	unsafe {
		****x = 5
	}
}

fn takes_triple_ref(x &&&int) {
	unsafe {
		***x = 7
	}
}

fn test_call_arg_with_multi_ref_from_value() {
	mut y := 4
	takes_quad_ref(y)
	assert y == 5
}

fn test_call_arg_with_multi_ref_from_ref() {
	mut y := 4
	p := &y
	takes_triple_ref(p)
	assert y == 7
}

fn process(foo &&int) int {
	return **foo
}

fn test_ref_deref() {
	foo := 12
	bar := &foo
	fiz := process(&bar)
	assert fiz == 12
}

@[heap]
struct Foo {
	name string
}

fn agg_stuff(stuffs ...&Foo) []&Foo {
	stuffs2 := stuffs.clone()
	return stuffs2
}

fn arr_stuff(stuffs []&Foo) []&Foo {
	stuffs2 := stuffs.clone()
	return stuffs2
}

fn test_vargs_with_reference_params() {
	foo1 := &Foo{'foo'}
	foo2 := &Foo{'bar'}

	foo11 := agg_stuff(foo1, foo2)
	println(foo11)

	foo22 := arr_stuff([foo1, foo2])
	println(foo22)

	assert '${foo11}' == '${foo22}'
}

struct ABC {
	data int
}

type RABC = &ABC

fn do(abc RABC) {
	println(abc.data)
}

fn test_alias_to_ptr() {
	abc := &ABC{
		data: 5
	}
	do(abc)
}
