struct Qwe {
mut:
	a f64
}

fn f() &Qwe {
	q := Qwe{
		a: 12.5
	}
	return &q
}

fn g() f64 {
	a := -0.125
	b := 3
	c := a * b
	return c
}

fn test_reference_return() {
	x := f()
	y := g()
	assert x.a == 12.5
	assert y == -0.375
}

@[heap]
struct HeapItem {
mut:
	value int
}

fn (mut item HeapItem) reference() &HeapItem {
	return item
}

fn test_implicit_reference_return_from_heap_mut_receiver() {
	mut item := HeapItem{
		value: 1
	}
	mut reference := item.reference()
	reference.value = 2
	assert item.value == 2
}

struct Zest {
	val int
}

fn (t Zest) get_a_finger_to_the_moon() voidptr {
	return unsafe { nil }
}

fn get_the_dao_way() voidptr {
	return unsafe { nil }
}

fn test_returning_a_void_pointer_from_a_method() {
	t := &Zest{
		val: 123
	}
	z := unsafe { nil }
	assert z == t.get_a_finger_to_the_moon()
	assert t.get_a_finger_to_the_moon() == 0
}

fn test_returning_a_void_pointer_from_a_function() {
	z := unsafe { nil }
	assert z == get_the_dao_way()
	assert get_the_dao_way() == 0
}
