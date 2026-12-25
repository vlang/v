struct T {
mut:
	x int
	y int
}

fn (mut t T) heap_copy() &T {
	c := t
	return &c
}

@[heap]
struct S2 {
mut:
	x int
	y int
}

fn (mut s S2) copy_fields() (int, int) {
	c := s
	return c.x, c.y
}

fn test_heap_copy_from_mut_parameter_with_concrete_generic_like_name() {
	mut t := T{5, 7}
	c := t.heap_copy()
	assert c.x == 5
	assert c.y == 7
	t.x = 9
	assert c.x == 5
	mut s := &S2{11, 13}
	x, y := s.copy_fields()
	assert x == 11
	assert y == 13
}
