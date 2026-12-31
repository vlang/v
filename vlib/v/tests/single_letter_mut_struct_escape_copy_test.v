// A concrete one-letter struct name must not be mistaken for a generic
// placeholder when copying a `mut` parameter whose address escapes.
struct T {
mut:
	x int
	y int
}

fn (mut t T) copy() &T {
	c := t
	return &c
}

@[heap]
struct S {
mut:
	n int
	k int
}

fn (mut s S) show() (int, int) {
	c := s
	return c.n, c.k
}

fn test_single_letter_mut_struct_escape_copy() {
	mut t := T{5, 7}
	c := t.copy()
	assert c.x == 5 && c.y == 7

	mut s := &S{11, 13}
	n, k := s.show()
	assert n == 11 && k == 13
}
