module main

fn test_option_array_literal() {
	a := [?int(1), 0, 2]
	mut t := a[0]
	assert t? == 1
	t = a[1]
	assert t? == 0
	t = a[2]
	assert t? == 2

	_ := [?int(none), none]
}

fn test_option_array_init_none() {
	a := []?int{len: 3, init: none}
	mut t := a[0]
	assert t == none
	t = a[1]
	assert t == none
	t = a[2]
	assert t == none
	assert a.len == 3
}

fn make_option() ?string {
	return 'abc'
}

fn test_option_array_if_guard() {
	cols := [make_option()]
	if col := cols[0] {
		assert col == 'abc'
		assert true
		dump(col)
	}
}

fn abc[T]() []?int {
	a := []?int{len: 2}
	mut s := []?int{}
	for v in a {
		s << dump(v)
	}
	return s
}

fn test_option_array_dump_in_generic_fn() {
	arr := abc[int]()
	assert arr.len == 2
	mut t := arr[0]
	assert t == none
	t = arr[1]
	assert t == none
}
