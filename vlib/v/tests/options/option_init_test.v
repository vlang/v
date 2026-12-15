struct Cell {}

fn test_array_of_optional_structs_with_length() {
	mut var := []?Cell{len: 1}
	assert var.len == 1
}

fn test_optional_array_element_equality() {
	x := []?int{len: 5, init: 1}
	assert x[0] == x[1]

	y := []?int{len: 4, init: 2}
	assert !(x[0] == y[1])
}

fn test_append_none_to_optional_pointer_array() {
	mut a := []?&int{}
	a << ?&int(none)
	a << none
	dump(a[0])
	dump(a[1])
	println(a)

	assert a[0] == none
	assert a[1] == none
}
