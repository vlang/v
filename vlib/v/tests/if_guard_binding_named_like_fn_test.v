// A guard binding in a returned `if` hides a function with the same name, also when the value
// of the branch is a local that was made from the binding.
struct Movie {
	n int
}

fn x(m Movie) int {
	return m.n
}

fn maybe(i int) ?int {
	return if i > 0 { i } else { none }
}

fn from_option(i int) int {
	return if x := maybe(i) {
		y := x + 1
		y
	} else {
		-1
	}
}

fn from_index(items []int, i int) &int {
	return if mut x := items[i] {
		p := &x
		x += 100
		p
	} else {
		&int(unsafe { nil })
	}
}

fn in_else_if(i int) int {
	return if i > 10 {
		x(Movie{i})
	} else if x := maybe(i) {
		y := x * 2
		y
	} else {
		-2
	}
}

fn test_guard_binding_hides_function_with_the_same_name() {
	assert from_option(4) == 5
	assert from_option(0) == -1
	assert *from_index([10, 20], 1) == 120
	assert isnil(from_index([10, 20], 2))
	assert in_else_if(11) == 11
	assert in_else_if(3) == 6
	assert in_else_if(0) == -2
	assert x(Movie{7}) == 7
}
