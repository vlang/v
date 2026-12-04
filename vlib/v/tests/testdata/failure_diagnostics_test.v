struct Abc {
	x [20]int
	y [30]int
}

struct Xyz {
	x int = 5
}

fn test_assert_offsetof() {
	assert __offsetof(Abc, y) == 1
}

fn test_assert_sizeof() {
	assert sizeof(Abc) == sizeof(Xyz)
}

struct AssertSourceType {
	value int
}

fn test_assert_sizeof_literal() {
	assert 'sizeof(AssertSourceType)' == 'sizeof(int)'
}

fn test_assert_offsetof_literal() {
	assert '__offsetof(AssertSourceType, value)' == 'offsetof(AssertSourceType, value)'
}

fn test_assert_pointer_sizeof() {
	assert sizeof(&AssertSourceType) == 0
}

fn test_assert_fixed_array_sizeof() {
	assert sizeof([2]AssertSourceType) == 0
}

fn example() ! {
	return error('oh no')
}

fn test_simple() {
	assert true
	assert true
}

fn test_example() ! {
	assert true
	assert true
	example() or { return error('failing test with return, err: ${err}') }
}

fn test_example_2() {
	assert true
	assert true
	example()!
}
