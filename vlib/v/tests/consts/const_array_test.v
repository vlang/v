const some_arr = make_array()
const some_arr2 = make_array2()

fn make_array() [64]u8 {
	mut arr := [64]u8{}
	return arr
}

fn make_array2() []u8 {
	mut arr := []u8{}
	return arr
}

fn test_const_arrays_from_function_calls() {
	assert some_arr.len == 64
	assert some_arr2.len == 0
}

const var = [8]int{init: index}
const var2 = [8]u8{init: u8(index) * 2}

fn test_const_fixed_array_index_initializer() {
	assert var == [int(0), 1, 2, 3, 4, 5, 6, 7]!
	assert var2 == [u8(0), 2, 4, 6, 8, 10, 12, 14]!
}
