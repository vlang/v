// Regression test for https://github.com/vlang/v/issues/35689: slicing the
// result of a generic call in a for-in header must iterate the concrete slice,
// not the still-generic placeholder type.
module main

fn same[T](list []T) []T {
	return list.clone()
}

fn same_result[T](list []T) ![]T {
	return list.clone()
}

fn test_for_in_slice_of_generic_call() {
	mut got := []string{}
	for i, x in same([1, 2, 3])[..2] {
		got << '${i} ${x}'
	}
	assert got == ['0 1', '1 2']
}

fn test_for_in_slice_of_generic_result_call() {
	mut got := []string{}
	for i, x in same_result([4, 5, 6])![..2] {
		got << '${i} ${x}'
	}
	assert got == ['0 4', '1 5']
}
