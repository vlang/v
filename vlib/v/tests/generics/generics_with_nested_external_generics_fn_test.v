import v.tests.testdata.generic_array_swap

fn swapped_prefix[T](arr []T, k int) ![]T {
	mut result := arr.clone()
	generic_array_swap.swap_first[T](mut result)!
	return result[0..k]
}

fn test_generics_with_nested_external_generics_fn() {
	arr := [11, 32, 24, 45, 57, 32, 37, 52, 37, 24]
	assert swapped_prefix[int](arr, 5)! == [32, 11, 24, 45, 57]
	assert arr[0] == 11
	_ := swapped_prefix[int]([]int{}, 0) or {
		assert err.msg() == 'invalid swap index'
		return
	}
	assert false, 'expected an error from the empty array'
}
