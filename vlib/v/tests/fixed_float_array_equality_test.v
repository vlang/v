fn test_fixed_float_arrays_compare_element_values() {
	f64_zero := f64(0)
	assert [f64_zero]! == [-f64_zero]!
	assert [f64_zero, 1.0]! != [-f64_zero, 2.0]!

	f32_zero := f32(0)
	left := [f32_zero]!
	right := [-f32_zero]!
	assert left == right
	assert !(left != right)
}
