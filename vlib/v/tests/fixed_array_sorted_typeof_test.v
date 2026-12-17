fn test_typeof_fixed_array_sorted_call() {
	values := [3, 1, 2]!
	ordered := values.sorted()
	assert typeof(ordered).name == '[]int'
	assert typeof(values.sorted()).name == '[]int'
	assert ordered == [1, 2, 3]
}
