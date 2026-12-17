type Fa = [3]int

fn desc(a &int, b &int) int {
	return *b - *a
}

fn test_typeof_fixed_array_sorted_call() {
	values := [3, 1, 2]!
	ordered := values.sorted()
	assert typeof(ordered).name == '[]int'
	assert typeof(values.sorted()).name == '[]int'
	assert ordered == [1, 2, 3]
}

fn test_typeof_fixed_array_sorted_with_compare_call() {
	values := [3, 1, 2]!
	ordered := values.sorted_with_compare(desc)
	assert typeof(ordered).name == '[]int'
	assert typeof(values.sorted_with_compare(desc)).name == '[]int'
	assert ordered == [3, 2, 1]
	assert values == [3, 1, 2]!
}

fn test_aliased_fixed_array_sorted_calls() {
	values := Fa([3, 1, 2]!)
	assert typeof(values.sorted()).name == '[]int'
	assert values.sorted() == [1, 2, 3]
	assert values.sorted_with_compare(desc) == [3, 2, 1]
	assert values.sorted().str() == '[1, 2, 3]'
	assert '${values.sorted_with_compare(desc)}' == '[3, 2, 1]'
}

fn test_str_of_sorted_calls_on_fixed_arrays() {
	values := [3, 1, 2]!
	assert values.sorted().str() == '[1, 2, 3]'
	assert '${values.sorted()}' == '[1, 2, 3]'
	assert values.sorted_with_compare(desc).str() == '[3, 2, 1]'
	assert '${values.sorted_with_compare(desc)}' == '[3, 2, 1]'
	assert '${values.sorted_with_compare(fn (a &int, b &int) int {
		return *b - *a
	})}' == '[3, 2, 1]'
}

fn test_str_of_sorted_calls_on_dynamic_arrays() {
	values := [3, 1, 2]
	assert values.sorted().str() == '[1, 2, 3]'
	assert '${values.sorted()}' == '[1, 2, 3]'
	assert values.sorted_with_compare(desc).str() == '[3, 2, 1]'
	assert '${values.sorted_with_compare(desc)}' == '[3, 2, 1]'
	assert '${values.sorted_with_compare(fn (a &int, b &int) int {
		return *b - *a
	})}' == '[3, 2, 1]'
}
