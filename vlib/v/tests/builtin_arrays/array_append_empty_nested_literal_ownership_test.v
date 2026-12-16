// vtest vflags: -d ownership -gc none

fn test_append_empty_nested_array_literal_keeps_elem_type() {
	mut values := [][]int{}
	values << [1, 2, 3]
	values << []
	assert values.len == 2
	assert values[1] == []
}
