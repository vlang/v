fn test_append_to_missing_nested_map_array() {
	mut ints := map[string][][]int{}
	ints['k'] << [3, 4]
	ints['k'] << [5, 6]
	assert ints['k'].len == 2
	assert ints['k'][0] == [3, 4]
	assert ints['k'][1] == [5, 6]

	mut strings := map[string][][]string{}
	strings['k'] << ['alpha', 'beta']
	strings['k'] << ['gamma']
	assert strings['k'].len == 2
	assert strings['k'][0] == ['alpha', 'beta']
	assert strings['k'][1] == ['gamma']
}

fn test_nested_dynamic_array_init_with_capacity() {
	mut rows := [][]int{cap: 3}
	assert rows.len == 0
	assert rows.cap >= 3
	rows << [1, 2]
	assert rows[0] == [1, 2]
	filled := [][]int{len: 2, init: [7, 8]}
	assert filled.len == 2
	assert filled[0] == [7, 8]
	assert filled[1] == [7, 8]
}
