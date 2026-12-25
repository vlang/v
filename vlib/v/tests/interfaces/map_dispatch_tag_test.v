interface Value {}

fn int_map_size(v Value) int {
	if v is map[string]int {
		return v.len
	}
	return -1
}

fn test_interface_keeps_map_key_and_value_types() {
	values := {
		'one': 1
		'two': 2
	}
	assert int_map_size(values) == 2
	assert int_map_size(Value(values)) == 2
	assert int_map_size({
		'one': 'first'
	}) == -1
	assert int_map_size({
		1: 2
	}) == -1
}
