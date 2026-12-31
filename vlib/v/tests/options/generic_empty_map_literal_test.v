fn initial_map[T]() ?T {
	return ?T{}
}

fn test_present_empty_map_literal() {
	mut m := initial_map[map[string]int]() or { panic('missing map') }
	assert m.len == 0
	assert m.str() == '{}'
	m['one'] = 1
	assert m['one'] == 1

	mut numbers := initial_map[map[int]string]() or { panic('missing map') }
	numbers[2] = 'two'
	assert numbers[2] == 'two'
}
