fn test_fixed_array_string_keys() {
	mut m := map[[2]string]int{}
	key := ['foo', 'bar']!
	lookup := ['foo', 'bar']!
	m[key] = 5
	assert m[key] == 5
	assert m[lookup] == 5
	assert lookup in m
	assert m.len == 1
}

fn test_nested_fixed_array_string_keys() {
	mut m := map[[2][2]string]int{}
	key := [
		['alpha', 'beta']!,
		['gamma', 'delta']!,
	]!
	lookup := [
		['alpha', 'beta']!,
		['gamma', 'delta']!,
	]!
	m[key] = 9
	assert m[lookup] == 9
	assert key in m
}

fn test_interpolation_of_fixed_array_map_keys() {
	m := {
		['a', 'b']!: 1
	}
	mut rendered := []string{}
	for key, _ in m {
		rendered << '${key}'
		rendered << 'key=${key}'
	}
	assert rendered == ["['a', 'b']", "key=['a', 'b']"]
}

fn test_interpolation_of_nested_fixed_array_map_keys_and_values() {
	key := [['a', 'b']!, ['c', 'd']!]!
	m := {
		key: [1, 2]!
	}
	mut rendered := []string{}
	for nested_key, value in m {
		rendered << '${nested_key}: ${value}'
	}
	assert rendered == ["[['a', 'b'], ['c', 'd']]: [1, 2]"]
}
