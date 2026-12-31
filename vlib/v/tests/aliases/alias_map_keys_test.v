type Foo = map[string]string

fn test_alias_map_keys() {
	keys_list := Foo({
		'foo1': 'bar1'
		'foo2': 'bar2'
		'foo3': 'bar3'
	}).keys()

	println(keys_list)
	assert keys_list == ['foo1', 'foo2', 'foo3']
}

type Counts = map[string]int

fn first_key_len(counts Counts) int {
	return counts.keys()[0].len
}

fn first_value_plus_one(counts Counts) int {
	return counts.values()[0] + 1
}

fn cloned_value_plus_one(counts Counts, key string) int {
	return counts.clone()[key] + 1
}

fn test_alias_map_method_results_have_the_key_and_value_types() {
	counts := Counts({
		'one': 1
	})
	assert first_key_len(counts) == 3
	assert first_value_plus_one(counts) == 2
	assert cloned_value_plus_one(counts, 'one') == 2
}
