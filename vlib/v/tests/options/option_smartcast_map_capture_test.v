fn map_with_smartcast_option(o ?string, xs []string) []string {
	if o != none {
		return xs.map(it + o)
	}
	return xs
}

fn map_with_smartcast_int_option(o ?int, xs []int) []int {
	if o != none {
		return xs.map(it + o)
	}
	return xs
}

fn map_with_smartcast_else(o ?string, xs []string) []string {
	if o != none {
		return xs.map('${o}${it}')
	}
	return xs
}

fn map_with_smartcast_local(o ?string, xs []string) []string {
	if o != none {
		mapped := xs.map(it + o)
		return mapped
	}
	return xs
}

fn test_smartcast_option_captured_in_map() {
	assert map_with_smartcast_option('!', ['a', 'b']) == ['a!', 'b!']
	assert map_with_smartcast_option(none, ['a', 'b']) == ['a', 'b']
	assert map_with_smartcast_int_option(2, [1, 3]) == [3, 5]
	assert map_with_smartcast_int_option(none, [1, 3]) == [1, 3]
	assert map_with_smartcast_else('!', ['a', 'b']) == ['!a', '!b']
	assert map_with_smartcast_local('!', ['a', 'b']) == ['a!', 'b!']
}
