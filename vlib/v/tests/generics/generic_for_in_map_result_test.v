fn to_upper_list[T](_ T, names []string) []string {
	mut out := []string{}
	for name in names.map(it.to_upper()) {
		out << name
	}
	return out
}

fn to_upper_filtered[T](_ T, names []string) []string {
	mut out := []string{}
	for name in names.map(it.to_upper()).filter(it != 'B') {
		out << name
	}
	return out
}

fn test_for_in_over_map_result_in_generic_fn() {
	assert to_upper_list(1, ['a', 'b']) == ['A', 'B']
	assert to_upper_list('T', ['hello']) == ['HELLO']
	assert to_upper_filtered(1, ['a', 'b']) == ['A']
}
