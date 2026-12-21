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

// https://github.com/vlang/v/issues/34972
// In a generic body `names.map(...)` is still `[]unknown`, so the loop binding
// must take the element type of the concrete container, not of `unknown`.
fn upper[T](_ T, names []string) []string {
	mut out := []string{}
	for name in names.map(it.to_upper()) {
		out << name
	}
	return out
}

fn test_for_in_over_map_result_in_generic_fn() {
	assert to_upper_list(1, ['a', 'b']) == ['A', 'B']
	assert to_upper_list('T', ['hello']) == ['HELLO']
	assert to_upper_filtered(1, ['a', 'b']) == ['A']
}

fn test_for_in_over_map_result_in_a_generic_fn() {
	assert upper(1, ['a', 'b']) == ['A', 'B']
	assert upper('s', ['x']) == ['X']
}
