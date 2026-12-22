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

fn test_for_in_over_map_result_in_a_generic_fn() {
	assert upper(1, ['a', 'b']) == ['A', 'B']
	assert upper('s', ['x']) == ['X']
}
