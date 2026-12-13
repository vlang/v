pub fn get_first[T](arr []T) T {
	mut first := arr[0]
	for i, v in arr {
		if i == 0 {
			first = v
		}
		if first == v {
			break
		}
	}
	return first
}

fn test_generic_element_equality() {
	assert get_first(['foo', 'bar']) == 'foo'
	assert get_first([1, 2]) == 1
	assert get_first([1.2, 2.0]) == 1.2
}

@[comptime]
fn doubled(value int) int {
	return value * 2
}

enum Doubled {
	four = doubled(2)
}

fn check_len[T](values []T, size int) {
	assert values.len == size
}

// Compile-time execution checks generic instances before evaluation and keeps their
// lowered bodies. Lowering such an assert again took its reported operands for a message.
fn test_generic_assert_after_compile_time_execution() {
	assert int(Doubled.four) == 4
	check_len([1, 2], 2)
	check_len(['a'], 1)
}
