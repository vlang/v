// vtest ownership
// vtest vflags: -autofree -gc none

module main

fn replace_mut_array(mut values []u64, length int, value u64) {
	values = []u64{len: length, init: value}
}

fn borrow_array_first(values &[]u64) u64 {
	// Observe the borrowed array header without taking ownership of its storage.
	return unsafe { (*values)[0] }
}

fn test_mut_array_replacement_drops_the_value_in_the_callers_slot() {
	mut values := []u64{len: 2, init: 1}
	for i in 0 .. 3 {
		replace_mut_array(mut values, i + 3, u64(i + 7))
		assert values.len == i + 3
		assert values[0] == u64(i + 7)
		assert borrow_array_first(&values) == u64(i + 7)
		values << u64(99)
		assert values.last() == 99
	}
}
