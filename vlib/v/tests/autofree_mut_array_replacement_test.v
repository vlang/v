// vtest ownership
// vtest vflags: -autofree -gc none

module main

fn replace_mut_array(mut values []u64, length int, value u64) {
	values = []u64{len: length, init: value}
}

fn borrow_array_first(values &[]u64) u64 {
	// Observe the borrowed array header without transferring its ownership.
	return unsafe { (*values)[0] }
}

fn test_mut_array_replacement_preserves_the_value_in_the_callers_slot() {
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

fn replace_two_mut_arrays(mut left []u64, mut right []u64) {
	left, right = [u64(21)], [u64(34)]
}

fn test_mut_array_tuple_replacement_preserves_both_caller_values() {
	mut left := [u64(1)]
	mut right := [u64(2)]
	replace_two_mut_arrays(mut left, mut right)
	assert left == [u64(21)]
	assert right == [u64(34)]
	left << u64(55)
	right << u64(89)
	assert left.last() == 55
	assert right.last() == 89
}

fn replace_mut_array_before_return(mut values []u64) {
	values = [u64(13)]
	return
}

fn replace_mut_array_before_error(mut values []u64) ! {
	values = [u64(17)]
	return error('replacement installed')
}

fn test_mut_array_replacement_survives_early_return_and_error() {
	mut values := [u64(1)]
	replace_mut_array_before_return(mut values)
	assert values == [u64(13)]
	mut saw_error := false
	replace_mut_array_before_error(mut values) or {
		saw_error = true
		assert err.msg() == 'replacement installed'
		assert values == [u64(17)]
	}
	assert saw_error
	values << u64(99)
	assert values.last() == 99
}
