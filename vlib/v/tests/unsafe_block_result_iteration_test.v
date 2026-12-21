fn iteration_items(mut calls []int, fail bool) ![]int {
	calls[0]++
	if fail {
		return error('missing items')
	}
	return [2, 5]
}

fn sum_items(mut calls []int, fail bool) !int {
	mut total := 0
	for n in unsafe { iteration_items(mut calls, fail)! } {
		total += n
	}
	return total
}

fn test_for_in_propagates_result_at_end_of_unsafe_block() {
	mut calls := [0]
	assert sum_items(mut calls, false)! == 7
	assert calls[0] == 1
	sum_items(mut calls, true) or {
		assert err.msg() == 'missing items'
		assert calls[0] == 2
		return
	}
	assert false
}

fn test_for_in_evaluates_prefix_and_fallback_once() {
	mut calls := [0]
	mut total := 0
	for i, n in unsafe {
		calls[0] += 10
		iteration_items(mut calls, true) or { [4, 9] }
	} {
		total += i + n
	}
	assert calls[0] == 11
	assert total == 14
}
