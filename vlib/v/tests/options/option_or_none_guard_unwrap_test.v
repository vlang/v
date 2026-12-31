// An exiting `x == none || ...` guard guarantees `x != none` on fallthrough,
// so reads of `x` after it must unwrap the option storage in codegen too.
fn bool_or_none_guard(x ?bool, ok bool) string {
	if x == none || !ok {
		return 'skipped'
	}
	return if x { 'true' } else { 'false' }
}

fn int_or_none_guard(x ?int, ok bool) int {
	if none == x || ok {
		return -1
	}
	return x + 10
}

fn nested_or_none_guard(x ?int, a bool, b bool) ?int {
	if (x == none || a) || b {
		return none
	}
	return x
}

fn test_or_none_guard_unwraps_reads() {
	assert bool_or_none_guard(false, true) == 'false'
	assert bool_or_none_guard(true, true) == 'true'
	assert bool_or_none_guard(none, true) == 'skipped'
	assert bool_or_none_guard(false, false) == 'skipped'
	assert int_or_none_guard(5, false) == 15
	assert int_or_none_guard(none, false) == -1
	assert int_or_none_guard(5, true) == -1
	assert nested_or_none_guard(7, false, false) == ?int(7)
	assert nested_or_none_guard(none, false, false) == none
	assert nested_or_none_guard(7, true, false) == none
}
