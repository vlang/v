// A branch-tail prequery must not reuse a global function type for a local guard.
fn guard_tail_memo_shadow(n int) int {
	return n + 1
}

fn guard_tail_memo_option(n int) ?int {
	if n == 0 {
		return none
	}
	return n
}

fn guard_tail_memo_result(n int) !int {
	if n == 0 {
		return error('zero')
	}
	return n
}

fn guard_tail_memo_option_address(n int) ?&int {
	return if mut guard_tail_memo_shadow := guard_tail_memo_option(n) {
		p := &guard_tail_memo_shadow
		guard_tail_memo_shadow += 10
		p
	} else {
		none
	}
}

fn guard_tail_memo_result_address(n int) &int {
	return if mut guard_tail_memo_shadow := guard_tail_memo_result(n) {
		p := &guard_tail_memo_shadow
		guard_tail_memo_shadow += 20
		p
	} else {
		&int(unsafe { nil })
	}
}

fn test_returned_guard_body_memo_shadow() {
	a := guard_tail_memo_option_address(1) or { panic('expected a value') }
	b := guard_tail_memo_result_address(2)
	assert *a == 11
	assert *b == 22
	assert isnil(guard_tail_memo_result_address(0))
	if _ := guard_tail_memo_option_address(0) {
		assert false
	}
	assert guard_tail_memo_shadow(7) == 8
}
