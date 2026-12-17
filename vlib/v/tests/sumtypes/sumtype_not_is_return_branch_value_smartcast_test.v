type GuardVal = map[string]int | string

fn guard_if_len(params GuardVal, cond bool) int {
	n := if cond {
		if params !is map[string]int {
			return -1
		}
		params.len
	} else {
		-2
	}
	return n
}

fn guard_match_len(params GuardVal, k int) int {
	n := match k {
		1 {
			if params !is map[string]int {
				return -1
			}
			params.len
		}
		else {
			-2
		}
	}
	return n
}

fn guard_if_index(params GuardVal, cond bool) int {
	n := if cond {
		if params !is map[string]int {
			return -1
		}
		params['a'] or { 0 }
	} else {
		-2
	}
	return n
}

fn guard_if_in(params GuardVal, cond bool) bool {
	found := if cond {
		if params !is map[string]int {
			return false
		}
		'a' in params
	} else {
		false
	}
	return found
}

fn assert_if_len(params GuardVal) int {
	n := if params.str().len > 0 {
		assert params is map[string]int
		params.len
	} else {
		-2
	}
	return n
}

fn guard_then_else_branch(params GuardVal, cond bool) int {
	n := if cond {
		if params !is map[string]int {
			return -1
		}
		params.len
	} else {
		if params is string { params.len * 10 } else { -2 }
	}
	return n
}

fn guard_then_reassign(params GuardVal, cond bool) string {
	mut p := params
	s := if cond {
		if p !is map[string]int {
			return 'early'
		}
		p = GuardVal('changed')
		p.str()
	} else {
		''
	}
	return s
}

fn guard_reassign_guard(params GuardVal, cond bool) int {
	mut p := params
	n := if cond {
		if p !is map[string]int {
			return -1
		}
		p = GuardVal('abcde')
		if p !is string {
			return -3
		}
		p.len
	} else {
		-2
	}
	return n
}

fn guard_nested_reassign_guard(params GuardVal, cond bool) string {
	mut p := params
	s := if cond {
		if p !is map[string]int {
			return 'early'
		}
		if cond {
			p = GuardVal('changed')
			if p !is string {
				return 'x'
			}
		}
		'${p}'
	} else {
		''
	}
	return s
}

fn reassign_then_guard(params GuardVal, cond bool) int {
	mut p := params
	n := if cond {
		p = GuardVal({
			'x': 1
		})
		if p !is map[string]int {
			return -1
		}
		p.len
	} else {
		-2
	}
	return n
}

fn outer_smartcast_after_nested_reassign(q GuardVal, params GuardVal, cond bool, reassign bool) int {
	mut p := params
	if q is map[string]int {
		n := if cond {
			if p !is map[string]int {
				return -1
			}
			if reassign {
				p = GuardVal('changed')
				1
			} else {
				2
			}
		} else {
			if 'b' in q { 7 } else { 0 }
		}
		return n * 100 + q.len + q['b'] or { 0 }
	}
	return 0
}

fn test_not_is_return_guard_smartcasts_branch_value() {
	m := GuardVal({
		'a': 1
		'b': 2
		'c': 3
	})
	s := GuardVal('xyzw')
	assert guard_if_len(m, true) == 3
	assert guard_if_len(s, true) == -1
	assert guard_if_len(m, false) == -2
	assert guard_match_len(m, 1) == 3
	assert guard_match_len(s, 1) == -1
	assert guard_if_index(m, true) == 1
	assert guard_if_index(s, true) == -1
	assert guard_if_in(m, true)
	assert !guard_if_in(s, true)
	assert assert_if_len(m) == 3
	assert guard_then_else_branch(m, true) == 3
	assert guard_then_else_branch(s, false) == 40
	assert guard_then_reassign(m, true) == "GuardVal('changed')"
	assert reassign_then_guard(s, true) == 1
	assert guard_reassign_guard(m, true) == 5
	assert guard_nested_reassign_guard(m, true) == "GuardVal('changed')"
	q := GuardVal({
		'a': 1
		'b': 20
	})
	assert outer_smartcast_after_nested_reassign(q, m, true, true) == 122
	assert outer_smartcast_after_nested_reassign(q, m, true, false) == 222
	assert outer_smartcast_after_nested_reassign(q, m, false, true) == 722
	assert outer_smartcast_after_nested_reassign(q, s, true, true) == -1
}
