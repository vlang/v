fn test_if_guard_ignores_out_of_scope_homonym() {
	m := {
		'a': 1
		'b': 2
	}
	for k in ['x'] {
		h := k + '!'
		assert h == 'x!'
	}
	// `h` below is a fresh guard binding of type `int`; the out-of-scope
	// `string h` from the loop above must not leak into the if-value type.
	n := if h := m['a'] {
		h
	} else {
		m['b'] or { -1 }
	}
	assert n == 1
	p := if h := m['missing'] {
		h
	} else {
		m['b'] or { -1 }
	}
	assert p == 2
}

fn test_nested_if_guard_with_out_of_scope_homonym() {
	m := {
		'a': 1
		'b': 2
	}
	for k in ['x'] {
		h := k + '!'
		assert h == 'x!'
	}
	q := if h := m['a'] {
		if g := m['b'] {
			g * 10
		} else {
			-1
		}
	} else {
		-1
	}
	assert q == 20
}

fn test_channel_receive_if_guard_with_out_of_scope_homonym() {
	ch := chan int{cap: 1}
	ch <- 4
	for k in ['x'] {
		h := k
		assert h == 'x'
	}
	r := if h := <-ch { h + 1 } else { 0 }
	assert r == 5
	ch.close()
	s := if h := <-ch { h + 1 } else { 0 }
	assert s == 0
}

fn test_map_if_guard_infix_with_out_of_scope_homonym() {
	m := {
		'a': 4
	}
	for k in ['x'] {
		h := k
		assert h == 'x'
	}
	r := if h := m['a'] { h * 2 + 1 } else { 0 }
	assert r == 9
	f := {
		'a': 1.5
	}
	s := if h := f['a'] { h + 0.5 } else { 0.0 }
	assert s == 2.0
}
