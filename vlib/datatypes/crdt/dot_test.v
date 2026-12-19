module crdt

fn test_dot_initial_fields() {
	dot := new_dot('node_a', 1)
	assert dot.actor == 'node_a'
	assert dot.counter == 1
	literal := Dot{
		actor:   'node_b'
		counter: 42
	}
	assert literal.actor == 'node_b'
	assert literal.counter == 42
	empty_actor := new_dot('', 0)
	assert empty_actor.actor == ''
	assert empty_actor.counter == 0
}

fn test_dot_equality() {
	a := new_dot('node_a', 1)
	same := new_dot('node_a', 1)
	different_counter := new_dot('node_a', 2)
	different_actor := new_dot('node_b', 1)

	assert a == same
	assert same == a
	assert a != different_counter
	assert a != different_actor
	assert different_counter != different_actor
	assert a == Dot{
		actor:   'node_a'
		counter: 1
	}
}

fn test_dot_next() {
	first := new_dot('node_a', 1)
	second := first.next() or { panic('next failed') }
	assert second.actor == 'node_a'
	assert second.counter == 2
	assert second == new_dot('node_a', 2)
	// next does not mutate the original dot.
	assert first.counter == 1

	third := second.next() or { panic('next failed') }
	assert third.counter == 3
	assert third != second
}

fn test_dot_next_exhaustion() {
	last := new_dot('node_a', max_u64)
	if _ := last.next() {
		assert false, 'next on max_u64 must fail'
	} else {
		assert err.msg() == 'crdt: Dot counter exhausted for actor node_a'
	}
	assert last.counter == max_u64
}
