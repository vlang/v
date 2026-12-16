module crdt

fn merge_vclocks_in_order(clocks []VClock) VClock {
	mut result := new_vclock()
	for clock in clocks {
		result.merge(&clock)
	}
	return result
}

fn test_vclock_initial_state() {
	mut clock := new_vclock()
	assert clock.len() == 0
	assert clock.get('node_a') == 0
	assert clock.replicas().len == 0
	assert clock == new_vclock()
	assert !clock.happens_before(&clock)
	assert !clock.happens_after(&clock)
	assert !clock.concurrent_with(&clock)
}

fn test_vclock_increment_get_and_set() {
	mut clock := new_vclock()
	assert clock.increment('node_a') == 1
	assert clock.increment('node_a') == 2
	assert clock.increment('node_b') == 1
	assert clock.len() == 2
	assert clock.get('node_a') == 2
	assert clock.get('node_b') == 1
	assert clock.get('missing') == 0
	assert clock.replicas() == ['node_a', 'node_b']

	mut replicas := clock.replicas()
	replicas[0] = 'changed'
	assert clock.replicas() == ['node_a', 'node_b']

	clock.set('node_c', 7)
	assert clock.get('node_c') == 7
	clock.set('node_c', 3)
	assert clock.get('node_c') == 3
	clock.set('node_c', 0)
	assert clock.get('node_c') == 0
	assert clock.len() == 2
	assert 'node_c' !in clock.replicas()
}

fn test_vclock_replica_order_does_not_affect_equality() {
	mut a := new_vclock()
	a.set('node_a', 2)
	a.set('node_b', 1)

	mut b := new_vclock()
	b.set('node_b', 1)
	b.set('node_a', 2)

	assert a == b
	b.increment('node_a')
	assert (a == b) == false
	b.set('node_a', 2)
	assert a == b
}

fn test_vclock_merge_takes_per_replica_maximum() {
	mut a := new_vclock()
	a.set('node_a', 3)
	a.set('node_b', 1)

	mut b := new_vclock()
	b.set('node_a', 2)
	b.set('node_b', 4)
	b.set('node_c', 5)

	mut merged := a
	merged.merge(&b)
	assert merged.get('node_a') == 3
	assert merged.get('node_b') == 4
	assert merged.get('node_c') == 5
	assert merged.len() == 3
	assert a.get('node_c') == 0
	assert b.get('node_a') == 2
	assert b.get('node_b') == 4

	// Merging is idempotent and does not change an already merged clock.
	merged.merge(&b)
	assert merged.len() == 3
	assert merged.get('node_b') == 4
}

fn test_vclock_merge_commutative_associative_and_order_independent() {
	mut a := new_vclock()
	a.set('node_a', 1)
	a.set('node_b', 5)

	mut b := new_vclock()
	b.set('node_a', 4)
	b.set('node_b', 2)
	b.set('node_c', 3)

	mut c := new_vclock()
	c.set('node_a', 2)
	c.set('node_c', 6)
	c.set('node_d', 1)

	mut ab := a
	ab.merge(&b)
	mut ba := b
	ba.merge(&a)
	assert ab == ba

	mut left := a
	left.merge(&b)
	left.merge(&c)
	mut right := b
	right.merge(&c)
	right.merge(&a)
	assert left == right

	clocks := [a, b, c]
	orders := [
		[0, 1, 2],
		[0, 2, 1],
		[1, 0, 2],
		[1, 2, 0],
		[2, 0, 1],
		[2, 1, 0],
	]
	for order in orders {
		mut ordered := []VClock{cap: order.len}
		for index in order {
			ordered << clocks[index]
		}
		mut merged := merge_vclocks_in_order(ordered)
		assert merged.get('node_a') == 4
		assert merged.get('node_b') == 5
		assert merged.get('node_c') == 6
		assert merged.get('node_d') == 1
		assert merged.len() == 4
	}
}

fn test_vclock_causal_relations() {
	mut empty := new_vclock()
	mut parent := new_vclock()
	parent.set('node_a', 1)
	mut child := new_vclock()
	child.set('node_a', 1)
	child.set('node_b', 1)
	mut same := new_vclock()
	same.set('node_a', 1)
	same.set('node_b', 1)

	// The empty clock precedes any nonempty clock, but is not concurrent with it.
	assert empty.happens_before(&parent)
	assert !parent.happens_before(&empty)
	assert !empty.concurrent_with(&parent)
	assert parent.happens_after(&empty)
	assert !parent.concurrent_with(&empty)

	// A vector clock with every counter less than or equal and one strictly less precedes.
	assert parent.happens_before(&child)
	assert child.happens_after(&parent)
	assert !child.happens_before(&parent)
	assert !parent.happens_after(&child)
	assert !parent.concurrent_with(&child)

	// Identical clocks are equal, not causally ordered and not concurrent.
	assert child == same
	assert !child.happens_before(&same)
	assert !child.happens_after(&same)
	assert !child.concurrent_with(&same)
}

fn test_vclock_concurrent_clocks_and_merge() {
	mut left := new_vclock()
	left.set('node_a', 2)
	left.set('node_b', 1)

	mut right := new_vclock()
	right.set('node_a', 1)
	right.set('node_b', 2)

	assert left.concurrent_with(&right)
	assert right.concurrent_with(&left)
	assert !left.happens_before(&right)
	assert !right.happens_before(&left)
	assert !left.happens_after(&right)
	assert !right.happens_after(&left)

	// Disjoint replicas are concurrent as well.
	mut other := new_vclock()
	other.set('node_c', 1)
	assert left.concurrent_with(&other)

	mut merged_left := left
	merged_left.merge(&right)
	mut merged_right := right
	merged_right.merge(&left)
	assert merged_left == merged_right
	assert merged_left.get('node_a') == 2
	assert merged_left.get('node_b') == 2
	assert left.happens_before(&merged_left)
	assert right.happens_before(&merged_left)
	assert !left.concurrent_with(&merged_left)
}

fn test_vclock_counter_exhaustion() {
	mut clock := new_vclock()
	clock.set('node_a', max_u64)
	defer {
		message := recover() or { panic('expected counter exhaustion') }
		assert message == 'crdt: VClock counter exhausted for replica node_a'
		assert clock.get('node_a') == max_u64
	}
	clock.increment('node_a')
}
