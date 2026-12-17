module crdt

fn delta_state(counter &DeltaGCounter) map[string]int {
	mut probe := new_delta_gcounter_with_id('state_probe')
	probe.merge(counter)
	return probe.take_delta()
}

fn test_delta_gcounter_initial_state() {
	mut counter := new_delta_gcounter()
	assert counter.id() != ''
	assert counter.value() == 0
	assert counter.take_delta().len == 0
	assert counter.take_delta().len == 0

	mut other := new_delta_gcounter()
	assert other.id() != counter.id()

	mut named := new_delta_gcounter_with_id('node_a')
	assert named.id() == 'node_a'
	assert named.value() == 0
	assert named.take_delta().len == 0
}

fn test_delta_gcounter_increment_and_take_delta() {
	mut counter := new_delta_gcounter_with_id('node_a')

	counter.increment()
	assert counter.value() == 1
	first := counter.take_delta()
	assert first == {
		'node_a': 1
	}
	assert counter.take_delta().len == 0

	counter.increment_value(4)
	assert counter.value() == 5
	// A delta carries the latest absolute replica counter, not the increment size.
	second := counter.take_delta()
	assert second == {
		'node_a': 5
	}
	assert counter.take_delta().len == 0

	// Zero increments are no-ops and do not queue a delta.
	counter.increment_value(0)
	assert counter.value() == 5
	assert counter.take_delta().len == 0
}

fn test_delta_gcounter_merge_delta_and_idempotency() {
	mut source := new_delta_gcounter_with_id('node_a')
	source.increment_value(3)
	delta := source.take_delta()
	assert delta == {
		'node_a': 3
	}

	mut peer := new_delta_gcounter_with_id('node_b')
	peer.merge_delta(delta)
	assert peer.value() == 3
	// Applied changes are queued so a peer can forward them.
	assert peer.take_delta() == {
		'node_a': 3
	}

	// Repeated and stale deltas are idempotent and do not queue new changes.
	peer.merge_delta(delta)
	peer.merge_delta({
		'node_a': 2
	})
	assert peer.value() == 3
	assert peer.take_delta().len == 0

	peer.increment_value(2)
	assert peer.value() == 5
	reply := peer.take_delta()
	assert reply == {
		'node_b': 2
	}

	source.merge_delta(reply)
	assert source.value() == 5
	assert source.take_delta() == {
		'node_b': 2
	}

	// Mutating the caller's map after merging does not change counter state.
	mut mutable_delta := {
		'node_a': 10
	}
	mut receiver := new_delta_gcounter_with_id('node_c')
	receiver.merge_delta(mutable_delta)
	mutable_delta['node_a'] = 99
	assert receiver.value() == 10
	receiver.merge_delta({
		'node_a': 8
		'node_b': 1
	})
	assert receiver.value() == 11
}

fn test_delta_gcounter_merge_delta_out_of_order_replicas() {
	mut counter := new_delta_gcounter_with_id('local')
	counter.merge_delta({
		'node_a': 5
		'node_b': 4
	})
	counter.merge_delta({
		'node_a': 3
		'node_b': 4
	})
	counter.merge_delta({
		'node_c': 2
	})
	assert counter.value() == 11
	assert counter.take_delta() == {
		'node_a': 5
		'node_b': 4
		'node_c': 2
	}
	assert counter.take_delta().len == 0

	// A delta already reflected in the state is ignored without becoming pending.
	counter.merge_delta({
		'node_a': 5
	})
	assert counter.value() == 11
	assert counter.take_delta().len == 0
}

fn test_delta_gcounter_full_merge_laws() {
	mut a := new_delta_gcounter_with_id('node_a')
	mut b := new_delta_gcounter_with_id('node_b')
	mut c := new_delta_gcounter_with_id('node_c')
	a.increment_value(3)
	b.increment_value(5)
	c.increment_value(7)
	_ := a.take_delta()
	_ := b.take_delta()
	_ := c.take_delta()

	mut ab := a
	ab.merge(&b)
	mut ba := b
	ba.merge(&a)
	assert delta_state(&ab) == delta_state(&ba)
	assert delta_state(&ab) == {
		'node_a': 3
		'node_b': 5
	}
	assert ab.take_delta() == {
		'node_b': 5
	}
	assert ba.take_delta() == {
		'node_a': 3
	}

	// Re-merging a known state is a no-op.
	ab.merge(&b)
	assert ab.take_delta().len == 0

	// Associativity: (a merge b) merge c == a merge (b merge c).
	mut bc := b
	bc.merge(&c)
	mut left := a
	left.merge(&b)
	left.merge(&c)
	mut right := a
	right.merge(&bc)
	assert delta_state(&left) == delta_state(&right)
	assert delta_state(&left) == {
		'node_a': 3
		'node_b': 5
		'node_c': 7
	}

	// Idempotency: merging the same state leaves state and pending delta unchanged.
	mut idempotent := a
	idempotent.merge(&b)
	_ := idempotent.take_delta()
	idempotent.merge(&b)
	idempotent.merge(&b)
	assert delta_state(&idempotent) == {
		'node_a': 3
		'node_b': 5
	}
	assert idempotent.take_delta().len == 0

	// Sources are not mutated by merges.
	assert delta_state(&a) == {
		'node_a': 3
	}
	assert delta_state(&b) == {
		'node_b': 5
	}
	assert delta_state(&c) == {
		'node_c': 7
	}
}

fn test_delta_gcounter_merge_queues_changed_entries_and_copies_state() {
	mut source := new_delta_gcounter_with_id('node_a')
	source.increment_value(4)
	_ := source.take_delta()

	mut receiver := new_delta_gcounter_with_id('node_b')
	receiver.merge(&source)
	assert receiver.value() == 4
	assert receiver.take_delta() == {
		'node_a': 4
	}

	// Merge copies values instead of aliasing the source maps.
	source.increment_value(6)
	assert receiver.value() == 4
	assert source.value() == 10
	assert receiver.take_delta().len == 0

	// Merging an empty counter changes nothing.
	mut empty := new_delta_gcounter_with_id('empty')
	receiver.merge(&empty)
	assert receiver.value() == 4
	assert receiver.take_delta().len == 0
}

fn test_delta_gcounter_delta_forwarding() {
	mut a := new_delta_gcounter_with_id('node_a')
	mut b := new_delta_gcounter_with_id('node_b')
	mut c := new_delta_gcounter_with_id('node_c')

	a.increment_value(4)
	b.increment_value(1)

	// B absorbs A's local delta, then takes both changes for C.
	a.merge_delta(b.take_delta())
	assert a.value() == 5
	forwarded := a.take_delta()
	assert forwarded == {
		'node_a': 4
		'node_b': 1
	}
	c.merge_delta(forwarded)
	assert c.value() == 5
	assert c.take_delta() == {
		'node_a': 4
		'node_b': 1
	}

	// Forwarding is idempotent in any order.
	c.merge_delta({
		'node_b': 1
	})
	c.merge_delta({
		'node_a': 4
	})
	assert c.value() == 5
	assert c.take_delta().len == 0

	b.merge_delta({
		'node_c': 2
	})
	c.merge_delta(b.take_delta())
	assert c.value() == 7
}

fn test_delta_gcounter_same_identity_merge_takes_max() {
	mut first := new_delta_gcounter_with_id('shared')
	mut second := new_delta_gcounter_with_id('shared')
	first.increment_value(2)
	second.increment_value(3)

	first.merge(&second)
	assert first.value() == 3
	assert first.take_delta() == {
		'shared': 3
	}

	// Local increments continue from the merged maximum, and deltas stay absolute.
	first.increment()
	assert first.value() == 4
	assert first.take_delta() == {
		'shared': 4
	}

	// The merged-away counter is unchanged.
	assert second.value() == 3
}

fn test_delta_gcounter_delta_copies_pending_map() {
	mut counter := new_delta_gcounter_with_id('node_a')
	counter.increment_value(2)
	mut delta := counter.take_delta()
	assert delta == {
		'node_a': 2
	}
	delta['node_a'] = 50
	delta['node_b'] = 7
	assert counter.value() == 2
	counter.merge_delta({
		'node_a': 3
	})
	assert counter.value() == 3
}

fn test_delta_gcounter_copies_do_not_alias_maps() {
	mut original := new_delta_gcounter_with_id('node_a')
	original.increment_value(1)

	mut copy := original
	copy.increment_value(2)
	assert original.value() == 1
	assert copy.value() == 3
	assert original.take_delta() == {
		'node_a': 1
	}
	assert copy.take_delta() == {
		'node_a': 3
	}

	mut pending_source := new_delta_gcounter_with_id('node_b')
	pending_source.increment_value(4)
	mut pending_copy := pending_source
	_ := pending_copy.take_delta()
	assert pending_copy.take_delta().len == 0
	assert pending_source.take_delta() == {
		'node_b': 4
	}
}

fn test_delta_gcounter_rejects_negative_increment() {
	mut counter := new_delta_gcounter_with_id('node_a')
	counter.increment_value(2)
	_ := counter.take_delta()
	defer {
		message := recover() or { panic('expected negative increment panic') }
		assert message == 'cannot decrement a DeltaGCounter'
		assert counter.value() == 2
		assert counter.take_delta().len == 0
	}
	counter.increment_value(-1)
}

fn test_delta_gcounter_rejects_negative_delta() {
	mut counter := new_delta_gcounter_with_id('node_a')
	counter.increment_value(3)
	_ := counter.take_delta()
	defer {
		message := recover() or { panic('expected negative delta panic') }
		assert message == 'cannot merge negative DeltaGCounter delta'
		assert counter.value() == 3
		assert counter.take_delta().len == 0
	}
	counter.merge_delta({
		'node_b': 2
		'node_c': -1
	})
}

fn test_delta_gcounter_counter_overflow() {
	mut counter := new_delta_gcounter_with_id('node_a')
	counter.merge_delta({
		'node_a': max_int
	})
	_ := counter.take_delta()
	defer {
		message := recover() or { panic('expected counter overflow panic') }
		assert message == 'crdt: DeltaGCounter counter overflow for replica node_a'
		assert counter.value() == max_int
		assert counter.take_delta().len == 0
	}
	counter.increment()
}
