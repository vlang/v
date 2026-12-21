module crdt

fn delta_pn_state(counter &DeltaPNCounter) (map[string]int, map[string]int) {
	mut probe := new_delta_pncounter_with_id('state_probe')
	probe.merge(counter)
	return probe.take_delta()
}

fn test_delta_pncounter_initial_state() {
	mut counter := new_delta_pncounter()
	assert counter.id() != ''
	assert counter.value() == 0
	empty_positive, empty_negative := counter.take_delta()
	assert empty_positive.len == 0 && empty_negative.len == 0
	again_positive, again_negative := counter.take_delta()
	assert again_positive.len == 0 && again_negative.len == 0

	mut other := new_delta_pncounter()
	assert other.id() != counter.id()

	mut named := new_delta_pncounter_with_id('node_a')
	assert named.id() == 'node_a'
	assert named.value() == 0
	named_positive, named_negative := named.take_delta()
	assert named_positive.len == 0 && named_negative.len == 0
}

fn test_delta_pncounter_increment_decrement_and_take_delta() {
	mut counter := new_delta_pncounter_with_id('node_a')

	counter.increment()
	assert counter.value() == 1
	positive, negative := counter.take_delta()
	assert positive == {
		'node_a': 1
	}
	assert negative.len == 0
	cleared_positive, cleared_negative := counter.take_delta()
	assert cleared_positive.len == 0 && cleared_negative.len == 0

	counter.increment_value(4)
	assert counter.value() == 5
	positive2, negative2 := counter.take_delta()
	// A delta carries the latest absolute replica counter, not the increment size.
	assert positive2 == {
		'node_a': 5
	}
	assert negative2.len == 0

	counter.decrement()
	assert counter.value() == 4
	positive3, negative3 := counter.take_delta()
	assert positive3.len == 0
	assert negative3 == {
		'node_a': 1
	}

	counter.decrement_value(3)
	assert counter.value() == 1
	positive4, negative4 := counter.take_delta()
	assert positive4.len == 0
	assert negative4 == {
		'node_a': 4
	}

	// Zero updates are no-ops and do not queue deltas.
	counter.increment_value(0)
	counter.decrement_value(0)
	assert counter.value() == 1
	zero_positive, zero_negative := counter.take_delta()
	assert zero_positive.len == 0 && zero_negative.len == 0

	counter.decrement_value(5)
	assert counter.value() == -4
}

fn test_delta_pncounter_merge_delta_and_idempotency() {
	mut source := new_delta_pncounter_with_id('node_a')
	source.increment_value(5)
	source.decrement_value(2)
	assert source.value() == 3
	positive_delta, negative_delta := source.take_delta()
	assert positive_delta == {
		'node_a': 5
	}
	assert negative_delta == {
		'node_a': 2
	}

	mut peer := new_delta_pncounter_with_id('node_b')
	peer.merge_delta(positive_delta, negative_delta)
	assert peer.value() == 3
	// Applied changes are queued so a peer can forward them.
	forwarded_positive, forwarded_negative := peer.take_delta()
	assert forwarded_positive == {
		'node_a': 5
	}
	assert forwarded_negative == {
		'node_a': 2
	}

	// Repeated and stale deltas are idempotent and do not queue new changes.
	peer.merge_delta(positive_delta, negative_delta)
	peer.merge_delta({
		'node_a': 4
	}, {
		'node_a': 1
	})
	assert peer.value() == 3
	stale_positive, stale_negative := peer.take_delta()
	assert stale_positive.len == 0 && stale_negative.len == 0

	peer.increment_value(3)
	peer.decrement()
	assert peer.value() == 5
	reply_positive, reply_negative := peer.take_delta()
	assert reply_positive == {
		'node_b': 3
	}
	assert reply_negative == {
		'node_b': 1
	}

	source.merge_delta(reply_positive, reply_negative)
	assert source.value() == 5
	source_positive, source_negative := source.take_delta()
	assert source_positive == {
		'node_b': 3
	}
	assert source_negative == {
		'node_b': 1
	}

	// Mutating the caller's maps after merging does not change counter state.
	mut mutable_positive := {
		'node_a': 10
	}
	mut mutable_negative := {
		'node_a': 4
	}
	mut receiver := new_delta_pncounter_with_id('node_c')
	receiver.merge_delta(mutable_positive, mutable_negative)
	mutable_positive['node_a'] = 99
	mutable_negative['node_a'] = 99
	assert receiver.value() == 6
	receiver.merge_delta({
		'node_a': 8
		'node_b': 1
	}, {
		'node_b': 2
	})
	assert receiver.value() == 5
}

fn test_delta_pncounter_merge_delta_out_of_order_replicas() {
	mut counter := new_delta_pncounter_with_id('local')
	counter.merge_delta({
		'node_a': 5
		'node_b': 4
	}, {
		'node_a': 2
		'node_b': 1
	})
	counter.merge_delta({
		'node_a': 3
		'node_b': 4
	}, {
		'node_a': 1
	})
	counter.merge_delta({
		'node_c': 2
	}, {
		'node_c': 7
	})
	assert counter.value() == 1
	positive, negative := counter.take_delta()
	assert positive == {
		'node_a': 5
		'node_b': 4
		'node_c': 2
	}
	assert negative == {
		'node_a': 2
		'node_b': 1
		'node_c': 7
	}
	cleared_positive, cleared_negative := counter.take_delta()
	assert cleared_positive.len == 0 && cleared_negative.len == 0

	// A delta already reflected in the state is ignored without becoming pending.
	counter.merge_delta({
		'node_a': 5
	}, {
		'node_a': 2
	})
	assert counter.value() == 1
	ignored_positive, ignored_negative := counter.take_delta()
	assert ignored_positive.len == 0 && ignored_negative.len == 0

	counter.merge_delta({}, {})
	assert counter.value() == 1
	empty_positive, empty_negative := counter.take_delta()
	assert empty_positive.len == 0 && empty_negative.len == 0
}

fn test_delta_pncounter_full_merge_laws() {
	mut a := new_delta_pncounter_with_id('node_a')
	mut b := new_delta_pncounter_with_id('node_b')
	mut c := new_delta_pncounter_with_id('node_c')
	a.increment_value(3)
	a.decrement()
	b.increment_value(5)
	b.decrement_value(2)
	c.increment_value(7)
	c.decrement_value(4)
	_, _ := a.take_delta()
	_, _ := b.take_delta()
	_, _ := c.take_delta()

	mut ab := a
	ab.merge(&b)
	mut ba := b
	ba.merge(&a)
	ab_positive, ab_negative := delta_pn_state(&ab)
	ba_positive, ba_negative := delta_pn_state(&ba)
	assert ab_positive == ba_positive
	assert ab_negative == ba_negative
	assert ab_positive == {
		'node_a': 3
		'node_b': 5
	}
	assert ab_negative == {
		'node_a': 1
		'node_b': 2
	}
	assert ab.value() == 5
	queued_positive, queued_negative := ab.take_delta()
	assert queued_positive == {
		'node_b': 5
	}
	assert queued_negative == {
		'node_b': 2
	}
	reverse_positive, reverse_negative := ba.take_delta()
	assert reverse_positive == {
		'node_a': 3
	}
	assert reverse_negative == {
		'node_a': 1
	}

	// Re-merging a known state is a no-op.
	ab.merge(&b)
	known_positive, known_negative := ab.take_delta()
	assert known_positive.len == 0 && known_negative.len == 0

	// Associativity: (a merge b) merge c == a merge (b merge c).
	mut bc := b
	bc.merge(&c)
	mut left := a
	left.merge(&b)
	left.merge(&c)
	mut right := a
	right.merge(&bc)
	left_positive, left_negative := delta_pn_state(&left)
	right_positive, right_negative := delta_pn_state(&right)
	assert left_positive == right_positive
	assert left_negative == right_negative
	assert left_positive == {
		'node_a': 3
		'node_b': 5
		'node_c': 7
	}
	assert left_negative == {
		'node_a': 1
		'node_b': 2
		'node_c': 4
	}
	assert left.value() == 8

	// Idempotency: merging the same state leaves state and pending delta unchanged.
	mut idempotent := a
	idempotent.merge(&b)
	_, _ := idempotent.take_delta()
	idempotent.merge(&b)
	idempotent.merge(&b)
	idempotent_positive, idempotent_negative := delta_pn_state(&idempotent)
	assert idempotent_positive == {
		'node_a': 3
		'node_b': 5
	}
	assert idempotent_negative == {
		'node_a': 1
		'node_b': 2
	}
	empty_positive, empty_negative := idempotent.take_delta()
	assert empty_positive.len == 0 && empty_negative.len == 0

	// Sources are not mutated by merges.
	a_positive, a_negative := delta_pn_state(&a)
	assert a_positive == {
		'node_a': 3
	}
	assert a_negative == {
		'node_a': 1
	}
	b_positive, b_negative := delta_pn_state(&b)
	assert b_positive == {
		'node_b': 5
	}
	assert b_negative == {
		'node_b': 2
	}
	c_positive, c_negative := delta_pn_state(&c)
	assert c_positive == {
		'node_c': 7
	}
	assert c_negative == {
		'node_c': 4
	}
}

fn test_delta_pncounter_merge_queues_changed_entries_and_copies_state() {
	mut source := new_delta_pncounter_with_id('node_a')
	source.increment_value(4)
	source.decrement_value(2)
	_, _ := source.take_delta()

	mut receiver := new_delta_pncounter_with_id('node_b')
	receiver.merge(&source)
	assert receiver.value() == 2
	queued_positive, queued_negative := receiver.take_delta()
	assert queued_positive == {
		'node_a': 4
	}
	assert queued_negative == {
		'node_a': 2
	}

	// Merge copies values instead of aliasing the source maps.
	source.increment_value(6)
	source.decrement_value(1)
	assert receiver.value() == 2
	assert source.value() == 7
	unchanged_positive, unchanged_negative := receiver.take_delta()
	assert unchanged_positive.len == 0 && unchanged_negative.len == 0

	// Merging an empty counter changes nothing.
	mut empty := new_delta_pncounter_with_id('empty')
	receiver.merge(&empty)
	assert receiver.value() == 2
	empty_positive, empty_negative := receiver.take_delta()
	assert empty_positive.len == 0 && empty_negative.len == 0
}

fn test_delta_pncounter_delta_forwarding() {
	mut a := new_delta_pncounter_with_id('node_a')
	mut b := new_delta_pncounter_with_id('node_b')
	mut c := new_delta_pncounter_with_id('node_c')

	a.increment_value(4)
	a.decrement()
	b.increment_value(3)
	b.decrement_value(2)

	// A absorbs B's local delta, then takes both changes for C.
	b_positive, b_negative := b.take_delta()
	a.merge_delta(b_positive, b_negative)
	assert a.value() == 4
	forwarded_positive, forwarded_negative := a.take_delta()
	assert forwarded_positive == {
		'node_a': 4
		'node_b': 3
	}
	assert forwarded_negative == {
		'node_a': 1
		'node_b': 2
	}
	c.merge_delta(forwarded_positive, forwarded_negative)
	assert c.value() == 4
	c_positive, c_negative := c.take_delta()
	assert c_positive == {
		'node_a': 4
		'node_b': 3
	}
	assert c_negative == {
		'node_a': 1
		'node_b': 2
	}

	// Forwarding is idempotent in any order.
	c.merge_delta({
		'node_b': 3
	}, {
		'node_b': 2
	})
	c.merge_delta({
		'node_a': 4
	}, {
		'node_a': 1
	})
	assert c.value() == 4
	replayed_positive, replayed_negative := c.take_delta()
	assert replayed_positive.len == 0 && replayed_negative.len == 0

	c.increment_value(2)
	c.decrement_value(3)
	assert c.value() == 3
	c_local_positive, c_local_negative := c.take_delta()
	assert c_local_positive == {
		'node_c': 2
	}
	assert c_local_negative == {
		'node_c': 3
	}
	b.merge_delta(c_local_positive, c_local_negative)
	assert b.value() == 0
}

fn test_delta_pncounter_same_identity_merge_takes_max() {
	mut first := new_delta_pncounter_with_id('shared')
	mut second := new_delta_pncounter_with_id('shared')
	first.increment_value(2)
	first.decrement_value(5)
	second.increment_value(4)
	second.decrement_value(1)

	first.merge(&second)
	assert first.value() == -1
	merged_positive, merged_negative := first.take_delta()
	assert merged_positive == {
		'shared': 4
	}
	assert merged_negative == {
		'shared': 5
	}

	// Local updates continue from the merged maximum, and deltas stay absolute.
	first.increment()
	assert first.value() == 0
	local_positive, local_negative := first.take_delta()
	assert local_positive == {
		'shared': 5
	}
	assert local_negative.len == 0
	first.decrement()
	assert first.value() == -1
	next_positive, next_negative := first.take_delta()
	assert next_positive.len == 0
	assert next_negative == {
		'shared': 6
	}

	// The merged-away counter is unchanged.
	assert second.value() == 3
}

fn test_delta_pncounter_copies_do_not_alias_maps() {
	mut original := new_delta_pncounter_with_id('node_a')
	original.increment_value(1)
	original.decrement_value(1)
	_, _ := original.take_delta()

	mut copy := original
	copy.increment_value(2)
	copy.decrement_value(3)
	assert original.value() == 0
	assert copy.value() == -1
	original_positive, original_negative := original.take_delta()
	assert original_positive.len == 0 && original_negative.len == 0
	copy_positive, copy_negative := copy.take_delta()
	assert copy_positive == {
		'node_a': 3
	}
	assert copy_negative == {
		'node_a': 4
	}

	mut pending_source := new_delta_pncounter_with_id('node_b')
	pending_source.increment_value(4)
	pending_source.decrement_value(5)
	mut pending_copy := pending_source
	_, _ := pending_copy.take_delta()
	copied_positive, copied_negative := pending_copy.take_delta()
	assert copied_positive.len == 0 && copied_negative.len == 0
	source_positive, source_negative := pending_source.take_delta()
	assert source_positive == {
		'node_b': 4
	}
	assert source_negative == {
		'node_b': 5
	}
}

fn test_delta_pncounter_delta_copies_pending_maps() {
	mut counter := new_delta_pncounter_with_id('node_a')
	counter.increment_value(2)
	counter.decrement_value(1)
	mut positive, mut negative := counter.take_delta()
	assert positive == {
		'node_a': 2
	}
	assert negative == {
		'node_a': 1
	}
	positive['node_a'] = 50
	negative['node_a'] = 50
	positive['node_b'] = 7
	negative['node_b'] = 7
	assert counter.value() == 1
	counter.merge_delta({
		'node_a': 3
	}, {
		'node_a': 2
	})
	assert counter.value() == 1
}

fn test_delta_pncounter_rejects_negative_increment() {
	mut counter := new_delta_pncounter_with_id('node_a')
	counter.increment_value(2)
	counter.decrement_value(1)
	_, _ := counter.take_delta()
	defer {
		message := recover() or { panic('expected negative increment panic') }
		assert message == 'cannot increment a DeltaPNCounter by a negative value'
		assert counter.value() == 1
		positive, negative := counter.take_delta()
		assert positive.len == 0 && negative.len == 0
	}
	counter.increment_value(-1)
}

fn test_delta_pncounter_rejects_negative_decrement() {
	mut counter := new_delta_pncounter_with_id('node_a')
	counter.increment_value(2)
	counter.decrement_value(1)
	_, _ := counter.take_delta()
	defer {
		message := recover() or { panic('expected negative decrement panic') }
		assert message == 'cannot decrement by a negative value on a DeltaPNCounter'
		assert counter.value() == 1
		positive, negative := counter.take_delta()
		assert positive.len == 0 && negative.len == 0
	}
	counter.decrement_value(-1)
}

fn test_delta_pncounter_rejects_negative_delta() {
	mut counter := new_delta_pncounter_with_id('node_a')
	counter.increment_value(3)
	_, _ := counter.take_delta()
	defer {
		message := recover() or { panic('expected negative delta panic') }
		assert message == 'cannot merge negative DeltaPNCounter delta'
		assert counter.value() == 3
		positive, negative := counter.take_delta()
		assert positive.len == 0 && negative.len == 0
	}
	counter.merge_delta({
		'node_b': 10
	}, {
		'node_c': -1
	})
}

fn test_delta_pncounter_positive_overflow() {
	mut counter := new_delta_pncounter_with_id('node_a')
	counter.merge_delta({
		'node_a': max_int
	}, {})
	_, _ := counter.take_delta()
	defer {
		message := recover() or { panic('expected positive counter overflow panic') }
		assert message == 'crdt: DeltaPNCounter counter overflow for replica node_a'
		assert counter.value() == max_int
		positive, negative := counter.take_delta()
		assert positive.len == 0 && negative.len == 0
	}
	counter.increment()
}

fn test_delta_pncounter_negative_overflow() {
	mut counter := new_delta_pncounter_with_id('node_a')
	counter.merge_delta({}, {
		'node_a': max_int
	})
	_, _ := counter.take_delta()
	defer {
		message := recover() or { panic('expected negative counter overflow panic') }
		assert message == 'crdt: DeltaPNCounter counter overflow for replica node_a'
		assert counter.value() == -max_int
		positive, negative := counter.take_delta()
		assert positive.len == 0 && negative.len == 0
	}
	counter.decrement()
}
