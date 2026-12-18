module crdt

fn test_orswot_initial_state_and_identity() {
	s := new_orswot[string]()
	assert s.id().len > 0
	assert s.len() == 0
	assert s.is_empty()
	assert s.lookup('x') == false
	assert s.contains('x') == false
	assert s.elements().len == 0
	assert s.dots('x').len == 0

	named := new_orswot_with_id[string]('node_a')
	assert named.id() == 'node_a'
	assert named == new_orswot[string]()
}

fn test_orswot_add_lookup_remove_readd() {
	mut s := new_orswot_with_id[string]('node_a')
	first := s.add('item')
	assert first == new_dot('node_a', 1)
	assert s.lookup('item')
	assert s.contains('item')
	assert s.len() == 1
	assert !s.is_empty()
	assert s.elements() == ['item']
	assert s.dots('item') == [new_dot('node_a', 1)]

	s.remove('item')
	assert !s.lookup('item')
	assert s.len() == 0
	assert s.is_empty()
	assert s.elements().len == 0
	assert s.dots('item').len == 0

	// Removing a missing element is a no-op.
	s.remove('missing')
	assert s.is_empty()

	// Re-adding after a removal gets a fresh dot and is not blocked by the old one.
	second := s.add('item')
	assert second == new_dot('node_a', 2)
	assert s.lookup('item')
	assert s.dots('item') == [new_dot('node_a', 2)]
}

fn test_orswot_add_with_dot_guards() {
	mut s := new_orswot_with_id[string]('node_a')
	assert !s.add_with_dot('item', new_dot('node_a', 0))
	assert !s.lookup('item')
	assert s.is_empty()

	dot := new_dot('node_b', 3)
	assert s.add_with_dot('item', dot)
	assert !s.add_with_dot('item', dot)
	assert s.lookup('item')
	assert s.dots('item') == [dot]

	// Removing then replaying the old dot must not resurrect the element.
	s.remove('item')
	assert !s.add_with_dot('item', dot)
	assert !s.lookup('item')
	assert s.is_empty()
}

fn test_orswot_observed_remove_does_not_resurrect() {
	mut a := new_orswot_with_id[string]('node_a')
	mut b := new_orswot_with_id[string]('node_b')
	a.add('doc')
	b.merge(&a)
	assert b.lookup('doc')

	b.remove('doc')
	assert !b.lookup('doc')
	a.merge(&b)
	b.merge(&a)
	assert !a.lookup('doc')
	assert !b.lookup('doc')
	assert a == b
	assert a.len() == 0
}

fn test_orswot_concurrent_add_wins_over_observed_remove() {
	mut a := new_orswot_with_id[string]('node_a')
	mut b := new_orswot_with_id[string]('node_b')
	a.add('doc')
	b.merge(&a)

	// B removes the observed dot while A adds a new dot without seeing B's removal.
	b.remove('doc')
	dot2 := a.add('doc')
	assert dot2 == new_dot('node_a', 2)
	assert a.lookup('doc')
	assert !b.lookup('doc')

	mut ab := a
	ab.merge(&b)
	mut ba := b
	ba.merge(&a)
	assert ab.lookup('doc')
	assert ba.lookup('doc')
	assert ab == ba
	assert ab.dots('doc') == [dot2]
	assert ba.dots('doc') == [dot2]
}

fn test_orswot_concurrent_adds_have_multiple_dots() {
	mut a := new_orswot_with_id[string]('node_a')
	mut b := new_orswot_with_id[string]('node_b')
	dot_a := a.add('shared')
	dot_b := b.add('shared')
	assert a.dots('shared') == [dot_a]
	assert b.dots('shared') == [dot_b]

	a.merge(&b)
	assert a.lookup('shared')
	assert a.dots('shared') == [new_dot('node_a', 1), new_dot('node_b', 1)]

	// Removing the element on one replica removes every observed dot after merge.
	a.remove('shared')
	b.merge(&a)
	assert !a.lookup('shared')
	assert !b.lookup('shared')
	assert b.dots('shared').len == 0
}

fn test_orswot_merge_laws_and_multi_replica() {
	mut a := new_orswot_with_id[string]('node_a')
	mut b := new_orswot_with_id[string]('node_b')
	mut c := new_orswot_with_id[string]('node_c')
	a.add('alpha')
	a.add('shared')
	b.add('beta')
	b.add('shared')
	c.add('gamma')

	mut ab := a
	ab.merge(&b)
	mut ba := b
	ba.merge(&a)
	assert ab == ba
	assert ab.len() == 3

	mut abc := ab
	abc.merge(&c)
	mut bc := b
	bc.merge(&c)
	mut a_bc := a
	a_bc.merge(&bc)
	assert abc == a_bc
	assert abc.lookup('alpha')
	assert abc.lookup('beta')
	assert abc.lookup('gamma')
	assert abc.lookup('shared')

	// Merging is idempotent, including merging a replica with itself.
	mut idempotent := abc
	idempotent.merge(&c)
	idempotent.merge(&idempotent)
	assert idempotent == abc
}

fn test_orswot_generic_int_elements_and_merge_order() {
	mut a := new_orswot_with_id[int]('node_a')
	mut b := new_orswot_with_id[int]('node_b')
	a.add(1)
	a.add(2)
	b.add(2)
	b.add(3)

	mut left := a
	left.merge(&b)
	mut right := b
	right.merge(&a)
	assert left == right
	assert left.len() == 3
	assert left.lookup(1) && left.lookup(2) && left.lookup(3)
	assert left.dots(2) == [new_dot('node_a', 2), new_dot('node_b', 1)]
	assert left.elements().len == 3
}

fn test_orswot_stale_merge_keeps_removed_and_readded_state() {
	mut a := new_orswot_with_id[string]('node_a')
	a.add('x')
	stale := a
	a.remove('x')
	dot2 := a.add('x')
	assert a.dots('x') == [dot2]
	a.merge(&stale)
	assert a.lookup('x')
	assert a.dots('x') == [dot2]
	assert !a.add_with_dot('x', new_dot('node_a', 1))
}
