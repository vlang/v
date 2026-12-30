module crdt

fn clone_or_multiset_for_test[T](src &ORMultiset[T]) ORMultiset[T] {
	mut copied := new_or_multiset_with_id[T](src.replica_id)
	copied.context.merge(&src.context)
	for elem, actors in src.entries {
		mut copied_actors := map[string]map[u64]u8{}
		for actor, counters in actors {
			mut copied_counters := map[u64]u8{}
			for counter, _ in counters {
				copied_counters[counter] = 1
			}
			copied_actors[actor] = copied_counters
		}
		copied.entries[elem] = copied_actors
	}
	return copied
}

fn test_or_multiset_initial_state_and_identity() {
	m := new_or_multiset[string]()
	assert m.id().len > 0
	assert m.len() == 0
	assert m.is_empty()
	assert m.count('x') == 0
	assert m.elements().len == 0
	assert m.dots('x').len == 0

	named := new_or_multiset_with_id[string]('node_a')
	assert named.id() == 'node_a'
	assert named == new_or_multiset[string]()
}

fn test_or_multiset_add_and_remove_count_occurrences() {
	mut m := new_or_multiset_with_id[string]('node_a')
	first := m.add('apple')
	second := m.add('apple')
	assert first == new_dot('node_a', 1)
	assert second == new_dot('node_a', 2)
	assert m.count('apple') == 2
	assert m.len() == 2
	assert !m.is_empty()
	assert m.dots('apple') == [new_dot('node_a', 1), new_dot('node_a', 2)]
	mut elements := m.elements()
	elements.sort()
	assert elements == ['apple', 'apple']

	assert m.remove('apple')
	assert m.count('apple') == 1
	assert m.dots('apple') == [new_dot('node_a', 2)]
	assert m.remove('apple')
	assert m.count('apple') == 0
	assert m.len() == 0
	assert m.is_empty()
	assert !m.remove('apple')
	assert !m.remove('missing')

	// Re-adding after removal gets a fresh dot.
	third := m.add('apple')
	assert third == new_dot('node_a', 3)
	assert m.count('apple') == 1
	assert m.dots('apple') == [new_dot('node_a', 3)]
}

fn test_or_multiset_add_with_dot_guards() {
	mut m := new_or_multiset_with_id[string]('node_a')
	assert !m.add_with_dot('item', new_dot('node_a', 0))
	assert m.count('item') == 0
	assert m.is_empty()

	assert m.add_with_dot('item', new_dot('node_b', 3))
	assert !m.add_with_dot('item', new_dot('node_b', 3))
	assert m.count('item') == 1
	assert m.dots('item') == [new_dot('node_b', 3)]

	// Removing then replaying an old dot must not resurrect or recount it.
	assert m.remove('item')
	assert !m.add_with_dot('item', new_dot('node_b', 3))
	assert m.count('item') == 0
	assert m.is_empty()
}

fn test_or_multiset_observed_remove_prevents_resurrection() {
	mut a := new_or_multiset_with_id[string]('node_a')
	mut b := new_or_multiset_with_id[string]('node_b')
	a.add('doc')
	a.add('doc')
	b.merge(&a)
	assert b.count('doc') == 2

	assert b.remove('doc')
	assert b.count('doc') == 1
	a.merge(&b)
	b.merge(&a)
	assert a.count('doc') == 1
	assert b.count('doc') == 1
	assert a == b
	assert a.dots('doc') == [new_dot('node_a', 2)]
}

fn test_or_multiset_concurrent_add_wins_over_observed_remove() {
	mut a := new_or_multiset_with_id[string]('node_a')
	mut b := new_or_multiset_with_id[string]('node_b')
	a.add('doc')
	b.merge(&a)

	// B removes the observed dot while A adds another occurrence.
	assert b.remove('doc')
	dot2 := a.add('doc')
	assert dot2.counter == 2
	assert a.count('doc') == 2
	assert b.count('doc') == 0

	mut ab := clone_or_multiset_for_test(&a)
	ab.merge(&b)
	mut ba := clone_or_multiset_for_test(&b)
	ba.merge(&a)
	assert ab.count('doc') == 1
	assert ba.count('doc') == 1
	assert ab == ba
	assert ab.dots('doc') == [new_dot('node_a', 2)]
	assert ba.dots('doc') == [new_dot('node_a', 2)]
}

fn test_or_multiset_concurrent_adds_and_removals_accumulate() {
	mut a := new_or_multiset_with_id[string]('node_a')
	mut b := new_or_multiset_with_id[string]('node_b')
	a.add('x')
	a.add('x')
	b.merge(&a)

	// B removes both observed occurrences while A removes only one concurrently.
	assert b.remove('x')
	assert b.remove('x')
	assert b.count('x') == 0
	assert a.remove('x')
	assert a.count('x') == 1

	a.merge(&b)
	assert a.count('x') == 0
	assert a.len() == 0

	// An unobserved concurrent addition still survives.
	mut d := new_or_multiset_with_id[string]('node_a')
	d.add('y')
	mut e := new_or_multiset_with_id[string]('node_e')
	e.merge(&d)
	assert d.remove('y')
	dot_e := e.add('y')
	assert dot_e == new_dot('node_e', 1)
	d.merge(&e)
	assert d.count('y') == 1
	assert d.dots('y') == [new_dot('node_e', 1)]
}

fn test_or_multiset_merge_laws_and_multi_replica() {
	mut a := new_or_multiset_with_id[int]('node_a')
	mut b := new_or_multiset_with_id[int]('node_b')
	mut c := new_or_multiset_with_id[int]('node_c')
	a.add(1)
	a.add(1)
	b.add(1)
	b.add(2)
	c.add(3)

	mut ab := clone_or_multiset_for_test(&a)
	ab.merge(&b)
	mut ba := clone_or_multiset_for_test(&b)
	ba.merge(&a)
	assert ab == ba
	assert ab.count(1) == 3
	assert ab.count(2) == 1
	assert ab.len() == 4

	mut abc := clone_or_multiset_for_test(&ab)
	abc.merge(&c)
	mut bc := clone_or_multiset_for_test(&b)
	bc.merge(&c)
	mut a_bc := clone_or_multiset_for_test(&a)
	a_bc.merge(&bc)
	assert abc == a_bc
	assert abc.count(1) == 3
	assert abc.count(2) == 1
	assert abc.count(3) == 1
	assert abc.len() == 5

	// Merging the same replica again and merging an identical copy are idempotent.
	mut idempotent := clone_or_multiset_for_test(&abc)
	idempotent.merge(&c)
	mut same := clone_or_multiset_for_test(&idempotent)
	idempotent.merge(&same)
	assert idempotent == abc
}

fn test_or_multiset_equality_rejects_different_state() {
	mut a := new_or_multiset_with_id[string]('node_a')
	a.add('x')
	mut b := new_or_multiset_with_id[string]('node_b')
	b.add('x')
	assert (a == b) == false, 'dots from different actors are not equal'

	mut same := new_or_multiset_with_id[string]('node_a')
	assert same.add_with_dot('x', new_dot('node_a', 1))
	assert a == same
	assert same.add_with_dot('y', new_dot('node_a', 2))
	assert (a == same) == false, 'different active elements are not equal'

	mut extra_dot := new_or_multiset_with_id[string]('node_a')
	extra_dot.add_with_dot('x', new_dot('node_a', 1))
	extra_dot.add_with_dot('x', new_dot('node_a', 2))
	assert (a == extra_dot) == false, 'different counts are not equal'

	mut removed := new_or_multiset_with_id[string]('node_a')
	removed.add('x')
	assert removed.remove('x')
	assert (removed == new_or_multiset_with_id[string]('node_a')) == false, 'removal history is part of the context'
}
