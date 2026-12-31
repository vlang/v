module crdt

fn test_rwor_set_basic_and_remove_wins_concurrent() {
	mut a := new_rwor_set_with_id[string]('node_a')
	mut b := new_rwor_set_with_id[string]('node_b')
	assert a.id() == 'node_a'
	assert a.is_empty()
	tag := a.add('doc')
	assert tag != ''
	assert a.lookup('doc')
	assert a.contains('doc')
	assert a.len() == 1
	assert !a.is_empty()
	assert a.add_tags('doc') == [tag]
	assert a.add_tags('missing').len == 0
	assert !a.add_with_tag('doc', tag)
	assert !a.add_with_tag('doc', '')

	assert b.add_with_tag('doc', tag)
	b.remove('doc')
	assert !b.lookup('doc')
	assert b.is_empty()

	// A's addition is concurrent with B's removal: remove wins.
	assert a.add_with_tag('doc', 'a-concurrent')
	assert a.lookup('doc')
	a.merge(&b)
	b.merge(&a)
	assert !a.lookup('doc')
	assert !b.lookup('doc')
	assert a.len() == 0
	assert a == b
}

fn test_rwor_set_add_after_observed_remove_revives() {
	mut a := new_rwor_set_with_id[string]('node_a')
	mut b := new_rwor_set_with_id[string]('node_b')
	a.add('doc')
	b.merge(&a)
	b.remove('doc')
	a.merge(&b)
	assert !a.lookup('doc')

	tag := a.add('doc')
	assert a.lookup('doc')
	assert a.add_tags('doc') == [tag]
	b.merge(&a)
	assert b.lookup('doc')
	assert b.len() == 1
	assert a == b

	b.remove('doc')
	assert !b.lookup('doc')
	assert a.lookup('doc')
	a.merge(&b)
	assert !a.lookup('doc')
	a.add('doc')
	b.merge(&a)
	assert b.lookup('doc')
	assert a == b
}

fn test_rwor_set_concurrent_adds_after_remove() {
	mut a := new_rwor_set_with_id[string]('a')
	mut b := new_rwor_set_with_id[string]('b')
	a.remove('x')
	b.merge(&a)
	a.merge(&b)
	assert a.add_with_tag('x', 'tag-a')
	assert b.add_with_tag('x', 'tag-b')
	a.merge(&b)
	b.merge(&a)
	assert a.lookup('x')
	assert b.lookup('x')
	assert a.len() == 1
	assert a.elements() == ['x']
	assert a.add_tags('x') == ['tag-a', 'tag-b']
	assert a == b
}

fn test_rwor_set_merge_is_idempotent_commutative_and_associative() {
	mut a := new_rwor_set_with_id[string]('a')
	mut b := new_rwor_set_with_id[string]('b')
	mut c := new_rwor_set_with_id[string]('c')
	a.add_with_tag('x', 'a1')
	b.merge(&a)
	b.add_with_tag('y', 'b1')
	c.add_with_tag('z', 'c1')
	a.add_with_tag('y', 'a2')
	b.remove('z')

	mut ab := new_rwor_set_with_id[string]('ab')
	ab.merge(&a)
	ab.merge(&b)
	ab.merge(&c)
	mut ac := new_rwor_set_with_id[string]('ac')
	ac.merge(&c)
	ac.merge(&a)
	ac.merge(&b)
	assert ab == ac
	assert ab.lookup('x')
	assert ab.lookup('y')
	assert !ab.lookup('z')
	assert ab.add_tags('y') == ['a2', 'b1']
	ab.merge(&b)
	ab.merge(&a)
	ab.merge(&c)
	assert ab == ac

	mut ab_state := new_rwor_set_with_id[string]('left_ab')
	ab_state.merge(&a)
	ab_state.merge(&b)
	mut left := new_rwor_set_with_id[string]('left')
	left.merge(&ab_state)
	left.merge(&c)
	mut bc_state := new_rwor_set_with_id[string]('right_bc')
	bc_state.merge(&b)
	bc_state.merge(&c)
	mut right := new_rwor_set_with_id[string]('right')
	right.merge(&bc_state)
	right.merge(&a)
	assert left == right
	assert left == ab
}

fn test_rwor_set_stale_replica_cannot_resurrect_removed_element() {
	mut a := new_rwor_set_with_id[string]('a')
	mut stale := new_rwor_set_with_id[string]('stale')
	stale.add_with_tag('item', 'old')
	a.remove('item')
	a.merge(&stale)
	assert !a.lookup('item')
	assert a.is_empty()
	stale.merge(&a)
	assert !stale.lookup('item')
	assert stale == a
}

fn test_rwor_set_repeated_remove_and_equality() {
	mut a := new_rwor_set_with_id[string]('a')
	mut b := new_rwor_set_with_id[string]('b')
	a.add('k')
	a.remove('k')
	a.add('k')
	assert a.lookup('k')
	a.remove('k')
	assert !a.lookup('k')
	a.add('k')
	assert a.lookup('k')
	assert a != b
	b.merge(&a)
	assert a == b
	b.remove('k')
	assert a != b
	a.merge(&b)
	assert a == b
	mut c := new_rwor_set_with_id[string]('c')
	c.add_with_tag('other', 'othertag')
	assert a != c
}

fn test_rwor_set_generic_int_keys() {
	mut a := new_rwor_set[int]()
	a.add(1)
	a.add(2)
	a.remove(1)
	assert !a.lookup(1)
	assert a.lookup(2)
	mut b := new_rwor_set[int]()
	b.merge(&a)
	assert b.lookup(2)
	assert !b.lookup(1)
	assert a == b
}

fn test_rwor_set_reused_tag_survives_stale_merge_in_both_orders() {
	mut a := new_rwor_set_with_id[string]('a')
	mut stale := new_rwor_set_with_id[string]('stale')
	assert a.add_with_tag('x', 'tag')
	stale.merge(&a)
	a.remove('x')
	assert a.add_with_tag('x', 'tag')

	mut fresh_first := new_rwor_set_with_id[string]('fresh_first')
	fresh_first.merge(&a)
	fresh_first.merge(&stale)
	stale.merge(&a)
	assert fresh_first == a
	assert stale.lookup('x')
	assert stale.add_tags('x') == ['tag']
	assert stale == fresh_first
}

fn test_rwor_set_same_tag_after_concurrent_removals() {
	mut a := new_rwor_set_with_id[string]('a')
	mut b := new_rwor_set_with_id[string]('b')
	a.remove('x')
	b.remove('x')
	assert a.add_with_tag('x', 'tag')
	assert b.add_with_tag('x', 'tag')
	mut c := new_rwor_set_with_id[string]('c')
	c.merge(&a)
	a.merge(&b)
	assert !a.lookup('x')
	assert a.add_tags('x').len == 0

	// A re-add observing both removals must beat either stale snapshot.
	assert a.add_with_tag('x', 'tag')
	c.merge(&a)
	c.merge(&b)
	assert c.lookup('x')
	assert c == a
}
