module crdt

fn test_delta_or_set_initial_state_and_identity() {
	s := new_delta_or_set[string]()
	assert s.id().len > 0
	assert s.len() == 0
	assert s.is_empty()
	assert !s.lookup('x')
	assert !s.contains('x')
	assert s.elements().len == 0
	assert s.dots('x').len == 0

	named := new_delta_or_set_with_id[string]('node_a')
	assert named.id() == 'node_a'
	assert named == new_delta_or_set[string]()
}

fn test_delta_or_set_add_and_take_delta() {
	mut a := new_delta_or_set_with_id[string]('node_a')
	dot := a.add('doc')
	assert dot == new_dot('node_a', 1)
	assert a.lookup('doc')
	assert a.dots('doc') == [dot]

	delta := a.take_delta()
	assert delta.lookup('doc')
	assert delta.dots('doc') == [dot]

	// Taking again yields an empty delta; the full state is unchanged.
	empty := a.take_delta()
	assert empty.is_empty()
	assert empty.dots('doc').len == 0
	assert a.lookup('doc')

	mut b := new_delta_or_set_with_id[string]('node_b')
	b.merge_delta(&delta)
	assert b.lookup('doc')
	assert b.dots('doc') == [dot]
	assert b.take_delta().lookup('doc')
}

fn test_delta_or_set_remove_delta_does_not_resurrect() {
	mut a := new_delta_or_set_with_id[string]('node_a')
	mut b := new_delta_or_set_with_id[string]('node_b')
	a.add('doc')
	first_delta := a.take_delta()
	b.merge_delta(&first_delta)
	assert b.lookup('doc')

	b.remove('doc')
	assert !b.lookup('doc')
	removal_delta := b.take_delta()
	assert !removal_delta.lookup('doc')
	a.merge_delta(&removal_delta)
	assert !a.lookup('doc')
	assert a == b
}

fn test_delta_or_set_concurrent_add_wins_over_remove_delta() {
	mut a := new_delta_or_set_with_id[string]('node_a')
	mut b := new_delta_or_set_with_id[string]('node_b')
	a.add('doc')
	b.add('doc')
	b.remove('doc')
	removal := b.take_delta()
	a.merge_delta(&removal)
	assert a.lookup('doc')
	assert a.dots('doc') == [new_dot('node_a', 1)]
}

fn test_delta_or_set_add_remove_readd_in_one_delta() {
	mut a := new_delta_or_set_with_id[string]('node_a')
	mut b := new_delta_or_set_with_id[string]('node_b')
	first := a.add('x')
	first_delta := a.take_delta()
	b.merge_delta(&first_delta)
	assert b.dots('x') == [first]

	second := a.add('y')
	a.remove('x')
	third := a.add('x')
	assert third == new_dot('node_a', 3)
	delta := a.take_delta()
	b.merge_delta(&delta)
	assert b.lookup('x')
	assert b.lookup('y')
	assert b.dots('x') == [third]
	assert b.dots('y') == [second]
}

fn test_delta_or_set_add_then_remove_same_delta() {
	mut a := new_delta_or_set_with_id[string]('node_a')
	a.add('temp')
	a.remove('temp')
	delta := a.take_delta()
	assert !delta.lookup('temp')

	mut b := new_delta_or_set_with_id[string]('node_b')
	b.merge_delta(&delta)
	assert !b.lookup('temp')
	assert b.is_empty()
}

fn test_delta_or_set_merge_delta_forwards_changes() {
	mut a := new_delta_or_set_with_id[string]('node_a')
	mut b := new_delta_or_set_with_id[string]('node_b')
	mut c := new_delta_or_set_with_id[string]('node_c')
	a.add('x')
	to_b := a.take_delta()
	b.merge_delta(&to_b)
	forwarded := b.take_delta()
	c.merge_delta(&forwarded)
	assert c.lookup('x')
	assert c.dots('x') == [new_dot('node_a', 1)]
}

fn test_delta_or_set_full_merge_and_generic_int() {
	mut a := new_delta_or_set_with_id[int]('node_a')
	mut b := new_delta_or_set_with_id[int]('node_b')
	a.add(1)
	a.add(2)
	b.add(2)
	b.add(3)
	b.remove(3)

	mut ab := a
	ab.merge(&b)
	mut ba := b
	ba.merge(&a)
	assert ab == ba
	assert ab.len() == 2
	assert ab.lookup(1) && ab.lookup(2) && !ab.lookup(3)
	assert ab.dots(2) == [new_dot('node_a', 2), new_dot('node_b', 1)]

	// Full merge buffers the remote state so it can still be forwarded as a delta.
	mut c := new_delta_or_set_with_id[int]('node_c')
	forwarded := ab.take_delta()
	c.merge_delta(&forwarded)
	assert c == ab
}
