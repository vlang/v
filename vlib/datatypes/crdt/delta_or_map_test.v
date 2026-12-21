module crdt

fn test_delta_or_map_initial_state_and_set() {
	m := new_delta_or_map[string, int]()
	assert m.len() == 0
	assert m.is_empty()
	assert !m.contains('missing')
	assert m.values('missing').len == 0
	assert m.keys().len == 0

	mut m2 := new_delta_or_map[string, int]()
	tag := m2.set('a', 1)
	assert tag != ''
	assert m2.contains('a')
	assert m2.values('a') == [1]
	assert m2.len() == 1
	assert !m2.is_empty()
	assert m2.keys().len == 1
}

fn test_delta_or_map_add_delta_propagation() {
	mut a := new_delta_or_map[string, int]()
	first_tag := a.set('a', 1)
	delta := a.take_delta()
	assert delta.values('a') == [1]

	empty := a.take_delta()
	assert empty.len() == 0
	assert a.values('a') == [1]

	mut b := new_delta_or_map[string, int]()
	b.merge_delta(&delta)
	assert b.contains('a')
	assert b.values('a') == [1]
	assert b == a

	// Forward the received delta.
	forwarded := b.take_delta()
	mut c := new_delta_or_map[string, int]()
	c.merge_delta(&forwarded)
	assert c.values('a') == [1]
	assert first_tag != ''
}

fn test_delta_or_map_overwrite_and_remove_delta() {
	mut a := new_delta_or_map[string, string]()
	mut b := new_delta_or_map[string, string]()
	a.set('k', 'old')
	init := a.take_delta()
	b.merge_delta(&init)
	assert b.values('k') == ['old']

	a.set('k', 'new')
	overwrite := a.take_delta()
	b.merge_delta(&overwrite)
	assert b.values('k') == ['new']

	b.remove('k')
	assert !b.contains('k')
	removal := b.take_delta()
	assert !removal.contains('k')
	a.merge_delta(&removal)
	assert !a.contains('k')
	assert a == b

	// Removing a missing key produces no delta.
	mut missing := new_delta_or_map[string, int]()
	missing.remove('absent')
	assert missing.take_delta().len() == 0
}

fn test_delta_or_map_concurrent_writes_survive_remove_delta() {
	mut a := new_delta_or_map[string, string]()
	mut b := new_delta_or_map[string, string]()
	a.set_with_tag('k', 'from_a', 'tag_a')
	b.set_with_tag('k', 'from_b', 'tag_b')
	b.remove('k')
	removal := b.take_delta()
	a.merge_delta(&removal)
	assert a.values('k') == ['from_a']
}

fn test_delta_or_map_remove_and_readd_in_one_delta() {
	mut a := new_delta_or_map[string, string]()
	mut b := new_delta_or_map[string, string]()
	a.set_with_tag('k', 'one', 'tag_1')
	first := a.take_delta()
	b.merge_delta(&first)
	assert b.values('k') == ['one']

	a.remove('k')
	a.set_with_tag('k', 'two', 'tag_2')
	delta := a.take_delta()
	b.merge_delta(&delta)
	assert b.values('k') == ['two']

	// Replaying an observed tag is ignored and does not enter the pending delta.
	a.set_with_tag('k', 'replayed', 'tag_1')
	assert a.values('k') == ['two']
	assert a.take_delta().len() == 0
}

fn test_delta_or_map_full_merge_and_generic_types() {
	mut a := new_delta_or_map[int, string]()
	mut b := new_delta_or_map[int, string]()
	a.set_with_tag(1, 'left', 'a1')
	a.set_with_tag(2, 'shared_a', 'a2')
	b.set_with_tag(2, 'shared_b', 'b2')
	b.set_with_tag(3, 'removed', 'b3')
	b.remove(3)

	mut ab := new_delta_or_map[int, string]()
	ab.merge(&a)
	ab.merge(&b)
	mut ba := new_delta_or_map[int, string]()
	ba.merge(&b)
	ba.merge(&a)
	assert ab == ba
	assert ab.len() == 2
	assert ab.contains(1) && ab.contains(2) && !ab.contains(3)
	assert ab.values(2) == ['shared_a', 'shared_b']

	mut c := new_delta_or_map[int, string]()
	forwarded := ab.take_delta()
	c.merge_delta(&forwarded)
	assert c == ab
}
