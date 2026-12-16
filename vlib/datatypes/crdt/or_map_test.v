module crdt

fn merge_ormap_in_order[K, V](maps []ORMap[K, V]) ORMap[K, V] {
	mut result := maps[0]
	for i in 1 .. maps.len {
		result.merge(&maps[i])
	}
	return result
}

fn test_ormap_initial_state() {
	m := new_ormap[string, int]()
	assert m.len() == 0
	assert m.contains('missing') == false
	assert m.values('missing').len == 0
	assert m.keys().len == 0
}

fn test_ormap_set_overwrite_and_zero_values() {
	mut m := new_ormap[string, int]()
	tag1 := m.set('a', 1)
	assert tag1 != ''
	assert m.len() == 1
	assert m.contains('a') == true
	assert m.values('a') == [1]

	tag2 := m.set('a', 2)
	assert tag2 != tag1
	assert m.len() == 1
	assert m.values('a') == [2]

	// Zero values are valid stored values.
	m.set('zero', 0)
	assert m.contains('zero') == true
	assert m.values('zero') == [0]

	mut s := new_ormap[string, string]()
	s.set('empty', '')
	assert m.contains('a') == true
	assert s.contains('empty') == true
	assert s.values('empty') == ['']
}

fn test_ormap_set_with_tag_replaces_observed_tags() {
	mut m := new_ormap[string, string]()
	m.set_with_tag('k', 'v1', 'tag_1')
	assert m.values('k') == ['v1']
	m.set_with_tag('k', 'v2', 'tag_2')
	assert m.values('k') == ['v2']
	assert m.len() == 1

	// A seen tag cannot replace the value already shared with a peer.
	mut peer := new_ormap[string, string]()
	peer.merge(&m)
	m.set_with_tag('k', 'v3', 'tag_2')
	assert m.values('k') == ['v2']
	assert peer == m
	// An old write must not tombstone a newer write on replay.
	m.set_with_tag('k', 'v1', 'tag_1')
	assert peer == m
}

fn test_ormap_replay_preserves_concurrent_writes() {
	mut a := new_ormap[string, int]()
	mut b := new_ormap[string, int]()
	a.set_with_tag('key', 1, 'a')
	b.set_with_tag('key', 2, 'b')
	a.merge(&b)
	b.merge(&a)
	a.set_with_tag('key', 1, 'a')
	assert a.values('key') == [1, 2]
	assert a == b
}

fn test_ormap_remove_and_readd() {
	mut m := new_ormap[string, string]()
	m.remove('missing')
	assert m.len() == 0
	assert m.contains('missing') == false
	assert m.values('missing').len == 0

	m.set_with_tag('k', 'value', 'tag_1')
	assert m.contains('k') == true
	m.remove('k')
	assert m.contains('k') == false
	assert m.len() == 0
	assert m.values('k').len == 0
	assert m.keys().len == 0

	m.set_with_tag('k', 'again', 'tag_2')
	assert m.contains('k') == true
	assert m.values('k') == ['again']
	assert m.len() == 1
}

fn test_ormap_values_are_sorted_by_tag() {
	mut a := new_ormap[string, string]()
	mut b := new_ormap[string, string]()
	mut c := new_ormap[string, string]()
	a.set_with_tag('k', 'from_z', 'tag_z')
	b.set_with_tag('k', 'from_a', 'tag_a')
	c.set_with_tag('k', 'from_m', 'tag_m')

	mut merged := a
	merged.merge(&b)
	merged.merge(&c)
	assert merged.values('k') == ['from_a', 'from_m', 'from_z']
}

fn test_ormap_concurrent_sets_are_preserved() {
	mut a := new_ormap[string, string]()
	mut b := new_ormap[string, string]()
	a.set_with_tag('k', 'from_a', 'tag_a')
	b.set_with_tag('k', 'from_b', 'tag_b')

	mut ab := a
	ab.merge(&b)
	assert ab.values('k') == ['from_a', 'from_b']
	assert ab.len() == 1

	mut ba := b
	ba.merge(&a)
	assert ba.values('k') == ['from_a', 'from_b']
	assert ab == ba
	assert a.values('k') == ['from_a']
	assert b.values('k') == ['from_b']
}

fn test_ormap_concurrent_set_wins_over_unobserved_remove() {
	mut a := new_ormap[string, string]()
	mut b := new_ormap[string, string]()
	a.set_with_tag('k', 'old', 'tag_old')
	b.set_with_tag('k', 'old', 'tag_old')

	// A replaces the observed value; B removes the observed value.
	a.set_with_tag('k', 'new', 'tag_new')
	b.remove('k')
	assert a.values('k') == ['new']
	assert b.values('k').len == 0

	mut ab := a
	ab.merge(&b)
	assert ab.values('k') == ['new']

	mut ba := b
	ba.merge(&a)
	assert ba.values('k') == ['new']
	assert ab == ba
}

fn test_ormap_remove_of_shared_key_does_not_resurrect() {
	mut a := new_ormap[string, string]()
	mut b := new_ormap[string, string]()
	a.set_with_tag('k', 'value', 'tag_1')
	b.set_with_tag('k', 'value', 'tag_1')
	a.remove('k')
	b.remove('k')

	mut ab := a
	ab.merge(&b)
	assert ab.contains('k') == false
	assert ab.values('k').len == 0
	assert ab.len() == 0
}

fn test_ormap_stale_replica_cannot_resurrect_value() {
	mut a := new_ormap[string, string]()
	mut b := new_ormap[string, string]()
	a.set_with_tag('k', 'old', 'tag_old')
	b.set_with_tag('k', 'old', 'tag_old')
	a.set_with_tag('k', 'new', 'tag_new')

	// B is stale and still holds only the old tag.
	mut stale := b
	stale.merge(&a)
	assert stale.values('k') == ['new']

	mut fresh := a
	fresh.merge(&b)
	assert fresh.values('k') == ['new']
}

fn test_ormap_same_tag_merge_is_idempotent() {
	mut a := new_ormap[string, string]()
	mut b := new_ormap[string, string]()
	a.set_with_tag('k', 'value', 'tag_1')
	b.set_with_tag('k', 'value', 'tag_1')

	mut merged := a
	merged.merge(&b)
	assert merged.values('k') == ['value']
	merged.merge(&b)
	merged.merge(&a)
	assert merged.values('k') == ['value']
	assert merged == a
}

fn test_ormap_all_merge_orders_converge() {
	mut a := new_ormap[string, string]()
	mut b := new_ormap[string, string]()
	mut c := new_ormap[string, string]()

	a.set_with_tag('k1', 'a1', 't_a1')
	a.set_with_tag('k2', 'a2', 't_a2')
	a.set_with_tag('k3', 'old_a3', 't_a3')
	a.remove('k3')

	b.set_with_tag('k1', 'b1', 't_b1')
	b.set_with_tag('k2', 'b2', 't_b2')
	b.set_with_tag('k3', 'b3', 't_b3')

	c.set_with_tag('k1', 'c1', 't_c1')
	c.set_with_tag('k2', 'old_c2', 't_c2')
	c.remove('k2')
	c.set_with_tag('k4', 'c4', 't_c4')
	c.remove('k4')

	orders := [
		[0, 1, 2],
		[0, 2, 1],
		[1, 0, 2],
		[1, 2, 0],
		[2, 0, 1],
		[2, 1, 0],
	]
	replicas := [a, b, c]
	for order in orders {
		mut ordered := []ORMap[string, string]{cap: order.len}
		for index in order {
			ordered << replicas[index]
		}
		merged := merge_ormap_in_order(ordered)
		assert merged.len() == 3
		assert merged.values('k1') == ['a1', 'b1', 'c1']
		assert merged.values('k2') == ['a2', 'b2']
		assert merged.values('k3') == ['b3']
		assert merged.contains('k4') == false
		mut keys := merged.keys()
		keys.sort()
		assert keys == ['k1', 'k2', 'k3']
	}

	// Merging must not mutate the source replicas.
	assert a.values('k1') == ['a1']
	assert b.values('k1') == ['b1']
	assert c.values('k1') == ['c1']
}

fn test_ormap_associativity_idempotence_and_empty() {
	mut a := new_ormap[string, int]()
	mut b := new_ormap[string, int]()
	mut c := new_ormap[string, int]()
	a.set_with_tag('x', 1, 't1')
	b.set_with_tag('x', 2, 't2')
	b.set_with_tag('y', 3, 't3')
	c.set_with_tag('x', 4, 't4')
	c.remove('x')

	mut left := a
	left.merge(&b)
	left.merge(&c)
	mut right := b
	right.merge(&c)
	right.merge(&a)
	assert left == right
	// t1 and t2 are concurrent live values; t4 was removed by c.
	assert left.values('x') == [1, 2]
	assert left.values('y') == [3]

	mut idempotent := left
	idempotent.merge(&left)
	idempotent.merge(&a)
	assert idempotent == left

	mut empty := new_ormap[string, int]()
	mut with_empty := left
	with_empty.merge(&empty)
	assert with_empty == left
	mut from_empty := empty
	from_empty.merge(&left)
	assert from_empty == left
	assert empty.len() == 0
}

fn test_ormap_equality() {
	mut a := new_ormap[string, string]()
	mut b := new_ormap[string, string]()
	assert a == b

	a.set_with_tag('k', 'v', 'tag_1')
	assert (a == b) == false
	b.set_with_tag('k', 'v', 'tag_1')
	assert a == b

	b.set_with_tag('k', 'other', 'tag_2')
	assert (a == b) == false

	mut c := new_ormap[string, string]()
	mut d := new_ormap[string, string]()
	c.set_with_tag('k', 'v', 'tag_1')
	d.set_with_tag('k', 'v', 'tag_1')
	c.remove('k')
	d.remove('k')
	assert c == d
	assert (a == c) == false

	mut other := new_ormap[string, string]()
	other.set_with_tag('other_key', 'v', 'tag_1')
	assert (c == other) == false
}

fn test_ormap_generic_int_keys() {
	mut m := new_ormap[int, string]()
	m.set(1, 'one')
	m.set(2, 'two')
	m.remove(2)
	assert m.len() == 1
	assert m.contains(1) == true
	assert m.contains(2) == false
	assert m.values(1) == ['one']
	assert m.values(2).len == 0
	assert m.keys() == [1]
}

fn test_ormap_randomized_convergence() {
	mut seed := 24680
	for round in 0 .. 20 {
		mut replicas := []ORMap[int, int]{cap: 4}
		for _ in 0 .. 4 {
			replicas << new_ormap[int, int]()
		}
		for step in 0 .. 100 {
			seed = (seed * 17 + 13) % 1000003
			op := seed % 4
			idx := (seed >> 3) % 4
			key := (seed >> 5) % 4
			if op <= 1 {
				mut r := replicas[idx]
				r.set(key, round * 1000 + step)
				replicas[idx] = r
			} else if op == 2 {
				mut r := replicas[idx]
				r.remove(key)
				replicas[idx] = r
			} else {
				src_idx := (seed >> 8) % 4
				if src_idx != idx {
					mut r := replicas[idx]
					source := replicas[src_idx]
					r.merge(&source)
					replicas[idx] = r
				}
			}
		}

		// Full gossip must converge all replicas to the same state.
		for i in 0 .. 4 {
			for j in 0 .. 4 {
				if i != j {
					mut target := replicas[i]
					source := replicas[j]
					target.merge(&source)
					replicas[i] = target
				}
			}
		}
		for i in 1 .. 4 {
			assert replicas[i] == replicas[0]
		}
	}
}
