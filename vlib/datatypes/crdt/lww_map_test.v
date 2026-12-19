module crdt

fn must_map_get[K, V](m &LWWMap[K, V], key K) V {
	return m.get(key) or { panic('expected LWWMap to contain key') }
}

fn merge_lwwmap_in_order[K, V](maps []LWWMap[K, V]) LWWMap[K, V] {
	mut result := maps[0]
	for i in 1 .. maps.len {
		result.merge(&maps[i])
	}
	return result
}

fn test_lwwmap_initial_state() {
	mut m := new_lwwmap[string, int]()
	assert m.id() != ''
	assert m.len() == 0
	assert m.get('missing') == none
	assert m.contains('missing') == false
	assert m.keys().len == 0
	assert m.values().len == 0

	named := new_lwwmap_with_id[int, string]('node_a')
	assert named.id() == 'node_a'
	assert named.len() == 0

	other := new_lwwmap[string, int]()
	assert other.id() != m.id()
}

fn test_lwwmap_set_get_and_overwrite() {
	mut m := new_lwwmap_with_id[string, int]('node_a')
	m.set('a', 1)
	m.set('b', 2)
	assert m.len() == 2
	assert m.contains('a') == true
	assert must_map_get(&m, 'a') == 1
	assert must_map_get(&m, 'b') == 2

	m.set('a', 3)
	assert m.len() == 2
	assert must_map_get(&m, 'a') == 3

	// Zero values are valid stored values, not missing keys.
	m.set('zero', 0)
	assert m.contains('zero') == true
	assert m.get('zero') != none
	assert must_map_get(&m, 'zero') == 0

	mut keys := m.keys()
	keys.sort()
	assert keys == ['a', 'b', 'zero']
	mut values := m.values()
	values.sort()
	assert values == [0, 2, 3]

	mut strings := new_lwwmap_with_id[string, string]('node_s')
	strings.set('empty', '')
	assert must_map_get(&strings, 'empty') == ''
}

fn test_lwwmap_remove_and_readd() {
	mut m := new_lwwmap_with_id[string, string]('node_a')
	m.remove('missing')
	assert m.len() == 0
	assert m.get('missing') == none
	assert m.contains('missing') == false

	m.set('k', 'value')
	assert m.contains('k') == true
	assert must_map_get(&m, 'k') == 'value'
	m.remove('k')
	assert m.len() == 0
	assert m.contains('k') == false
	assert m.get('k') == none
	assert m.keys().len == 0
	assert m.values().len == 0

	// A newer local write after a deletion restores the key.
	m.set('k', 'again')
	assert m.len() == 1
	assert must_map_get(&m, 'k') == 'again'
}

fn test_lwwmap_merge_disjoint_keys() {
	mut a := new_lwwmap_with_id[string, int]('node_a')
	mut b := new_lwwmap_with_id[string, int]('node_b')
	a.set_with_timestamp('a', 1, 10)
	b.set_with_timestamp('b', 2, 20)

	mut ab := a
	ab.merge(&b)
	assert ab.len() == 2
	assert must_map_get(&ab, 'a') == 1
	assert must_map_get(&ab, 'b') == 2

	mut ba := b
	ba.merge(&a)
	assert ba == ab
	assert a.len() == 1
	assert b.len() == 1
}

fn test_lwwmap_merge_newer_timestamp_wins_per_key() {
	mut a := new_lwwmap_with_id[string, string]('node_a')
	mut b := new_lwwmap_with_id[string, string]('node_b')
	a.set_with_timestamp('k', 'from_a', 10)
	b.set_with_timestamp('k', 'from_b', 20)

	mut ab := a
	ab.merge(&b)
	assert must_map_get(&ab, 'k') == 'from_b'

	mut ba := b
	ba.merge(&a)
	assert must_map_get(&ba, 'k') == 'from_b'
	assert ab == ba

	// Timestamp takes precedence over the writer identity tie-breaker.
	mut z := new_lwwmap_with_id[string, string]('node_z')
	mut y := new_lwwmap_with_id[string, string]('node_y')
	z.set_with_timestamp('k', 'old_z', 5)
	y.set_with_timestamp('k', 'new_y', 6)
	z.merge(&y)
	assert must_map_get(&z, 'k') == 'new_y'
}

fn test_lwwmap_merge_tie_breaks_by_writer_id() {
	mut a := new_lwwmap_with_id[string, string]('node_a')
	mut b := new_lwwmap_with_id[string, string]('node_b')
	a.set_with_timestamp('k', 'from_a', 100)
	b.set_with_timestamp('k', 'from_b', 100)

	mut ab := a
	ab.merge(&b)
	assert must_map_get(&ab, 'k') == 'from_b'

	mut ba := b
	ba.merge(&a)
	assert must_map_get(&ba, 'k') == 'from_b'
	assert ab == ba
}

fn test_lwwmap_delete_wins_over_older_writes() {
	mut a := new_lwwmap_with_id[string, string]('node_a')
	mut b := new_lwwmap_with_id[string, string]('node_b')
	a.set_with_timestamp('k', 'old', 10)
	b.remove_with_timestamp('k', 20)

	mut ab := a
	ab.merge(&b)
	assert ab.get('k') == none
	assert ab.contains('k') == false
	assert ab.len() == 0

	// A stale replica holding the old value must not resurrect the key.
	mut stale := a
	stale.merge(&b)
	assert stale.get('k') == none

	// A newer set wins over an older tombstone.
	mut c := new_lwwmap_with_id[string, string]('node_c')
	c.set_with_timestamp('k', 'newer', 30)
	mut merged := ab
	merged.merge(&c)
	assert must_map_get(&merged, 'k') == 'newer'
}

fn test_lwwmap_set_and_delete_timestamp_tie() {
	// node_b > node_a, so a delete by node_b at the same timestamp wins.
	mut setter := new_lwwmap_with_id[string, string]('node_a')
	mut deleter := new_lwwmap_with_id[string, string]('node_b')
	setter.set_with_timestamp('k', 'value', 100)
	deleter.remove_with_timestamp('k', 100)

	mut a := setter
	a.merge(&deleter)
	assert a.get('k') == none

	mut b := deleter
	b.merge(&setter)
	assert b.get('k') == none
	assert a == b

	// node_z > node_a, so a set by node_z at the same timestamp beats node_a's delete.
	mut high_setter := new_lwwmap_with_id[string, string]('node_z')
	mut low_deleter := new_lwwmap_with_id[string, string]('node_a')
	high_setter.set_with_timestamp('k2', 'winner', 100)
	low_deleter.remove_with_timestamp('k2', 100)
	high_setter.merge(&low_deleter)
	assert must_map_get(&high_setter, 'k2') == 'winner'
}

fn test_lwwmap_local_writes_are_monotonic() {
	mut m := new_lwwmap_with_id[string, string]('node_a')
	far_future := i64(8000000000000000000)
	m.set_with_timestamp('k', 'future', far_future)

	// Wall clock is below far_future, so set() must choose a strictly greater timestamp.
	m.set('k', 'after_future')
	assert must_map_get(&m, 'k') == 'after_future'

	m.remove('k')
	assert m.get('k') == none

	m.set('k', 'reborn')
	assert must_map_get(&m, 'k') == 'reborn'
}

fn test_lwwmap_stale_explicit_writes_are_ignored() {
	mut m := new_lwwmap_with_id[string, string]('node_a')
	m.set_with_timestamp('k', 'current', 200)
	m.set_with_timestamp('k', 'stale', 100)
	m.set_with_timestamp('k', 'same_stamp', 200)
	m.remove_with_timestamp('k', 150)
	assert must_map_get(&m, 'k') == 'current'

	// A local write with the same timestamp as a merged write loses to a greater writer id.
	mut lower := new_lwwmap_with_id[string, string]('node_a')
	mut higher := new_lwwmap_with_id[string, string]('node_b')
	higher.set_with_timestamp('k', 'from_higher', 300)
	lower.merge(&higher)
	lower.set_with_timestamp('k', 'local_tie', 300)
	assert must_map_get(&lower, 'k') == 'from_higher'
}

fn test_lwwmap_all_merge_orders_converge() {
	mut a := new_lwwmap_with_id[string, string]('node_a')
	mut b := new_lwwmap_with_id[string, string]('node_b')
	mut c := new_lwwmap_with_id[string, string]('node_c')

	a.set_with_timestamp('k1', 'a1', 10)
	a.set_with_timestamp('k2', 'a2', 20)
	a.remove_with_timestamp('k3', 30)

	b.set_with_timestamp('k1', 'b1', 20)
	b.set_with_timestamp('k2', 'b2', 10)
	b.set_with_timestamp('k3', 'b3', 20)

	c.set_with_timestamp('k1', 'c1', 20)
	c.remove_with_timestamp('k2', 25)
	c.set_with_timestamp('k3', 'c3', 10)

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
		mut ordered := []LWWMap[string, string]{cap: order.len}
		for index in order {
			ordered << replicas[index]
		}
		merged := merge_lwwmap_in_order(ordered)
		assert merged.len() == 1
		assert must_map_get(&merged, 'k1') == 'c1'
		assert merged.get('k2') == none
		assert merged.get('k3') == none
	}
}

fn test_lwwmap_associativity_idempotence_and_empty() {
	mut a := new_lwwmap_with_id[string, int]('node_a')
	mut b := new_lwwmap_with_id[string, int]('node_b')
	mut c := new_lwwmap_with_id[string, int]('node_c')
	a.set_with_timestamp('x', 1, 10)
	b.set_with_timestamp('x', 2, 20)
	b.set_with_timestamp('y', 3, 10)
	c.remove_with_timestamp('x', 30)
	c.set_with_timestamp('z', 4, 5)

	mut left := a
	left.merge(&b)
	left.merge(&c)
	mut right := b
	right.merge(&c)
	right.merge(&a)
	assert left == right
	assert left.len() == 2

	mut idempotent := left
	idempotent.merge(&left)
	idempotent.merge(&a)
	assert idempotent == left

	mut empty := new_lwwmap_with_id[string, int]('empty')
	mut with_empty := left
	with_empty.merge(&empty)
	assert with_empty == left
	mut from_empty := empty
	from_empty.merge(&left)
	assert from_empty == left
	assert empty.len() == 0
}

fn test_lwwmap_equality() {
	mut a := new_lwwmap_with_id[string, string]('same')
	mut b := new_lwwmap_with_id[string, string]('same')
	assert a == b

	a.set_with_timestamp('k', 'x', 10)
	assert (a == b) == false
	b.set_with_timestamp('k', 'x', 10)
	assert a == b

	b.remove_with_timestamp('k', 11)
	assert (a == b) == false

	// Equality compares map state, not the local replica identity.
	mut c := new_lwwmap_with_id[string, string]('node_c')
	mut d := new_lwwmap_with_id[string, string]('node_d')
	c.set_with_timestamp('k', 'value', 10)
	d.merge(&c)
	assert c == d
}

fn test_lwwmap_generic_int_keys() {
	mut m := new_lwwmap_with_id[int, string]('node_a')
	m.set(1, 'one')
	m.set(2, 'two')
	m.remove(2)
	assert m.len() == 1
	assert must_map_get(&m, 1) == 'one'
	assert m.get(2) == none
}

fn test_lwwmap_randomized_convergence() {
	mut seed := 54321
	for round in 0 .. 20 {
		mut replicas := []LWWMap[int, int]{cap: 4}
		for i in 0 .. 4 {
			replicas << new_lwwmap_with_id[int, int]('node_${i}')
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

		// Full gossip must converge all replicas to the same state, including tombstones.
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

fn test_lwwmap_remove_at_max_timestamp() {
	mut m := new_lwwmap_with_id[string, int]('node_a')
	m.set_with_timestamp('x', 1, max_i64 - 1)
	m.set('x', 2)
	assert m.entries['x'].timestamp == max_i64
	defer {
		message := recover() or { panic('expected timestamp exhaustion') }
		assert message == 'crdt: LWWMap timestamp exhausted'
		assert (m.get('x') or { 0 }) == 2
	}
	m.remove('x')
}

fn test_lwwmap_set_after_max_timestamp_tombstone() {
	mut m := new_lwwmap_with_id[string, int]('node_a')
	m.remove_with_timestamp('x', max_i64)
	m.set('y', 1)
	assert m.contains('y')
	defer {
		message := recover() or { panic('expected timestamp exhaustion') }
		assert message == 'crdt: LWWMap timestamp exhausted'
		assert !m.contains('x')
		assert m.entries['x'].timestamp == max_i64
	}
	m.set('x', 3)
}
