module crdt

fn merge_mv_in_order[T](replicas []MVRegister[T]) MVRegister[T] {
	mut result := replicas[0]
	for i in 1 .. replicas.len {
		result.merge(&replicas[i])
	}
	return result
}

fn test_mvregister_initial_state() {
	mut empty := new_mvregister[string]()
	assert empty.id() != ''
	assert empty.values().len == 0
	assert empty.len() == 0

	named := new_mvregister_with_id[int]('node_a')
	assert named.id() == 'node_a'
	assert named.len() == 0

	other := new_mvregister[string]()
	assert other.id() != empty.id()
}

fn test_mvregister_set_and_overwrite() {
	mut r := new_mvregister_with_id[string]('node_a')
	r.set('first')
	assert r.values() == ['first']
	assert r.len() == 1

	r.set('second')
	assert r.values() == ['second']
	assert r.len() == 1

	// An empty string is a valid stored value.
	r.set('')
	assert r.values() == ['']

	mut n := new_mvregister_with_id[int]('node_n')
	n.set(0)
	assert n.values() == [0]
	assert n.len() == 1
}

fn test_mvregister_concurrent_writes_are_preserved() {
	mut a := new_mvregister_with_id[string]('node_a')
	mut b := new_mvregister_with_id[string]('node_b')
	a.set('from_a')
	b.set('from_b')

	mut ab := a
	ab.merge(&b)
	assert ab.values() == ['from_a', 'from_b']
	assert ab.len() == 2

	mut ba := b
	ba.merge(&a)
	assert ba.values() == ['from_a', 'from_b']
	assert ab == ba

	// Sources are not mutated by merging.
	assert a.values() == ['from_a']
	assert b.values() == ['from_b']

	// Merging the same state again is idempotent.
	mut again := ab
	again.merge(&b)
	assert again.values() == ['from_a', 'from_b']
	assert again == ab
}

fn test_mvregister_values_are_sorted_by_writer_id() {
	mut z := new_mvregister_with_id[string]('node_z')
	mut a := new_mvregister_with_id[string]('node_a')
	mut m := new_mvregister_with_id[string]('node_m')
	z.set('from_z')
	a.set('from_a')
	m.set('from_m')

	z.merge(&m)
	z.merge(&a)
	assert z.values() == ['from_a', 'from_m', 'from_z']
}

fn test_mvregister_write_after_merge_resolves_conflict() {
	mut a := new_mvregister_with_id[string]('node_a')
	mut b := new_mvregister_with_id[string]('node_b')
	a.set('from_a')
	b.set('from_b')
	a.merge(&b)
	assert a.values() == ['from_a', 'from_b']

	a.set('resolved')
	assert a.values() == ['resolved']
	assert a.len() == 1

	b.merge(&a)
	assert b.values() == ['resolved']
	assert b == a
}

fn test_mvregister_concurrent_writes_after_shared_history() {
	mut a := new_mvregister_with_id[string]('node_a')
	mut b := new_mvregister_with_id[string]('node_b')
	a.set('base')
	b.merge(&a)
	assert b.values() == ['base']

	a.set('a2')
	b.set('b2')

	mut ab := a
	ab.merge(&b)
	mut ba := b
	ba.merge(&a)
	assert ab.values() == ['a2', 'b2']
	assert ba.values() == ['a2', 'b2']
	assert ab == ba
}

fn test_mvregister_causal_overwrite_does_not_resurrect() {
	mut a := new_mvregister_with_id[string]('node_a')
	mut b := new_mvregister_with_id[string]('node_b')
	a.set('old')
	b.merge(&a)
	assert b.values() == ['old']
	a.set('new')

	// A stale replica still holding 'old' must not resurrect it.
	mut stale_merge := b
	stale_merge.merge(&a)
	assert stale_merge.values() == ['new']
	assert stale_merge.len() == 1

	mut fresh_merge := a
	fresh_merge.merge(&b)
	assert fresh_merge.values() == ['new']
}

fn test_mvregister_three_concurrent_writes_all_merge_orders() {
	mut a := new_mvregister_with_id[string]('node_a')
	mut b := new_mvregister_with_id[string]('node_b')
	mut c := new_mvregister_with_id[string]('node_c')
	a.set('a')
	b.set('b')
	c.set('c')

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
		mut ordered := []MVRegister[string]{cap: order.len}
		for index in order {
			ordered << replicas[index]
		}
		merged := merge_mv_in_order(ordered)
		assert merged.values() == ['a', 'b', 'c']
		assert merged.len() == 3
	}
}

fn test_mvregister_associativity_and_idempotence() {
	mut a := new_mvregister_with_id[string]('node_a')
	mut b := new_mvregister_with_id[string]('node_b')
	mut c := new_mvregister_with_id[string]('node_c')
	a.set('a')
	b.set('b')
	c.set('c')

	mut left := a
	left.merge(&b)
	left.merge(&c)
	mut right := b
	right.merge(&c)
	right.merge(&a)
	assert left == right
	assert left.values() == ['a', 'b', 'c']

	mut idempotent := left
	idempotent.merge(&left)
	idempotent.merge(&a)
	assert idempotent == left
	assert idempotent.values() == ['a', 'b', 'c']
}

fn test_mvregister_merge_with_empty() {
	mut empty := new_mvregister_with_id[string]('empty')
	mut filled := new_mvregister_with_id[string]('filled')
	filled.set('value')

	mut a := empty
	a.merge(&filled)
	assert a.values() == ['value']

	mut b := filled
	b.merge(&empty)
	assert b.values() == ['value']
	assert b == filled
	assert empty.len() == 0
}

fn test_mvregister_duplicate_concurrent_values_are_not_deduplicated() {
	mut a := new_mvregister_with_id[string]('node_a')
	mut b := new_mvregister_with_id[string]('node_b')
	a.set('same')
	b.set('same')
	a.merge(&b)
	assert a.values() == ['same', 'same']
	assert a.len() == 2
}

fn test_mvregister_randomized_convergence() {
	mut seed := 12345
	for round in 0 .. 20 {
		mut replicas := []MVRegister[int]{cap: 4}
		for i in 0 .. 4 {
			replicas << new_mvregister_with_id[int]('node_${i}')
		}
		for step in 0 .. 80 {
			seed = (seed * 17 + 13) % 1000003
			op := seed % 3
			if op == 0 {
				idx := (seed >> 3) % 4
				mut r := replicas[idx]
				r.set(round * 1000 + step)
				replicas[idx] = r
			} else {
				dst := (seed >> 4) % 4
				src_idx := (seed >> 8) % 4
				if dst != src_idx {
					mut dst_reg := replicas[dst]
					source := replicas[src_idx]
					dst_reg.merge(&source)
					replicas[dst] = dst_reg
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

fn test_mvregister_equality() {
	mut a := new_mvregister_with_id[string]('same')
	mut b := new_mvregister_with_id[string]('same')
	assert a == b

	a.set('x')
	assert (a == b) == false
	b.set('x')
	assert a == b
	b.set('y')
	assert (a == b) == false

	// Equality compares register state, not the local replica identity.
	mut c := new_mvregister_with_id[string]('node_c')
	mut d := new_mvregister_with_id[string]('node_d')
	c.set('x')
	d.merge(&c)
	assert c == d
}
