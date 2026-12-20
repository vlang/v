module crdt

fn test_rga_initial_state_and_errors() ! {
	mut rga := new_rga[string]()
	assert rga.id().len > 0
	assert rga.len() == 0
	assert rga.is_empty()
	assert rga.values() == []string{}
	assert rga.ids() == []Dot{}

	mut named := new_rga_with_id[int]('node_a')
	assert named.id() == 'node_a'
	assert named.is_empty()

	if _ := named.value_at(0) {
		return error('expected value_at on empty RGA to fail')
	} else {
		assert err.msg() == 'crdt: RGA index 0 out of bounds for length 0'
	}
	if _ := named.delete_at(0) {
		return error('expected delete_at on empty RGA to fail')
	} else {
		assert err.msg() == 'crdt: RGA delete index 0 out of bounds for length 0'
	}
	if _ := named.insert(-1, 1) {
		return error('expected negative insert index to fail')
	} else {
		assert err.msg() == 'crdt: RGA insert index -1 out of bounds for length 0'
	}
	if _ := named.insert(1, 1) {
		return error('expected out-of-range insert index to fail')
	} else {
		assert err.msg() == 'crdt: RGA insert index 1 out of bounds for length 0'
	}
	assert named.is_empty()
}

fn test_rga_insert_delete_and_index_errors() ! {
	mut rga := new_rga_with_id[string]('node_a')
	a := rga.insert(0, 'a')!
	b := rga.insert(1, 'b')!
	c := rga.insert(1, 'c')!
	assert a == new_dot('node_a', 1)
	assert b == new_dot('node_a', 2)
	assert c == new_dot('node_a', 3)
	assert rga.values() == ['a', 'c', 'b']
	assert rga.ids() == [a, c, b]
	assert rga.len() == 3
	assert rga.value_at(0)! == 'a'
	assert rga.value_at(1)! == 'c'
	assert rga.value_at(2)! == 'b'

	assert rga.delete_at(1)! == 'c'
	assert rga.values() == ['a', 'b']
	assert rga.ids() == [new_dot('node_a', 1), new_dot('node_a', 2)]
	assert rga.len() == 2
	assert rga.nodes.len == 3

	// Inserting at visible index 1 goes after the tombstoned 'c' anchor, before 'b'.
	d := rga.insert(1, 'd')!
	assert d == new_dot('node_a', 4)
	assert rga.values() == ['a', 'd', 'b']

	if _ := rga.value_at(3) {
		return error('expected value_at beyond live length to fail')
	} else {
		assert err.msg() == 'crdt: RGA index 3 out of bounds for length 3'
	}
	if _ := rga.delete_at(-1) {
		return error('expected negative delete index to fail')
	} else {
		assert err.msg() == 'crdt: RGA delete index -1 out of bounds for length 3'
	}
	if _ := rga.insert(4, 'x') {
		return error('expected out-of-range insert to fail')
	} else {
		assert err.msg() == 'crdt: RGA insert index 4 out of bounds for length 3'
	}
	assert rga.values() == ['a', 'd', 'b']
}

fn test_rga_concurrent_inserts_converge_deterministically() {
	mut a := new_rga_with_id[string]('node_a')
	mut b := new_rga_with_id[string]('node_b')
	a.insert(0, 'a')!
	b.insert(0, 'b')!

	mut ab := new_rga_with_id[string]('observer_ab')
	ab.merge(&a)
	ab.merge(&b)
	mut ba := new_rga_with_id[string]('observer_ba')
	ba.merge(&b)
	ba.merge(&a)
	assert ab == ba
	assert ab.values() == ['b', 'a']
	assert ab.len() == 2
}

fn test_rga_concurrent_append_after_shared_prefix() {
	mut a := new_rga_with_id[string]('node_a')
	mut b := new_rga_with_id[string]('node_b')
	a.insert(0, 'base')!
	b.merge(&a)
	a.insert(1, 'from_a')!
	b.insert(1, 'from_b')!

	mut ab := new_rga_with_id[string]('observer_ab')
	ab.merge(&a)
	ab.merge(&b)
	mut ba := new_rga_with_id[string]('observer_ba')
	ba.merge(&b)
	ba.merge(&a)
	assert ab == ba
	assert ab.values() == ['base', 'from_b', 'from_a']
}

fn test_rga_delete_survives_merge_and_keeps_children() {
	mut a := new_rga_with_id[string]('node_a')
	mut b := new_rga_with_id[string]('node_b')
	a.insert(0, 'a')!
	a.insert(1, 'b')!
	b.merge(&a)
	b.insert(1, 'c')!
	assert b.values() == ['a', 'c', 'b']
	assert a.delete_at(0)! == 'a'
	assert a.values() == ['b']

	a.merge(&b)
	b.merge(&a)
	assert a == b
	assert a.values() == ['c', 'b']
	assert !a.values().contains('a')
	assert a.len() == 2
}

fn test_rga_duplicate_id_delete_wins() {
	mut a := new_rga_with_id[string]('node_a')
	mut b := new_rga_with_id[string]('node_b')
	a.insert(0, 'x')!
	b.merge(&a)
	assert a.delete_at(0)! == 'x'
	a.merge(&b)
	b.merge(&a)
	assert a == b
	assert a.is_empty()
	assert a.values() == []string{}
}

fn test_rga_merge_laws_and_generic_int() {
	mut a := new_rga_with_id[int]('node_a')
	mut b := new_rga_with_id[int]('node_b')
	mut c := new_rga_with_id[int]('node_c')
	a.insert(0, 1)!
	a.insert(1, 2)!
	b.insert(0, 3)!
	c.insert(0, 4)!
	c.delete_at(0)!

	mut left := new_rga_with_id[int]('left')
	left.merge(&a)
	left.merge(&b)
	left.merge(&c)

	mut bc := new_rga_with_id[int]('bc')
	bc.merge(&b)
	bc.merge(&c)
	mut right := new_rga_with_id[int]('right')
	right.merge(&a)
	right.merge(&bc)
	assert left == right
	assert left.len() == 3
	assert left.values().contains(1)
	assert left.values().contains(2)
	assert left.values().contains(3)
	assert !left.values().contains(4)

	mut idempotent := new_rga_with_id[int]('idempotent')
	idempotent.merge(&left)
	idempotent.merge(&left)
	assert idempotent == left
}

fn test_rga_insert_after_deleted_prefix_and_after_empty() ! {
	mut rga := new_rga_with_id[string]('node_a')
	rga.insert(0, 'a')!
	rga.delete_at(0)!
	assert rga.is_empty()
	rga.insert(0, 'b')!
	assert rga.values() == ['b']
	rga.insert(0, 'c')!
	assert rga.values() == ['c', 'b']
	rga.delete_at(1)!
	assert rga.values() == ['c']
	rga.insert(1, 'd')!
	assert rga.values() == ['c', 'd']
	rga.delete_at(0)!
	assert rga.values() == ['d']
}
