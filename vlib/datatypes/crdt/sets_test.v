module crdt

fn test_gset_lookup_and_add() {
	mut gset := new_gset[string]()
	assert gset.len() == 0
	assert gset.lookup('item1') == false

	gset.add('item1')
	assert gset.len() == 1
	assert gset.lookup('item1') == true
	assert gset.lookup('item2') == false

	// Adding duplicate does not increase length
	gset.add('item1')
	assert gset.len() == 1
}

fn test_gset_elements() {
	mut gset := new_gset[int]()
	gset.add(10)
	gset.add(20)
	elems := gset.elements()
	assert elems.len == 2
	assert 10 in elems
	assert 20 in elems
}

fn test_gset_equality_and_merge() {
	mut s1 := new_gset[string]()
	mut s2 := new_gset[string]()

	s1.add('apple')
	s2.add('banana')

	assert (s1 == s2) == false

	s1.merge(&s2)
	assert s1.lookup('apple')
	assert s1.lookup('banana')
	assert s1.len() == 2

	// Idempotent merge
	s1.merge(&s2)
	assert s1.len() == 2

	s2.add('apple')
	assert s1 == s2
}

fn test_orset_basic() {
	mut orset := new_orset[string]()
	assert orset.lookup('item') == false

	orset.add('item')
	assert orset.lookup('item') == true
	assert orset.len() == 1

	orset.remove('item')
	assert orset.lookup('item') == false
	assert orset.len() == 0

	// In OR-Set, re-adding after removal works because a new unique tag is generated
	orset.add('item')
	assert orset.lookup('item') == true
	assert orset.len() == 1
}

fn test_orset_add_wins_concurrent() {
	mut replica_a := new_orset[string]()
	mut replica_b := new_orset[string]()

	// Both replicas start with 'doc' added and synced
	tag1 := replica_a.add('doc')
	replica_b.add_with_tag('doc', tag1)

	assert replica_a.lookup('doc') == true
	assert replica_b.lookup('doc') == true

	// Replica B removes 'doc' (it observes and removes tag1)
	replica_b.remove('doc')
	assert replica_b.lookup('doc') == false

	// Concurrently, Replica A adds 'doc' again (generates tag2, which B has not seen)
	_ := replica_a.add('doc')
	assert replica_a.lookup('doc') == true

	// Merge B into A and A into B
	replica_a.merge(&replica_b)
	replica_b.merge(&replica_a)

	// Add wins! 'doc' should be present because tag2 was not observed by B's removal
	assert replica_a.lookup('doc') == true
	assert replica_b.lookup('doc') == true
	assert replica_a == replica_b
}

fn test_orset_merge_idempotent() {
	mut s1 := new_orset[int]()
	mut s2 := new_orset[int]()

	s1.add(1)
	s2.add(2)

	s1.merge(&s2)
	assert s1.lookup(1)
	assert s1.lookup(2)

	// Idempotency
	s1.merge(&s2)
	assert s1.lookup(1)
	assert s1.lookup(2)
}

fn test_two_phase_set_basic() {
	mut tps := new_two_phase_set[string]()
	assert tps.len() == 0
	assert tps.lookup('test') == false

	tps.add('test')
	assert tps.lookup('test') == true
	assert tps.len() == 1
	assert tps.elements() == ['test']

	tps.remove('test')
	assert tps.lookup('test') == false
	assert tps.len() == 0

	// In a 2P-Set, re-adding after removal does not restore the element
	tps.add('test')
	assert tps.lookup('test') == false
}

fn test_two_phase_set_merge() {
	mut s1 := new_two_phase_set[string]()
	mut s2 := new_two_phase_set[string]()

	s1.add('item1')
	s1.add('item2')

	s2.add('item2')
	s2.remove('item2')
	s2.add('item3')

	assert s1.lookup('item2') == true
	assert s2.lookup('item2') == false

	// Merge s2 into s1: item2 will be removed in s1 because removal wins
	s1.merge(&s2)
	assert s1.lookup('item1') == true
	assert s1.lookup('item2') == false
	assert s1.lookup('item3') == true

	// Commutative merge
	s2.merge(&s1)
	assert s1 == s2
}
