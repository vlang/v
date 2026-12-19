module crdt

import time

fn test_gcounter_increment() {
	mut counter := new_gcounter()
	assert counter.value() == 0
	counter.increment()
	assert counter.value() == 1
	counter.increment_value(5)
	assert counter.value() == 6
}

fn test_gcounter_merge() {
	mut c1 := new_gcounter_with_id('node_a')
	mut c2 := new_gcounter_with_id('node_b')

	c1.increment_value(3)
	c2.increment_value(4)

	assert c1.value() == 3
	assert c2.value() == 4

	// Merge c2 into c1
	c1.merge(&c2)
	assert c1.value() == 7

	// Idempotency: merging again should not change value
	c1.merge(&c2)
	assert c1.value() == 7

	// Commutativity: merging c1 into c2 yields same result
	c2.merge(&c1)
	assert c2.value() == 7
}

fn test_pncounter_basic() {
	mut pn := new_pncounter()
	assert pn.value() == 0
	pn.increment()
	assert pn.value() == 1
	pn.increment_value(10)
	assert pn.value() == 11
	pn.decrement()
	assert pn.value() == 10
	pn.decrement_value(15)
	assert pn.value() == -5
}

fn test_pncounter_merge() {
	mut pn1 := new_pncounter_with_id('node1')
	mut pn2 := new_pncounter_with_id('node2')

	pn1.increment_value(10)
	pn1.decrement_value(2)
	assert pn1.value() == 8

	pn2.increment_value(5)
	pn2.decrement_value(1)
	assert pn2.value() == 4

	// Merge pn2 into pn1: (10 + 5) - (2 + 1) = 12
	pn1.merge(&pn2)
	assert pn1.value() == 12

	// Idempotency: merging again changes nothing
	pn1.merge(&pn2)
	assert pn1.value() == 12

	// Commutativity: merging pn1 into pn2 gives same result
	pn2.merge(&pn1)
	assert pn2.value() == 12
}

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

fn test_lwweset_basic() {
	mut s := new_lwweset[string]()
	assert s.lookup('item') == false

	s.add('item')
	assert s.lookup('item') == true

	time.sleep(1 * time.millisecond)
	s.remove('item')
	assert s.lookup('item') == false

	time.sleep(1 * time.millisecond)
	// Unlike 2P-Set, re-add succeeds in LWW-Element-Set if timestamp is newer
	s.add('item')
	assert s.lookup('item') == true
}

fn test_lwweset_explicit_timestamps_and_bias() {
	mut s_add_wins := new_lwweset_with_bias[string](.add_wins)
	s_add_wins.add_with_time('k', 100)
	s_add_wins.remove_with_time('k', 100)
	// Equal timestamps: add_wins bias means element is present
	assert s_add_wins.lookup('k') == true

	mut s_rm_wins := new_lwweset_with_bias[string](.remove_wins)
	s_rm_wins.add_with_time('k', 100)
	s_rm_wins.remove_with_time('k', 100)
	// Equal timestamps: remove_wins bias means element is absent
	assert s_rm_wins.lookup('k') == false
}

fn test_lwweset_merge() {
	mut s1 := new_lwweset[string]()
	mut s2 := new_lwweset[string]()

	s1.add_with_time('apple', 10)
	s1.remove_with_time('banana', 20)

	s2.remove_with_time('apple', 15)
	s2.add_with_time('banana', 25)

	// Merge s2 into s1
	s1.merge(&s2)

	// apple was removed at t=15 > t=10
	assert s1.lookup('apple') == false

	// banana was added at t=25 > t=20
	assert s1.lookup('banana') == true

	// Commutativity
	s2.merge(&s1)
	assert s1 == s2
}

fn test_gcounter_rejects_negative_increment() {
	mut counter := new_gcounter_with_id('node_a')
	counter.increment_value(2)
	defer {
		message := recover() or { panic('expected negative increment panic') }
		assert message == 'cannot decrement a GCounter'
		assert counter.value() == 2
	}
	counter.increment_value(-1)
}
