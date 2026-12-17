module datatypes

fn test_bimap_initial_state() {
	m := new_bimap[string, int]()
	assert m.len() == 0
	assert m.is_empty() == true
	assert m.get('missing') == none
	assert m.get_key(999) == none
	assert m.contains_key('missing') == false
	assert m.contains_value(999) == false
	assert m.keys().len == 0
	assert m.values().len == 0
}

fn test_bimap_set_get_and_contains() {
	mut m := new_bimap[string, int]()
	m.set('one', 1)!
	m.set('two', 2)!
	m.set('three', 3)!

	assert m.len() == 3
	assert m.is_empty() == false
	assert m.contains_key('one') == true
	assert m.contains_key('four') == false
	assert m.contains_value(2) == true
	assert m.contains_value(4) == false
	assert m.get('one') or { -1 } == 1
	assert m.get('two') or { -1 } == 2
	assert m.get('three') or { -1 } == 3
	assert m.get('missing') == none
	assert m.get_key(1) or { '' } == 'one'
	assert m.get_key(2) or { '' } == 'two'
	assert m.get_key(3) or { '' } == 'three'
	assert m.get_key(4) == none

	// Setting the same pair again is a no-op.
	m.set('two', 2)!
	assert m.len() == 3
	assert m.keys() == ['one', 'two', 'three']
	assert m.values() == [1, 2, 3]
}

fn test_bimap_zero_and_empty_values_are_present() {
	mut m := new_bimap[string, int]()
	m.set('', 0)!
	assert m.contains_key('') == true
	assert m.contains_value(0) == true
	assert m.get('') != none
	assert m.get('') or { -1 } == 0
	assert m.get_key(0) != none
	assert m.get_key(0) or { 'missing' } == ''

	mut s := new_bimap[string, string]()
	s.set('empty', '')!
	assert s.contains_value('') == true
	assert s.get('empty') or { 'fallback' } == ''
	m.set('zero', 0) or {
		assert err.msg() == 'datatypes: BiMap value is already mapped to another key'
	}
	assert m.contains_key('zero') == false
}

fn test_bimap_rebinding_key_value_preserves_bijection() {
	mut m := new_bimap[string, int]()
	m.set('a', 1)!
	m.set('a', 2)!
	assert m.len() == 1
	assert m.get('a') or { -1 } == 2
	assert m.get_key(1) == none
	assert m.contains_value(1) == false
	assert m.get_key(2) or { '' } == 'a'

	// The released value can now be assigned to another key.
	m.set('b', 1)!
	assert m.len() == 2
	assert m.get_key(1) or { '' } == 'b'
	assert m.get_key(2) or { '' } == 'a'
	assert m.keys() == ['a', 'b']
	assert m.values() == [2, 1]
}

fn test_bimap_conflicts_return_errors_without_changing_state() ! {
	mut m := new_bimap[string, int]()
	m.set('a', 1)!
	m.set('b', 2)!

	if _ := m.set('c', 1) {
		return error('expected duplicate value to fail')
	} else {
		assert err.msg() == 'datatypes: BiMap value is already mapped to another key'
	}
	assert m.len() == 2
	assert m.contains_key('c') == false
	assert m.get('a') or { -1 } == 1
	assert m.get('b') or { -1 } == 2
	assert m.get_key(1) or { '' } == 'a'
	assert m.get_key(2) or { '' } == 'b'

	// Rebinding an existing key to a value owned by another key is rejected too.
	if _ := m.set('a', 2) {
		return error('expected duplicate value on update to fail')
	} else {
		assert err.msg() == 'datatypes: BiMap value is already mapped to another key'
	}
	assert m.len() == 2
	assert m.get('a') or { -1 } == 1
	assert m.get('b') or { -1 } == 2
	assert m.get_key(1) or { '' } == 'a'
	assert m.get_key(2) or { '' } == 'b'
}

fn test_bimap_delete_and_delete_value() {
	mut m := new_bimap[string, int]()
	m.set('a', 1)!
	m.set('b', 2)!
	m.set('c', 3)!

	assert m.delete('missing') == false
	assert m.delete('b') == true
	assert m.delete('b') == false
	assert m.len() == 2
	assert m.contains_key('b') == false
	assert m.contains_value(2) == false
	assert m.get_key(2) == none
	assert m.keys() == ['a', 'c']

	assert m.delete_value(99) == false
	assert m.delete_value(3) == true
	assert m.delete_value(3) == false
	assert m.len() == 1
	assert m.contains_key('c') == false
	assert m.contains_value(3) == false
	assert m.get('a') or { -1 } == 1

	// Deleted keys and values can be inserted again.
	m.set('b', 2)!
	m.set('c', 3)!
	assert m.len() == 3
	assert m.get_key(2) or { '' } == 'b'
	assert m.get_key(3) or { '' } == 'c'
	assert m.keys() == ['a', 'b', 'c']
}

fn test_bimap_clear() {
	mut m := new_bimap[string, int]()
	m.set('a', 1)!
	m.set('b', 2)!
	m.clear()
	assert m.len() == 0
	assert m.is_empty() == true
	assert m.get('a') == none
	assert m.get_key(1) == none
	assert m.keys().len == 0
	assert m.values().len == 0
	m.set('c', 3)!
	assert m.len() == 1
	assert m.get('c') or { -1 } == 3
}

fn test_bimap_insertion_order_and_values_alignment() {
	mut m := new_bimap[string, int]()
	m.set('first', 10)!
	m.set('second', 20)!
	m.set('third', 30)!
	assert m.keys() == ['first', 'second', 'third']
	assert m.values() == [10, 20, 30]

	// Updating an existing key keeps its position.
	m.set('second', 25)!
	assert m.keys() == ['first', 'second', 'third']
	assert m.values() == [10, 25, 30]

	// Deleting and reinserting moves the key to the end.
	assert m.delete('first') == true
	m.set('first', 11)!
	assert m.keys() == ['second', 'third', 'first']
	assert m.values() == [25, 30, 11]
	for key in m.keys() {
		assert m.contains_key(key)
		value := m.get(key) or { -1 }
		assert m.contains_value(value)
		assert m.get_key(value) or { '' } == key
	}
}

fn test_bimap_same_type_keys_and_values() {
	mut m := new_bimap[int, int]()
	m.set(1, 1)!
	assert m.get(1) or { -1 } == 1
	assert m.get_key(1) or { -1 } == 1

	m.set(1, 2)!
	assert m.get(1) or { -1 } == 2
	assert m.get_key(1) == none
	assert m.get_key(2) or { -1 } == 1

	// Swapped mappings remain valid when keys and values share a type.
	m.set(2, 1)!
	assert m.len() == 2
	assert m.get(1) or { -1 } == 2
	assert m.get(2) or { -1 } == 1
	assert m.get_key(1) or { -1 } == 2
	assert m.get_key(2) or { -1 } == 1
}

fn test_bimap_copy_is_independent() {
	mut original := new_bimap[string, int]()
	original.set('a', 1)!
	original.set('b', 2)!
	mut copied := original.copy()
	assert copied == original
	assert copied.len() == 2
	assert copied.get('a') or { -1 } == 1
	assert copied.get_key(2) or { '' } == 'b'

	copied.set('c', 3)!
	assert copied.len() == 3
	assert original.len() == 2
	assert original.contains_key('c') == false
	assert original.get_key(3) == none

	assert copied.delete('a') == true
	assert original.contains_key('a') == true
	assert original.get('a') or { -1 } == 1

	original.set('b', 20)!
	assert copied.get('b') or { -1 } == 2
	assert original.get('b') or { -1 } == 20
}

fn test_bimap_equality() {
	mut a := new_bimap[string, int]()
	mut b := new_bimap[string, int]()
	assert a == b
	a.set('x', 1)!
	a.set('y', 2)!
	assert a != b
	b.set('y', 2)!
	b.set('x', 1)!
	assert a == b
	assert b == a
	b.set('x', 3)!
	assert a != b
	b.set('z', 1)!
	assert a != b
	assert a.len() != b.len()
}

fn test_bimap_invariant_under_rounds() {
	mut m := new_bimap[int, int]()
	for round in 0 .. 5 {
		for key in 0 .. 30 {
			m.set(key, round * 100 + key)!
		}
		assert m.len() == 30
		assert m.keys().len == 30
		assert m.values().len == 30
		for key in 0 .. 30 {
			value := round * 100 + key
			assert m.get(key) or { -1 } == value
			assert m.get_key(value) or { -1 } == key
			assert m.contains_key(key)
			assert m.contains_value(value)
		}
		// Release half of the value space for the next round's rebinding.
		for key in 0 .. 30 {
			if key % 2 == 0 {
				assert m.delete(key) == true
			}
		}
		assert m.len() == 15
		for key in 0 .. 30 {
			value := round * 100 + key
			if key % 2 == 0 {
				assert !m.contains_key(key)
				assert !m.contains_value(value)
			} else {
				assert m.get(key) or { -1 } == value
				assert m.get_key(value) or { -1 } == key
			}
		}
		for key in 0 .. 30 {
			if key % 2 == 0 {
				m.set(key, (round + 1) * 100 + key)!
			}
		}
		for key in 0 .. 30 {
			value := if key % 2 == 0 { (round + 1) * 100 + key } else { round * 100 + key }
			assert m.get(key) or { -1 } == value
			assert m.get_key(value) or { -1 } == key
		}
	}
}

fn test_bimap_equality_compares_pairs() {
	mut a := new_bimap[string, int]()
	mut b := new_bimap[string, int]()
	a.set('x', 1)!
	b.set('x', 2)!
	assert (a == b) == false, 'the same key with another value is not equal'
	assert b.delete('x')
	assert (a == b) == false, 'different sizes are not equal'
}
