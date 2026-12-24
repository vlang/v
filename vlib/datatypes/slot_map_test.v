module datatypes

fn slot_map_must_get[T](m &SlotMap[T], key SlotKey) T {
	return *(m.get(key) or { panic('expected live slot in test') })
}

fn test_slot_map_initial_state() {
	mut m := new_slot_map[int]()
	assert m.len() == 0
	assert m.is_empty() == true
	assert m.keys().len == 0
	assert m.values().len == 0
	assert m.contains(SlotKey{
		index:      0
		generation: 1
	}) == false
	if _ := m.get(SlotKey{
		index:      0
		generation: 1
	}) {
		assert false
	}
	assert m.remove(SlotKey{
		index:      0
		generation: 1
	}) == none
	assert m.set(SlotKey{
		index:      0
		generation: 1
	}, 5) == false
}

fn test_slot_map_insert_get_set_and_contains() {
	mut m := new_slot_map[string]()
	k1 := m.insert('alpha')
	k2 := m.insert('beta')
	k3 := m.insert('gamma')
	assert m.len() == 3
	assert m.is_empty() == false
	assert k1 != k2 && k2 != k3 && k1 != k3
	assert m.contains(k1) == true
	assert m.contains(k2) == true
	assert m.contains(k3) == true
	assert slot_map_must_get(&m, k1) == 'alpha'
	assert slot_map_must_get(&m, k2) == 'beta'
	assert slot_map_must_get(&m, k3) == 'gamma'
	assert m.values() == ['alpha', 'beta', 'gamma']
	keys := m.keys()
	assert keys == [k1, k2, k3]

	assert m.set(k2, 'BETA') == true
	assert slot_map_must_get(&m, k2) == 'BETA'
	assert slot_map_must_get(&m, k1) == 'alpha'
	assert m.len() == 3
}

fn test_slot_map_zero_and_empty_values_are_live() {
	mut m := new_slot_map[int]()
	k := m.insert(0)
	assert m.contains(k)
	assert m.get(k) != none
	assert slot_map_must_get(&m, k) == 0
	assert m.set(k, -5) == true
	assert slot_map_must_get(&m, k) == -5

	mut s := new_slot_map[string]()
	ks := s.insert('')
	assert s.contains(ks)
	assert s.get(ks) != none
	assert slot_map_must_get(&s, ks) == ''
	assert s.set(ks, 'changed') == true
	assert slot_map_must_get(&s, ks) == 'changed'
}

fn test_slot_map_remove_and_stale_handles() {
	mut m := new_slot_map[string]()
	k1 := m.insert('first')
	k2 := m.insert('second')
	assert (m.remove(k1) or { panic('expected live slot to remove in test') }) == 'first'
	assert m.len() == 1
	assert m.contains(k1) == false
	assert m.contains(k2) == true
	assert m.get(k1) == none
	assert m.remove(k1) == none
	assert m.set(k1, 'stale') == false
	assert slot_map_must_get(&m, k2) == 'second'
	keys := m.keys()
	assert keys.len == 1
	assert keys[0] == k2
	assert m.values() == ['second']
}

fn test_slot_map_slot_reuse_increments_generation() {
	mut m := new_slot_map[string]()
	k1 := m.insert('a')
	assert k1.index == 0
	assert k1.generation == 1
	assert (m.remove(k1) or { panic('expected live slot to remove in test') }) == 'a'

	k2 := m.insert('b')
	assert k2.index == 0
	assert k2.generation == 2
	assert k2 != k1
	assert m.contains(k1) == false
	assert m.contains(k2) == true
	assert m.get(k1) == none
	assert m.set(k1, 'old') == false
	assert m.remove(k1) == none
	assert slot_map_must_get(&m, k2) == 'b'

	assert (m.remove(k2) or { panic('expected live slot to remove in test') }) == 'b'
	k3 := m.insert('c')
	assert k3.index == 0
	assert k3.generation == 3
	assert m.contains(k1) == false
	assert m.contains(k2) == false
	assert slot_map_must_get(&m, k3) == 'c'
}

fn test_slot_map_reuses_freed_slots_in_stack_order() {
	mut m := new_slot_map[string]()
	k1 := m.insert('a')
	k2 := m.insert('b')
	assert (m.remove(k1) or { panic('expected live slot to remove in test') }) == 'a'
	assert (m.remove(k2) or { panic('expected live slot to remove in test') }) == 'b'
	k3 := m.insert('c')
	k4 := m.insert('d')
	assert m.len() == 2
	assert k3 != k4
	assert m.get(k1) == none
	assert m.get(k2) == none
	assert m.contains(k3) == true
	assert m.contains(k4) == true
	k3_value := slot_map_must_get(&m, k3)
	k4_value := slot_map_must_get(&m, k4)
	assert (k3_value == 'c' && k4_value == 'd') || (k3_value == 'd' && k4_value == 'c')
}

fn test_slot_map_clear_invalidates_all_keys() {
	mut m := new_slot_map[string]()
	k1 := m.insert('one')
	k2 := m.insert('two')
	_ := m.remove(k1) or { panic('expected live slot in test') }
	assert m.len() == 1
	m.clear()
	assert m.is_empty() == true
	assert m.len() == 0
	assert m.keys().len == 0
	assert m.values().len == 0
	assert m.contains(k1) == false
	assert m.contains(k2) == false
	assert m.get(k1) == none
	assert m.get(k2) == none
	assert m.remove(k1) == none
	assert m.remove(k2) == none
	assert m.set(k2, 'stale') == false

	k3 := m.insert('three')
	assert m.len() == 1
	assert m.contains(k3) == true
	assert m.contains(k1) == false
	assert m.contains(k2) == false
	assert m.get(k1) == none
	assert m.get(k2) == none
	assert slot_map_must_get(&m, k3) == 'three'

	// Clearing an empty map is a no-op.
	m.clear()
	assert m.is_empty() == true
	assert m.contains(k3) == false
	m.clear()
	assert m.is_empty() == true
}

fn test_slot_map_invalid_keys_are_rejected() {
	mut m := new_slot_map[int]()
	k := m.insert(10)
	invalid_keys := [
		SlotKey{
			index:      -1
			generation: 1
		},
		SlotKey{
			index:      99
			generation: 1
		},
		SlotKey{
			index:      k.index
			generation: 0
		},
		SlotKey{
			index:      k.index
			generation: k.generation + 1
		},
	]
	for invalid in invalid_keys {
		assert m.contains(invalid) == false
		assert m.get(invalid) == none
		assert m.set(invalid, 1) == false
		assert m.remove(invalid) == none
	}
	assert m.len() == 1
	assert slot_map_must_get(&m, k) == 10
}

struct SlotMapEntry {
	name  string
	count int
}

fn test_slot_map_struct_values() {
	mut m := new_slot_map[SlotMapEntry]()
	k := m.insert(SlotMapEntry{
		name:  'alpha'
		count: 1
	})
	entry := slot_map_must_get(&m, k)
	assert entry.name == 'alpha'
	assert entry.count == 1
	assert m.set(k, SlotMapEntry{
		name:  'beta'
		count: 2
	}) == true
	updated := slot_map_must_get(&m, k)
	assert updated.name == 'beta'
	assert updated.count == 2
	removed := (m.remove(k) or { panic('expected live slot to remove in test') })
	assert removed.name == 'beta'
	assert removed.count == 2
	assert m.is_empty() == true
}

fn test_slot_map_many_operations_keep_handles_valid() {
	mut m := new_slot_map[int]()
	mut keys := []SlotKey{}
	for i in 0 .. 100 {
		k := m.insert(i)
		keys << k
	}
	assert m.len() == 100
	assert m.keys().len == 100
	assert m.values().len == 100
	for i in 0 .. 100 {
		assert m.contains(keys[i]) == true
		assert slot_map_must_get(&m, keys[i]) == i
	}

	for i in 0 .. 100 {
		if i % 2 == 0 {
			assert (m.remove(keys[i]) or { panic('expected live slot to remove in test') }) == i
		}
	}
	assert m.len() == 50
	for i in 0 .. 50 {
		k := m.insert(100 + i)
		keys << k
	}
	assert m.len() == 100
	for i in 0 .. 50 {
		assert m.contains(keys[i * 2]) == false
		assert m.get(keys[i * 2]) == none
		assert slot_map_must_get(&m, keys[100 + i]) == 100 + i
	}
	for i in 0 .. 50 {
		assert (m.remove(keys[i * 2 + 1]) or { panic('expected live slot to remove in test') }) == i * 2 + 1
	}
	for i in 0 .. 50 {
		assert (m.remove(keys[100 + i]) or { panic('expected live slot to remove in test') }) == 100 + i
	}
	assert m.is_empty() == true
	assert m.len() == 0
	assert m.keys().len == 0
	// All previously issued handles became stale.
	for k in keys {
		assert m.contains(k) == false
	}
}
