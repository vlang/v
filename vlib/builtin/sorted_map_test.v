// Tests for the SortedMap B-tree used internally by builtin helpers.

fn test_sorted_map_empty() {
	mut m := new_sorted_map(0, int(sizeof(int)))
	assert m.len == 0
	assert m.keys() == []string{}
	assert !m.exists('missing')
	mut out := 7
	assert !m.get('missing', &out)
	assert out == 7
	m.delete('missing')
	assert m.len == 0
	m.free()
}

fn test_sorted_map_set_get_and_keys() {
	mut m := new_sorted_map(0, int(sizeof(int)))
	keys := ['delta', 'alpha', 'charlie', 'bravo', 'echo']
	mut values := [4, 1, 2, 0, 3]
	for i, key in keys {
		unsafe { m.set(key, &values[i]) }
	}
	assert m.len == keys.len
	for i, key in keys {
		mut out := -1
		assert m.get(key, &out)
		assert out == values[i]
		assert m.exists(key)
	}
	assert m.keys() == ['alpha', 'bravo', 'charlie', 'delta', 'echo']
	// Setting an existing key updates the value without growing the map.
	mut value := 42
	m.set('alpha', &value)
	assert m.len == keys.len
	mut out := 0
	assert m.get('alpha', &out)
	assert out == 42
	m.free()
}

fn test_sorted_map_many_keys_force_node_splits() {
	mut m := new_sorted_map(0, int(sizeof(int)))
	mut expected := []string{cap: 300}
	mut values := []int{cap: 300}
	for i in 0 .. 300 {
		key := 'key_${i:03d}'
		expected << key
		values << i
		unsafe { m.set(key, &values[i]) }
	}
	expected.sort()
	assert m.len == 300
	assert m.keys() == expected
	for i in 0 .. 300 {
		mut out := -1
		assert m.get('key_${i:03d}', &out)
		assert out == i
	}
	m.free()
}

fn test_sorted_map_delete() {
	mut m := new_sorted_map(0, int(sizeof(int)))
	for i in 0 .. 100 {
		key := 'k${i:03d}'
		m.set(key, &i)
	}
	assert m.len == 100
	// Delete from the middle and both ends, so the tree borrows from
	// siblings and merges nodes on the way down.
	for i in [50, 0, 99, 25, 75, 1, 98] {
		m.delete('k${i:03d}')
		assert !m.exists('k${i:03d}')
	}
	// Deleting a key that is not there changes nothing.
	m.delete('missing')
	assert m.len == 93
	keys := m.keys()
	assert keys.len == 93
	assert keys[0] == 'k002'
	assert keys[keys.len - 1] == 'k097'
	for i in 2 .. 98 {
		if i in [25, 50, 75] {
			continue
		}
		assert 'k${i:03d}' in keys
	}
	m.free()
}

fn test_sorted_map_delete_all() {
	mut m := new_sorted_map(0, int(sizeof(int)))
	for i in 0 .. 64 {
		key := 'd${i:03d}'
		m.set(key, &i)
	}
	// Removing every key collapses the root back to an empty leaf.
	for i in 0 .. 64 {
		m.delete('d${i:03d}')
	}
	assert m.len == 0
	assert m.keys() == []string{}
	assert !m.exists('d000')
	m.free()
}

fn test_sorted_map_init_from_arrays() {
	keys := ['b', 'a', 'c']
	values := [int(2), 1, 3]
	mut m := unsafe {
		new_sorted_map_init(keys.len, int(sizeof(int)), &string(keys.data), values.data)
	}
	assert m.len == 3
	assert m.keys() == ['a', 'b', 'c']
	mut out := 0
	assert m.get('a', &out) && out == 1
	assert m.get('b', &out) && out == 2
	assert m.get('c', &out) && out == 3
	m.free()
}
