module datatypes

// btree_string_keys returns `count` string keys in a deterministic
// pseudo-shuffled order (7919 is coprime to `count`, so it is a permutation).
fn btree_string_keys(count int) []string {
	mut keys := []string{cap: count}
	for i in 0 .. count {
		keys << 'key-${(i * 7919) % count:03d}'
	}
	return keys
}

// btree_sorted_string_keys returns the same key space in ascending order.
fn btree_sorted_string_keys(count int) []string {
	mut keys := []string{cap: count}
	for i in 0 .. count {
		keys << 'key-${i:03d}'
	}
	return keys
}

fn test_btree_string_keys_split_borrow_and_merge() {
	mut m := new_btree[string, int]()
	keys := btree_string_keys(300)
	sorted := btree_sorted_string_keys(300)
	for i, key in keys {
		m.set(key, i)
	}
	assert m.len() == 300
	assert m.keys() == sorted
	assert (m.min_key() or { '' }) == 'key-000'
	assert (m.max_key() or { '' }) == 'key-299'
	for i, key in keys {
		assert m.get(key) or { -1 } == i
	}
	assert m.range_keys('key-100', 'key-109') == sorted[100..110]
	// Deleting every second key in shuffled order mixes borrows from both
	// siblings with merges; deleting the rest in descending order favours the
	// predecessor side and finally collapses the root.
	for i, key in keys {
		if i % 2 == 0 {
			assert m.delete(key)
		}
	}
	assert m.len() == 150
	for i, key in keys {
		if i % 2 == 0 {
			assert m.get(key) == none
		} else {
			assert m.get(key) or { -1 } == i
		}
	}
	for i := keys.len - 1; i >= 0; i-- {
		if i % 2 == 1 {
			assert m.delete(keys[i])
		}
	}
	assert m.is_empty()
	assert m.keys() == []string{}
	assert m.min_key() == none
	assert m.max_key() == none
	assert m.delete('missing') == false
	m.set('again', 7)
	assert m.get('again') or { -1 } == 7
}

fn test_btreeset_string_split_borrow_and_merge() {
	mut s := new_btree_set[string]()
	keys := btree_string_keys(300)
	sorted := btree_sorted_string_keys(300)
	for key in keys {
		assert s.add(key)
	}
	assert s.len() == 300
	assert !s.is_empty()
	assert (s.min() or { '' }) == 'key-000'
	assert (s.max() or { '' }) == 'key-299'
	assert s.range('key-000', 'key-009') == sorted[..10]
	for key in keys {
		assert !s.add(key), 'a duplicate add must not grow the set'
	}
	for i, key in keys {
		if i % 3 != 0 {
			assert s.remove(key)
		}
	}
	assert s.len() == 100
	for i, key in keys {
		assert s.contains(key) == (i % 3 == 0)
	}
	for i, key in keys {
		if i % 3 == 0 {
			assert s.remove(key)
		}
	}
	assert s.is_empty()
	assert s.min() == none
	assert s.max() == none
	assert !s.remove('missing')
}
