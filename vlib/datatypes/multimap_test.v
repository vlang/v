module datatypes

struct MultiMapItem {
	name  string
	count int
}

fn test_multimap_initial_state() {
	mut m := new_multimap[string, int]()
	assert m.len() == 0
	assert m.key_count() == 0
	assert m.is_empty() == true
	assert m.keys().len == 0
	assert m.get('missing').len == 0
	assert m.contains('missing') == false
	assert m.contains_value('missing', 1) == false
	assert m.value_count('missing') == 0
	assert m.remove_one('missing', 1) == false
	assert m.remove_all('missing').len == 0
}

fn test_multimap_add_get_duplicates_and_counts() {
	mut m := new_multimap[string, int]()
	m.add('a', 1)
	m.add('a', 2)
	m.add('a', 1)
	m.add('b', 3)
	assert m.len() == 4
	assert m.key_count() == 2
	assert m.is_empty() == false
	assert m.keys() == ['a', 'b']
	assert m.contains('a') && m.contains('b')
	assert !m.contains('c')
	assert m.get('a') == [1, 2, 1]
	assert m.get('b') == [3]
	assert m.get('c').len == 0
	assert m.value_count('a') == 3
	assert m.value_count('b') == 1
	assert m.value_count('c') == 0
	assert m.contains_value('a', 1)
	assert m.contains_value('a', 2)
	assert m.contains_value('a', 3) == false
	assert m.contains_value('b', 3)
	assert m.contains_value('b', 1) == false

	// Adding to an existing key keeps its key position.
	m.add('a', 4)
	assert m.keys() == ['a', 'b']
	assert m.get('a') == [1, 2, 1, 4]
	assert m.len() == 5
}

fn test_multimap_empty_and_zero_values() {
	mut strings := new_multimap[string, string]()
	strings.add('', '')
	strings.add('', 'x')
	assert strings.key_count() == 1
	assert strings.contains('')
	assert strings.contains_value('', '')
	assert strings.get('') == ['', 'x']
	assert strings.len() == 2

	mut ints := new_multimap[int, int]()
	ints.add(0, 0)
	ints.add(0, -1)
	assert ints.get(0) == [0, -1]
	assert ints.contains_value(0, 0)
	assert ints.value_count(0) == 2

	mut mixed := new_multimap[string, MultiMapItem]()
	mixed.add('items', MultiMapItem{
		name:  'one'
		count: 1
	})
	mixed.add('items', MultiMapItem{
		name:  'two'
		count: 2
	})
	items := mixed.get('items')
	assert items.len == 2
	assert items[0].name == 'one' && items[0].count == 1
	assert items[1].name == 'two' && items[1].count == 2
	assert mixed.contains_value('items', MultiMapItem{
		name:  'two'
		count: 2
	})
	assert !mixed.contains_value('items', MultiMapItem{
		name:  'two'
		count: 3
	})
}

fn test_multimap_get_returns_independent_copy() {
	mut m := new_multimap[string, int]()
	m.add('a', 1)
	m.add('a', 2)
	mut values := m.get('a')
	values << 99
	assert m.get('a') == [1, 2]
	assert m.len() == 2
}

fn test_multimap_add_all() {
	mut m := new_multimap[string, int]()
	m.add_all('empty', [])
	assert m.is_empty() == true
	assert !m.contains('empty')
	assert m.key_count() == 0
	assert m.len() == 0

	m.add('a', 1)
	m.add_all('a', [2, 3, 2])
	assert m.get('a') == [1, 2, 3, 2]
	assert m.len() == 4
	assert m.key_count() == 1
	m.add_all('b', [10, 20])
	assert m.keys() == ['a', 'b']
	assert m.get('b') == [10, 20]
	assert m.len() == 6
	assert m.key_count() == 2
}

fn test_multimap_remove_one() {
	mut m := new_multimap[string, int]()
	m.add_all('a', [1, 2, 1, 3])
	assert m.remove_one('a', 1) == true
	assert m.get('a') == [2, 1, 3]
	assert m.len() == 3
	assert m.value_count('a') == 3

	assert m.remove_one('a', 99) == false
	assert m.get('a') == [2, 1, 3]
	assert m.len() == 3
	assert m.remove_one('missing', 1) == false

	assert m.remove_one('a', 1) == true
	assert m.get('a') == [2, 3]
	assert m.remove_one('a', 2) == true
	assert m.get('a') == [3]
	assert m.contains('a') == true
	assert m.remove_one('a', 3) == true
	// Removing the last value deletes the key.
	assert m.contains('a') == false
	assert m.keys().len == 0
	assert m.key_count() == 0
	assert m.len() == 0
	assert m.is_empty() == true
	assert m.remove_one('a', 3) == false
}

fn test_multimap_remove_all_and_reinsert_order() {
	mut m := new_multimap[string, int]()
	m.add_all('a', [1, 2, 1])
	m.add_all('b', [10, 20])
	m.add_all('c', [30])
	assert m.remove_all('missing').len == 0
	removed := m.remove_all('b')
	assert removed == [10, 20]
	assert m.contains('b') == false
	assert m.get('b').len == 0
	assert m.value_count('b') == 0
	assert m.len() == 4
	assert m.key_count() == 2
	assert m.keys() == ['a', 'c']
	assert m.get('a') == [1, 2, 1]
	assert m.get('c') == [30]

	// Re-adding a removed key appends it at the end.
	m.add('b', 40)
	assert m.keys() == ['a', 'c', 'b']
	assert m.len() == 5
	assert m.key_count() == 3
}

fn test_multimap_clear_and_copy_are_independent() {
	mut original := new_multimap[string, int]()
	original.add_all('a', [1, 2])
	original.add_all('b', [3])
	mut copied := original.copy()
	assert copied.len() == 3
	assert copied.key_count() == 2
	assert copied.get('a') == [1, 2]
	assert copied.get('b') == [3]

	copied.add('a', 4)
	copied.add('c', 5)
	copied.remove_one('b', 3)
	assert copied.get('a') == [1, 2, 4]
	assert copied.get('b').len == 0
	assert copied.get('c') == [5]
	assert copied.len() == 4
	assert original.get('a') == [1, 2]
	assert original.get('b') == [3]
	assert original.contains('c') == false
	assert original.len() == 3

	mut cleared := original.copy()
	cleared.clear()
	assert cleared.is_empty() == true
	assert cleared.len() == 0
	assert cleared.key_count() == 0
	assert cleared.keys().len == 0
	assert original.len() == 3
	cleared.add('x', 9)
	assert cleared.get('x') == [9]
	assert cleared.len() == 1
	assert original.contains('x') == false
}

fn test_multimap_generic_keys_and_many_operations() {
	mut m := new_multimap[int, string]()
	for key in 0 .. 20 {
		for i in 0 .. key % 5 {
			m.add(key, 'v${i}')
		}
	}
	assert m.key_count() == 16
	mut expected_total := 0
	for key in 0 .. 20 {
		count := key % 5
		expected_total += count
		assert m.value_count(key) == count
		assert m.contains(key) == (count > 0)
		assert m.get(key).len == count
		if count > 0 {
			assert m.get(key)[0] == 'v0'
			assert m.contains_value(key, 'v0')
			assert !m.contains_value(key, 'missing')
		}
	}
	assert m.len() == expected_total

	mut removed := 0
	for key in 0 .. 20 {
		if key % 5 > 0 {
			removed += m.remove_all(key).len
		}
	}
	assert removed == expected_total
	assert m.is_empty() == true
	assert m.key_count() == 0
	assert m.len() == 0
	assert m.keys().len == 0
}
