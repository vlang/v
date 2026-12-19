module datatypes

// MultiMap maps each key to an ordered list of values. Keys must be valid V
// map key types. Duplicate values under one key are preserved in insertion order,
// and keys with no remaining values are removed automatically.
pub struct MultiMap[K, V] {
mut:
	values map[K][]V
	total  int
}

// new_multimap creates an empty MultiMap.
pub fn new_multimap[K, V]() MultiMap[K, V] {
	return MultiMap[K, V]{
		values: map[K][]V{}
	}
}

// add appends value under key, creating the key if needed.
pub fn (mut m MultiMap[K, V]) add(key K, value V) {
	m.values[key] << value
	m.total++
}

// add_all appends all values under key in order. An empty array is a no-op and
// does not create a key.
pub fn (mut m MultiMap[K, V]) add_all(key K, values []V) {
	for value in values {
		m.add(key, value)
	}
}

// get returns an independent copy of the values stored under key, or an empty
// array if key is absent.
pub fn (m &MultiMap[K, V]) get(key K) []V {
	if key !in m.values {
		return []V{}
	}
	return m.values[key].clone()
}

// contains reports whether key has at least one value.
pub fn (m &MultiMap[K, V]) contains(key K) bool {
	return key in m.values
}

// contains_value reports whether value is stored under key.
pub fn (m &MultiMap[K, V]) contains_value(key K, value V) bool {
	if key !in m.values {
		return false
	}
	for item in m.values[key] {
		if item == value {
			return true
		}
	}
	return false
}

// value_count returns the number of values stored under key, or 0 if absent.
pub fn (m &MultiMap[K, V]) value_count(key K) int {
	if key !in m.values {
		return 0
	}
	return m.values[key].len
}

// len returns the total number of stored values across all keys.
pub fn (m &MultiMap[K, V]) len() int {
	return m.total
}

// key_count returns the number of keys with at least one value.
pub fn (m &MultiMap[K, V]) key_count() int {
	return m.values.len
}

// is_empty reports whether the map holds no values.
pub fn (m &MultiMap[K, V]) is_empty() bool {
	return m.total == 0
}

// keys returns all keys with at least one value in insertion order.
pub fn (m &MultiMap[K, V]) keys() []K {
	return m.values.keys()
}

// remove_one removes the first occurrence of value under key and reports whether
// it was found. The key is removed when its last value is removed.
pub fn (mut m MultiMap[K, V]) remove_one(key K, value V) bool {
	if key !in m.values {
		return false
	}
	mut list := m.values[key].clone()
	mut found := -1
	for i, item in list {
		if item == value {
			found = i
			break
		}
	}
	if found < 0 {
		return false
	}
	list.delete(found)
	if list.len == 0 {
		m.values.delete(key)
	} else {
		m.values[key] = list
	}
	m.total--
	return true
}

// remove_all removes key and returns an independent copy of all its values in
// insertion order. An absent key returns an empty array.
pub fn (mut m MultiMap[K, V]) remove_all(key K) []V {
	if key !in m.values {
		return []V{}
	}
	removed := m.values[key].clone()
	m.values.delete(key)
	m.total -= removed.len
	return removed
}

// clear removes all keys and values from the map.
pub fn (mut m MultiMap[K, V]) clear() {
	m.values.clear()
	m.total = 0
}

// copy returns an independent copy of the map and all value lists.
pub fn (m &MultiMap[K, V]) copy() MultiMap[K, V] {
	mut copied := map[K][]V{}
	for key, list in m.values {
		copied[key] = list.clone()
	}
	return MultiMap[K, V]{
		values: copied
		total:  m.total
	}
}
