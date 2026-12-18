module datatypes

// BiMap is a bidirectional map: every key maps to exactly one value and every
// value maps to exactly one key. Both keys and values must be valid V map key
// types. Lookups work in both directions in constant time.
pub struct BiMap[K, V] {
mut:
	forward map[K]V
	inverse map[V]K
}

// new_bimap creates an empty BiMap.
pub fn new_bimap[K, V]() BiMap[K, V] {
	return BiMap[K, V]{
		forward: map[K]V{}
		inverse: map[V]K{}
	}
}

// len returns the number of key-value pairs.
pub fn (m &BiMap[K, V]) len() int {
	return m.forward.len
}

// is_empty reports whether the map holds no pairs.
pub fn (m &BiMap[K, V]) is_empty() bool {
	return m.forward.len == 0
}

// get returns the value mapped to key, or none if key is absent.
pub fn (m &BiMap[K, V]) get(key K) ?V {
	if key in m.forward {
		return m.forward[key]
	}
	return none
}

// get_key returns the key mapped to value, or none if value is absent.
pub fn (m &BiMap[K, V]) get_key(value V) ?K {
	if value in m.inverse {
		return m.inverse[value]
	}
	return none
}

// contains_key reports whether key is present.
pub fn (m &BiMap[K, V]) contains_key(key K) bool {
	return key in m.forward
}

// contains_value reports whether value is present.
pub fn (m &BiMap[K, V]) contains_value(value V) bool {
	return value in m.inverse
}

// set associates key with value while preserving the bijection.
// Setting an existing key to an unused value replaces its old value.
// Setting a key to the value it already has is a no-op.
// A value already mapped to another key returns an error and leaves the map unchanged.
pub fn (mut m BiMap[K, V]) set(key K, value V) ! {
	if key in m.forward {
		if value in m.inverse {
			if m.inverse[value] == key {
				return
			}
			return error('datatypes: BiMap value is already mapped to another key')
		}
		old_value := m.forward[key]
		m.inverse.delete(old_value)
		m.forward[key] = value
		m.inverse[value] = key
		return
	}
	if value in m.inverse {
		return error('datatypes: BiMap value is already mapped to another key')
	}
	m.forward[key] = value
	m.inverse[value] = key
}

// delete removes key and its value mapping, returning true if the key was present.
pub fn (mut m BiMap[K, V]) delete(key K) bool {
	if key !in m.forward {
		return false
	}
	value := m.forward[key]
	m.forward.delete(key)
	m.inverse.delete(value)
	return true
}

// delete_value removes value and its key mapping, returning true if the value was present.
pub fn (mut m BiMap[K, V]) delete_value(value V) bool {
	if value !in m.inverse {
		return false
	}
	key := m.inverse[value]
	m.inverse.delete(value)
	m.forward.delete(key)
	return true
}

// clear removes all pairs from the map.
pub fn (mut m BiMap[K, V]) clear() {
	m.forward.clear()
	m.inverse.clear()
}

// keys returns all keys in insertion order.
pub fn (m &BiMap[K, V]) keys() []K {
	return m.forward.keys()
}

// values returns all values in key insertion order.
pub fn (m &BiMap[K, V]) values() []V {
	return m.forward.values()
}

// copy returns an independent copy of the map.
pub fn (m &BiMap[K, V]) copy() BiMap[K, V] {
	return BiMap[K, V]{
		forward: m.forward.clone()
		inverse: m.inverse.clone()
	}
}

// == checks whether two BiMaps contain the same key-value pairs.
pub fn (l &BiMap[K, V]) == (r &BiMap[K, V]) bool {
	if l.forward.len != r.forward.len {
		return false
	}
	for key, value in l.forward {
		if key !in r.forward || r.forward[key] != value {
			return false
		}
	}
	return true
}
