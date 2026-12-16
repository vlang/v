module crdt

import rand

// ORMap represents a state-based Observed-Removed Map (OR-Map / Add-Wins Map) in CRDT.
// Every key maps to one or more concurrent values, each attached to a globally unique
// tag. Writing a key marks all tags observed by this replica as removed and adds a
// fresh tag, while removing a key marks all tags observed by this replica as removed.
// Concurrent writes to the same key therefore survive together, and a concurrent write
// wins over a removal that did not observe it. Removed tags are kept as tombstones.
pub struct ORMap[K, V] {
mut:
	add_tags map[K]map[string]V
	rm_tags  map[K]map[string]u8
}

// new_ormap creates a new empty ORMap.
pub fn new_ormap[K, V]() ORMap[K, V] {
	return ORMap[K, V]{
		add_tags: map[K]map[string]V{}
		rm_tags:  map[K]map[string]u8{}
	}
}

// set writes value for key with a freshly generated unique tag and returns that tag.
// All tags observed for key at this replica are marked as removed.
pub fn (mut m ORMap[K, V]) set(key K, value V) string {
	tag := rand.ulid().str()
	m.set_with_tag(key, value, tag)
	return tag
}

// set_with_tag writes value for key using a specific unique tag.
// All other tags previously observed for key at this replica are marked as removed.
pub fn (mut m ORMap[K, V]) set_with_tag(key K, value V, tag string) {
	if key !in m.add_tags {
		m.add_tags[key] = map[string]V{}
	}
	for observed_tag, _ in m.add_tags[key] {
		if observed_tag != tag {
			if key !in m.rm_tags {
				m.rm_tags[key] = map[string]u8{}
			}
			m.rm_tags[key][observed_tag] = 1
		}
	}
	m.add_tags[key][tag] = value
}

// remove marks all currently observed tags of key as removed.
// Removing a key that has not been observed is a no-op, so concurrent writes win.
pub fn (mut m ORMap[K, V]) remove(key K) {
	if key in m.add_tags {
		if key !in m.rm_tags {
			m.rm_tags[key] = map[string]u8{}
		}
		for tag, _ in m.add_tags[key] {
			m.rm_tags[key][tag] = 1
		}
	}
}

// values returns all live values for key in ascending tag order.
// Concurrent writes are preserved; equal values under different tags are not deduplicated.
pub fn (m &ORMap[K, V]) values(key K) []V {
	mut result := []V{}
	if key !in m.add_tags {
		return result
	}
	mut tags := m.add_tags[key].keys()
	tags.sort()
	for tag in tags {
		if key !in m.rm_tags || tag !in m.rm_tags[key] {
			result << m.add_tags[key][tag]
		}
	}
	return result
}

// contains reports whether key has at least one live tag.
pub fn (m &ORMap[K, V]) contains(key K) bool {
	if key !in m.add_tags {
		return false
	}
	if key !in m.rm_tags {
		return m.add_tags[key].len > 0
	}
	for tag, _ in m.add_tags[key] {
		if tag !in m.rm_tags[key] {
			return true
		}
	}
	return false
}

// len returns the number of live keys in the map.
pub fn (m &ORMap[K, V]) len() int {
	mut count := 0
	for key, _ in m.add_tags {
		if m.contains(key) {
			count++
		}
	}
	return count
}

// keys returns all live keys in unspecified order.
pub fn (m &ORMap[K, V]) keys() []K {
	mut result := []K{}
	for key, _ in m.add_tags {
		if m.contains(key) {
			result << key
		}
	}
	return result
}

// merge combines another ORMap into this one by taking the union of add-tags and
// remove-tags for every key. This operation is commutative, associative, and idempotent.
pub fn (mut m ORMap[K, V]) merge(other &ORMap[K, V]) {
	mut merged_add := map[K]map[string]V{}
	for key, tags in m.add_tags {
		mut tag_map := map[string]V{}
		for tag, value in tags {
			tag_map[tag] = value
		}
		merged_add[key] = tag_map
	}
	for key, tags in other.add_tags {
		if key !in merged_add {
			merged_add[key] = map[string]V{}
		}
		for tag, value in tags {
			if tag !in merged_add[key] {
				merged_add[key][tag] = value
			}
		}
	}

	mut merged_rm := map[K]map[string]u8{}
	for key, tags in m.rm_tags {
		mut tag_map := map[string]u8{}
		for tag, _ in tags {
			tag_map[tag] = 1
		}
		merged_rm[key] = tag_map
	}
	for key, tags in other.rm_tags {
		if key !in merged_rm {
			merged_rm[key] = map[string]u8{}
		}
		for tag, _ in tags {
			merged_rm[key][tag] = 1
		}
	}

	m.add_tags = merged_add
	m.rm_tags = merged_rm
}

// == checks whether two ORMaps have identical add-tags and remove-tags.
pub fn (l ORMap[K, V]) == (r ORMap[K, V]) bool {
	if l.add_tags.len != r.add_tags.len || l.rm_tags.len != r.rm_tags.len {
		return false
	}
	for key, tags in l.add_tags {
		if key !in r.add_tags || tags.len != r.add_tags[key].len {
			return false
		}
		for tag, value in tags {
			if tag !in r.add_tags[key] || r.add_tags[key][tag] != value {
				return false
			}
		}
	}
	for key, tags in l.rm_tags {
		if key !in r.rm_tags || tags.len != r.rm_tags[key].len {
			return false
		}
		for tag, _ in tags {
			if tag !in r.rm_tags[key] {
				return false
			}
		}
	}
	return true
}
