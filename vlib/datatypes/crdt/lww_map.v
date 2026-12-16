module crdt

import rand
import time

struct LWWMapEntry[V] {
	timestamp i64
	writer    string
	value     V
	deleted   bool
}

// LWWMap represents a state-based Last-Write-Wins Map (LWW-Map) in CRDT.
// Each key stores a value or a deletion tombstone together with the timestamp and
// replica that produced it. Merging resolves each key independently: the newer
// timestamp wins, and equal timestamps are broken by the lexicographically greater
// writer identity. Deletions leave tombstones, so removed keys are not reclaimed.
// Replica identities are expected to be unique.
pub struct LWWMap[K, V] {
	replica_id string
mut:
	entries map[K]LWWMapEntry[V]
}

// new_lwwmap creates a new empty LWWMap with a random replica identity.
pub fn new_lwwmap[K, V]() LWWMap[K, V] {
	return LWWMap[K, V]{
		replica_id: rand.ulid().str()
		entries:    map[K]LWWMapEntry[V]{}
	}
}

// new_lwwmap_with_id creates a new empty LWWMap with the given replica identity.
pub fn new_lwwmap_with_id[K, V](id string) LWWMap[K, V] {
	return LWWMap[K, V]{
		replica_id: id
		entries:    map[K]LWWMapEntry[V]{}
	}
}

// id returns the replica identity of this map.
pub fn (m &LWWMap[K, V]) id() string {
	return m.replica_id
}

// should_replace reports whether a write with the given timestamp and writer should
// replace the current entry for key.
fn (m &LWWMap[K, V]) should_replace(key K, timestamp i64, writer string) bool {
	if key !in m.entries {
		return true
	}
	entry := m.entries[key]
	if timestamp != entry.timestamp {
		return timestamp > entry.timestamp
	}
	return writer > entry.writer
}

fn (m &LWWMap[K, V]) next_timestamp(key K) i64 {
	now := time.utc().unix_nano()
	if entry := m.entries[key] {
		if entry.timestamp == max_i64 {
			panic('crdt: LWWMap timestamp exhausted')
		}
		if entry.timestamp >= now {
			return entry.timestamp + 1
		}
	}
	return now
}

// set writes value for key using the current UTC time as its timestamp.
// Local timestamps increase strictly per key. set panics if that key has reached max_i64.
pub fn (mut m LWWMap[K, V]) set(key K, value V) {
	timestamp := m.next_timestamp(key)
	m.set_with_timestamp(key, value, timestamp)
}

// set_with_timestamp writes value for key with an explicit timestamp.
// Writes whose (timestamp, replica identity) pair is not newer than the current
// entry for key are ignored, so local state only moves forward.
pub fn (mut m LWWMap[K, V]) set_with_timestamp(key K, value V, timestamp i64) {
	if !m.should_replace(key, timestamp, m.replica_id) {
		return
	}
	m.entries[key] = LWWMapEntry[V]{
		timestamp: timestamp
		writer:    m.replica_id.clone()
		value:     value
		deleted:   false
	}
}

// remove deletes key using the current UTC time as its timestamp.
// A tombstone is recorded even when key is currently absent, so an older
// concurrent value elsewhere cannot reappear. The timestamp is kept strictly
// monotonic for local writes to the same key. remove panics if that key has reached max_i64.
pub fn (mut m LWWMap[K, V]) remove(key K) {
	timestamp := m.next_timestamp(key)
	m.remove_with_timestamp(key, timestamp)
}

// remove_with_timestamp deletes key with an explicit timestamp.
// The deletion is ignored when its (timestamp, replica identity) pair is not newer
// than the current entry for key.
pub fn (mut m LWWMap[K, V]) remove_with_timestamp(key K, timestamp i64) {
	if !m.should_replace(key, timestamp, m.replica_id) {
		return
	}
	m.entries[key] = LWWMapEntry[V]{
		timestamp: timestamp
		writer:    m.replica_id.clone()
		deleted:   true
	}
}

// get returns the value stored for key, or none if key is absent or deleted.
pub fn (m &LWWMap[K, V]) get(key K) ?V {
	if key !in m.entries || m.entries[key].deleted {
		return none
	}
	return m.entries[key].value
}

// contains reports whether key currently holds a value.
pub fn (m &LWWMap[K, V]) contains(key K) bool {
	return key in m.entries && !m.entries[key].deleted
}

// len returns the number of live keys in the map.
pub fn (m &LWWMap[K, V]) len() int {
	mut count := 0
	for _, entry in m.entries {
		if !entry.deleted {
			count++
		}
	}
	return count
}

// keys returns all live keys in unspecified order.
pub fn (m &LWWMap[K, V]) keys() []K {
	mut result := []K{}
	for key, entry in m.entries {
		if !entry.deleted {
			result << key
		}
	}
	return result
}

// values returns all live values in unspecified order.
pub fn (m &LWWMap[K, V]) values() []V {
	mut result := []V{}
	for _, entry in m.entries {
		if !entry.deleted {
			result << entry.value
		}
	}
	return result
}

// merge combines another LWWMap into this one, resolving every key independently
// by the newer (timestamp, writer) pair. This operation is commutative, associative,
// and idempotent.
pub fn (mut m LWWMap[K, V]) merge(other &LWWMap[K, V]) {
	mut merged := map[K]LWWMapEntry[V]{}
	for key, entry in m.entries {
		merged[key] = entry
	}
	for key, other_entry in other.entries {
		if key !in merged {
			merged[key] = other_entry
			continue
		}
		own := merged[key]
		if other_entry.timestamp > own.timestamp
			|| (other_entry.timestamp == own.timestamp && other_entry.writer > own.writer) {
			merged[key] = other_entry
		}
	}
	m.entries = merged
}

// == checks whether two LWWMaps have the same entries and tombstones.
pub fn (l &LWWMap[K, V]) == (r &LWWMap[K, V]) bool {
	if l.entries.len != r.entries.len {
		return false
	}
	for key, entry in l.entries {
		if key !in r.entries {
			return false
		}
		other := r.entries[key]
		if entry.timestamp != other.timestamp || entry.writer != other.writer
			|| entry.deleted != other.deleted {
			return false
		}
		if !entry.deleted && entry.value != other.value {
			return false
		}
	}
	return true
}
