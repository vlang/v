module crdt

import rand

// DeltaORMap is a delta-state Observed-Removed Map. The full state is an ORMap;
// set/set_with_tag/remove also record changed tags in a pending ORMap delta,
// exposed by take_delta and applied to peers with merge_delta. A delta carries
// added tags and removal markers, preserving concurrent writes while dropping
// writes observed and removed/replaced by the sender.
pub struct DeltaORMap[K, V] {
mut:
	state   ORMap[K, V]
	pending ORMap[K, V]
}

// new_delta_or_map creates a new empty DeltaORMap.
pub fn new_delta_or_map[K, V]() DeltaORMap[K, V] {
	return DeltaORMap[K, V]{
		state:   new_ormap[K, V]()
		pending: new_ormap[K, V]()
	}
}

fn (mut m DeltaORMap[K, V]) mark_pending_removed(key K, tag string) {
	if key !in m.pending.rm_tags {
		m.pending.rm_tags[key] = map[string]u8{}
	}
	m.pending.rm_tags[key][tag] = 1
}

fn (mut m DeltaORMap[K, V]) mark_pending_added(key K, value V, tag string) {
	if key !in m.pending.add_tags {
		m.pending.add_tags[key] = map[string]V{}
	}
	m.pending.add_tags[key][tag] = value
}

// set writes value for key with a freshly generated unique tag and records it
// in the pending delta. All observed tags for key are marked removed.
pub fn (mut m DeltaORMap[K, V]) set(key K, value V) string {
	tag := rand.ulid().str()
	m.set_with_tag(key, value, tag)
	return tag
}

// set_with_tag writes value for key using a specific unique tag. A previously
// observed tag is ignored, even after removal. A fresh tag marks all observed
// tags for key removed and adds the new tag to both state and pending delta.
pub fn (mut m DeltaORMap[K, V]) set_with_tag(key K, value V, tag string) {
	if key in m.state.add_tags {
		if tag in m.state.add_tags[key] {
			return
		}
		for old_tag, _ in m.state.add_tags[key] {
			m.mark_pending_removed(key, old_tag)
		}
	}
	m.state.set_with_tag(key, value, tag)
	m.mark_pending_added(key, value, tag)
}

// remove marks all currently observed tags of key as removed in state and delta.
// Removing a key that has not been observed is a no-op.
pub fn (mut m DeltaORMap[K, V]) remove(key K) {
	if key !in m.state.add_tags {
		return
	}
	for tag, _ in m.state.add_tags[key] {
		m.mark_pending_removed(key, tag)
	}
	m.state.remove(key)
}

fn clone_or_map_state[K, V](src &ORMap[K, V]) ORMap[K, V] {
	mut copied := new_ormap[K, V]()
	for key, tags in src.add_tags {
		mut copied_tags := map[string]V{}
		for tag, value in tags {
			copied_tags[tag] = value
		}
		if copied_tags.len > 0 {
			copied.add_tags[key] = copied_tags
		}
	}
	for key, tags in src.rm_tags {
		mut copied_tags := map[string]u8{}
		for tag, _ in tags {
			copied_tags[tag] = 1
		}
		if copied_tags.len > 0 {
			copied.rm_tags[key] = copied_tags
		}
	}
	return copied
}

// take_delta returns an independent pending delta and resets the buffer for
// later changes.
pub fn (mut m DeltaORMap[K, V]) take_delta() ORMap[K, V] {
	delta := clone_or_map_state(&m.pending)
	m.pending = new_ormap[K, V]()
	return delta
}

// merge_delta applies a delta from another replica to the full state and buffers
// it in pending so this replica can forward it.
pub fn (mut m DeltaORMap[K, V]) merge_delta(delta &ORMap[K, V]) {
	m.state.merge(delta)
	m.pending.merge(delta)
}

// merge combines the full state of another DeltaORMap into this one and buffers
// the remote state in pending for forwarding.
pub fn (mut m DeltaORMap[K, V]) merge(other &DeltaORMap[K, V]) {
	m.state.merge(&other.state)
	m.pending.merge(&other.state)
}

// values returns all live values for key in ascending tag order.
pub fn (m &DeltaORMap[K, V]) values(key K) []V {
	return m.state.values(key)
}

// contains reports whether key has at least one live tag in the full state.
pub fn (m &DeltaORMap[K, V]) contains(key K) bool {
	return m.state.contains(key)
}

// len returns the number of live keys in the full state.
pub fn (m &DeltaORMap[K, V]) len() int {
	return m.state.len()
}

// is_empty reports whether the full state holds no live keys.
pub fn (m &DeltaORMap[K, V]) is_empty() bool {
	return m.state.len() == 0
}

// keys returns all live keys in unspecified order.
pub fn (m &DeltaORMap[K, V]) keys() []K {
	return m.state.keys()
}

// == checks whether two DeltaORMaps have the same full state, ignoring pending
// delta buffers that are only local synchronization state.
pub fn (l &DeltaORMap[K, V]) == (r &DeltaORMap[K, V]) bool {
	return l.state == r.state
}
