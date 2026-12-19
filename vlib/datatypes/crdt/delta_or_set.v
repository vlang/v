module crdt

import rand

// DeltaORSet is a delta-state Observed-Remove Set Without Tombstones. The full
// state is an ORSWOT; operations also accumulate a compact ORSWOT delta in
// pending, exposed by take_delta and applied to peers with merge_delta.
// Removals are represented in the delta by observed dots placed in its causal
// context with no active entry, so a peer drops exactly the dots that the
// remover observed while concurrent additions still survive.
pub struct DeltaORSet[T] {
mut:
	replica_id string
	state      ORSWOT[T]
	pending    ORSWOT[T]
}

// new_delta_or_set creates a new empty DeltaORSet with a random identity.
pub fn new_delta_or_set[T]() DeltaORSet[T] {
	return new_delta_or_set_with_id[T](rand.ulid().str())
}

// new_delta_or_set_with_id creates a new empty DeltaORSet with the given identity.
pub fn new_delta_or_set_with_id[T](id string) DeltaORSet[T] {
	return DeltaORSet[T]{
		replica_id: id
		state:      new_orswot_with_id[T](id)
		pending:    new_orswot_with_id[T](id)
	}
}

// id returns the replica identity of this set.
pub fn (s &DeltaORSet[T]) id() string {
	return s.replica_id
}

// add inserts elem in the full state and records the new dot in the pending delta.
pub fn (mut s DeltaORSet[T]) add(elem T) Dot {
	dot := s.state.add(elem)
	s.pending.add_with_dot(elem, dot)
	return dot
}

// add_with_dot inserts elem with a fresh explicit dot in both state and delta.
// Zero and already-observed dots are ignored and leave the delta unchanged.
pub fn (mut s DeltaORSet[T]) add_with_dot(elem T, dot Dot) bool {
	if !s.state.add_with_dot(elem, dot) {
		return false
	}
	s.pending.add_with_dot(elem, dot)
	return true
}

// remove removes elem from the full state and records all observed active dots
// as removed in the pending delta.
pub fn (mut s DeltaORSet[T]) remove(elem T) {
	dots := s.state.dots(elem)
	if dots.len == 0 {
		return
	}
	s.state.remove(elem)
	s.pending.remove(elem)
	for dot in dots {
		s.pending.context.add(dot)
	}
}

fn clone_orswot_state[T](src &ORSWOT[T]) ORSWOT[T] {
	mut copied := new_orswot_with_id[T](src.replica_id)
	for actor, version in src.context.versions {
		if version > 0 {
			copied.context.versions[actor] = version
		}
	}
	for actor, counters in src.context.explicit {
		mut copied_counters := map[u64]u8{}
		for counter, _ in counters {
			copied_counters[counter] = 1
		}
		if copied_counters.len > 0 {
			copied.context.explicit[actor] = copied_counters
		}
	}
	for elem, actors in src.entries {
		mut copied_actors := map[string]map[u64]u8{}
		for actor, counters in actors {
			mut copied_counters := map[u64]u8{}
			for counter, _ in counters {
				copied_counters[counter] = 1
			}
			if copied_counters.len > 0 {
				copied_actors[actor] = copied_counters
			}
		}
		if copied_actors.len > 0 {
			copied.entries[elem] = copied_actors
		}
	}
	return copied
}

// take_delta returns an independent pending delta and resets the buffer for
// later changes.
pub fn (mut s DeltaORSet[T]) take_delta() ORSWOT[T] {
	delta := clone_orswot_state(&s.pending)
	s.pending = new_orswot_with_id[T](s.replica_id)
	return delta
}

// merge_delta applies a delta from another replica to the full state and buffers
// it in pending so this replica can forward it.
pub fn (mut s DeltaORSet[T]) merge_delta(delta &ORSWOT[T]) {
	s.state.merge(delta)
	s.pending.merge(delta)
}

// merge combines the full state of another DeltaORSet into this one and buffers
// the remote state in pending for forwarding.
pub fn (mut s DeltaORSet[T]) merge(other &DeltaORSet[T]) {
	s.state.merge(&other.state)
	s.pending.merge(&other.state)
}

// lookup reports whether elem has at least one active dot in the full state.
pub fn (s &DeltaORSet[T]) lookup(elem T) bool {
	return s.state.lookup(elem)
}

// contains is an alias for lookup.
pub fn (s &DeltaORSet[T]) contains(elem T) bool {
	return s.state.contains(elem)
}

// elements returns all active elements of the full state in unspecified order.
pub fn (s &DeltaORSet[T]) elements() []T {
	return s.state.elements()
}

// len returns the number of active elements in the full state.
pub fn (s &DeltaORSet[T]) len() int {
	return s.state.len()
}

// is_empty reports whether the full state holds no active elements.
pub fn (s &DeltaORSet[T]) is_empty() bool {
	return s.state.is_empty()
}

// dots returns the active dots for elem, ordered by actor and counter.
pub fn (s &DeltaORSet[T]) dots(elem T) []Dot {
	return s.state.dots(elem)
}

// == checks whether two DeltaORSets have the same full state, ignoring pending
// delta buffers that are only local synchronization state.
pub fn (l &DeltaORSet[T]) == (r &DeltaORSet[T]) bool {
	return l.state == r.state
}
