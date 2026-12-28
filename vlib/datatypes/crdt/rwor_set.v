module crdt

import rand

// RWORSet represents a Remove-Wins Observed-Remove Set (RWORSet).
// Each replica identifies its removal events with a per-element version clock,
// and every addition records the removal clock it observed. An element is
// present while at least one addition has observed every removal recorded for
// it: a removal concurrent with an addition wins, while an addition made after
// observing the removal revives the element. Removal clocks are tombstones kept
// so stale replicas cannot resurrect removed elements.
pub struct RWORSet[T] {
mut:
	replica_id string
	removes    map[T]VClock
	adds       map[T]map[string]VClock
}

// new_rwor_set creates a new empty RWORSet with a randomly generated identity.
pub fn new_rwor_set[T]() RWORSet[T] {
	return new_rwor_set_with_id[T](rand.ulid().str())
}

// new_rwor_set_with_id creates a new empty RWORSet with the given replica identity.
pub fn new_rwor_set_with_id[T](id string) RWORSet[T] {
	return RWORSet[T]{
		replica_id: id
		removes:    map[T]VClock{}
		adds:       map[T]map[string]VClock{}
	}
}

// id returns the replica identity of this RWORSet.
pub fn (s &RWORSet[T]) id() string {
	return s.replica_id
}

// add inserts elem with a fresh unique tag and returns that tag.
pub fn (mut s RWORSet[T]) add(elem T) string {
	tag := rand.ulid().str()
	s.add_with_tag(elem, tag)
	return tag
}

// add_with_tag inserts elem with the given tag if the tag is not already active
// for elem. The addition records the current removal clock of elem, so it wins
// over removals that happened before it and loses to later or concurrent ones.
pub fn (mut s RWORSet[T]) add_with_tag(elem T, tag string) bool {
	if tag == '' {
		return false
	}
	if elem in s.adds && tag in s.adds[elem] {
		return false
	}
	mut snapshot := new_vclock()
	if elem in s.removes {
		current := s.removes[elem]
		snapshot = rwor_clone_clock(current)
	}
	if elem !in s.adds {
		s.adds[elem] = map[string]VClock{}
	}
	s.adds[elem][tag] = snapshot
	return true
}

// remove records a new removal for elem on this replica. Removals observed by
// existing additions are already satisfied; additions that do not observe this
// one are pruned and cannot win over it.
pub fn (mut s RWORSet[T]) remove(elem T) {
	mut clock := new_vclock()
	if elem in s.removes {
		current := s.removes[elem]
		clock = rwor_clone_clock(current)
	}
	clock.increment(s.replica_id)
	s.removes[elem] = clock
	current_removes := s.removes[elem]
	rwor_prune_adds[T](mut s.adds, elem, current_removes)
}

// lookup reports whether elem is present.
pub fn (s &RWORSet[T]) lookup(elem T) bool {
	if elem !in s.adds {
		return false
	}
	if elem !in s.removes {
		return s.adds[elem].len > 0
	}
	current := s.removes[elem]
	for _, snapshot in s.adds[elem] {
		mut dominates := true
		for replica in current.replicas() {
			if snapshot.get(replica) < current.get(replica) {
				dominates = false
				break
			}
		}
		if dominates {
			return true
		}
	}
	return false
}

// contains is an alias for lookup.
pub fn (s &RWORSet[T]) contains(elem T) bool {
	return s.lookup(elem)
}

// elements returns all active elements in unspecified order.
pub fn (s &RWORSet[T]) elements() []T {
	mut result := []T{}
	for elem, _ in s.adds {
		if s.lookup(elem) {
			result << elem
		}
	}
	return result
}

// len returns the number of active elements.
pub fn (s &RWORSet[T]) len() int {
	return s.elements().len
}

// is_empty reports whether the set holds no active elements.
pub fn (s &RWORSet[T]) is_empty() bool {
	return s.len() == 0
}

// add_tags returns the active addition tags for elem, sorted lexicographically.
pub fn (s &RWORSet[T]) add_tags(elem T) []string {
	if elem !in s.adds {
		return []string{}
	}
	mut tags := s.adds[elem].keys()
	tags.sort()
	return tags
}

// merge combines another RWORSet into this one by merging per-element removal
// clocks and unioning addition records, then pruning additions that no longer
// observe every removal. For a reused tag, the later snapshot takes precedence.
// Merge is commutative, associative, and idempotent.
pub fn (mut s RWORSet[T]) merge(other &RWORSet[T]) {
	mut merged_removes := map[T]VClock{}
	for elem, _ in s.removes {
		current := s.removes[elem]
		merged_removes[elem] = rwor_clone_clock(current)
	}
	for elem, _ in other.removes {
		incoming := other.removes[elem]
		if elem in merged_removes {
			existing := merged_removes[elem]
			mut merged := rwor_clone_clock(existing)
			merged.merge(&incoming)
			merged_removes[elem] = merged
		} else {
			merged_removes[elem] = rwor_clone_clock(incoming)
		}
	}
	mut merged_adds := map[T]map[string]VClock{}
	for elem, records in s.adds {
		mut copied := map[string]VClock{}
		for tag, snapshot in records {
			copied[tag] = rwor_clone_clock(snapshot)
		}
		merged_adds[elem] = copied
	}
	for elem, records in other.adds {
		if elem !in merged_adds {
			merged_adds[elem] = map[string]VClock{}
		}
		for tag, snapshot in records {
			if existing := merged_adds[elem][tag] {
				if !snapshot.happens_after(&existing) {
					continue
				}
			}
			merged_adds[elem][tag] = rwor_clone_clock(snapshot)
		}
	}
	s.removes = merged_removes
	s.adds = merged_adds
	for elem, _ in s.removes {
		current := s.removes[elem]
		rwor_prune_adds[T](mut s.adds, elem, current)
	}
}

// == checks whether two RWORSets have the same removal clocks and addition records.
pub fn (l &RWORSet[T]) == (r &RWORSet[T]) bool {
	if l.removes.len != r.removes.len || l.adds.len != r.adds.len {
		return false
	}
	for elem, clock in l.removes {
		if elem !in r.removes || clock != r.removes[elem] {
			return false
		}
	}
	for elem, records in l.adds {
		if elem !in r.adds {
			return false
		}
		other_records := r.adds[elem]
		if records.len != other_records.len {
			return false
		}
		for tag, snapshot in records {
			if tag !in other_records || snapshot != other_records[tag] {
				return false
			}
		}
	}
	return true
}

fn rwor_clone_clock(clock VClock) VClock {
	mut cloned := new_vclock()
	for replica in clock.replicas() {
		cloned.set(replica, clock.get(replica))
	}
	return cloned
}

fn rwor_prune_adds[T](mut adds map[T]map[string]VClock, elem T, current VClock) {
	if elem !in adds {
		return
	}
	mut alive := map[string]VClock{}
	for tag, snapshot in adds[elem] {
		mut dominates := true
		for replica in current.replicas() {
			if snapshot.get(replica) < current.get(replica) {
				dominates = false
				break
			}
		}
		if dominates {
			alive[tag] = snapshot
		}
	}
	if alive.len == 0 {
		adds.delete(elem)
	} else {
		adds[elem] = alive
	}
}
