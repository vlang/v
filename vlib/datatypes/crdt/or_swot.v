module crdt

import rand

// ORSWOT represents an Observed-Remove Set Without Tombstones (OR-SWOT /
// Add-Wins Set). Every active element is tagged with the dots that added it,
// while the DottedVersionVector context keeps track of all observed dots.
// Removed elements are deleted from entries, so there are no per-element
// tombstones; the compact context prevents removed dots from coming back.
// Merge keeps dots observed by both replicas, unobserved concurrent additions,
// and drops dots that one replica observed and removed.
pub struct ORSWOT[T] {
mut:
	replica_id string
	context    DottedVersionVector
	entries    map[T]map[string]map[u64]u8
}

// new_orswot creates a new empty ORSWOT with a randomly generated identity.
pub fn new_orswot[T]() ORSWOT[T] {
	return new_orswot_with_id[T](rand.ulid().str())
}

// new_orswot_with_id creates a new empty ORSWOT with the given replica identity.
pub fn new_orswot_with_id[T](id string) ORSWOT[T] {
	return ORSWOT[T]{
		replica_id: id
		context:    new_dotted_version_vector()
		entries:    map[T]map[string]map[u64]u8{}
	}
}

// id returns the replica identity of this ORSWOT.
pub fn (s &ORSWOT[T]) id() string {
	return s.replica_id
}

// add inserts elem with a fresh dot for this replica and returns that dot.
pub fn (mut s ORSWOT[T]) add(elem T) Dot {
	version := s.context.version(s.replica_id)
	if version == max_u64 {
		panic('crdt: ORSWOT dot counter exhausted for replica ${s.replica_id}')
	}
	dot := new_dot(s.replica_id, version + 1)
	s.add_with_dot(elem, dot)
	return dot
}

// add_with_dot inserts elem using a fresh explicit dot. Zero dots and dots
// already observed in the context are ignored so old or duplicate adds cannot
// resurrect removed elements. It returns whether the dot was applied.
pub fn (mut s ORSWOT[T]) add_with_dot(elem T, dot Dot) bool {
	if dot.counter == 0 || s.context.contains(dot) {
		return false
	}
	s.context.add(dot)
	if elem !in s.entries {
		s.entries[elem] = map[string]map[u64]u8{}
	}
	if dot.actor !in s.entries[elem] {
		s.entries[elem][dot.actor] = map[u64]u8{}
	}
	s.entries[elem][dot.actor][dot.counter] = 1
	return true
}

// remove removes elem and its active dots from entries. The observed dots stay
// in the causal context, so they cannot be resurrected by merging stale state.
pub fn (mut s ORSWOT[T]) remove(elem T) {
	s.entries.delete(elem)
}

// lookup reports whether elem has at least one active dot.
pub fn (s &ORSWOT[T]) lookup(elem T) bool {
	return elem in s.entries && s.entries[elem].len > 0
}

// contains is an alias for lookup.
pub fn (s &ORSWOT[T]) contains(elem T) bool {
	return s.lookup(elem)
}

// elements returns all active elements in unspecified order.
pub fn (s &ORSWOT[T]) elements() []T {
	mut result := []T{}
	for elem, _ in s.entries {
		result << elem
	}
	return result
}

// len returns the number of active elements.
pub fn (s &ORSWOT[T]) len() int {
	return s.entries.len
}

// is_empty reports whether the set holds no active elements.
pub fn (s &ORSWOT[T]) is_empty() bool {
	return s.entries.len == 0
}

// dots returns the active dots for elem, ordered by actor and counter.
pub fn (s &ORSWOT[T]) dots(elem T) []Dot {
	mut result := []Dot{}
	if elem !in s.entries {
		return result
	}
	mut actors := s.entries[elem].keys()
	actors.sort()
	for actor in actors {
		mut counters := s.entries[elem][actor].keys()
		counters.sort()
		for counter in counters {
			result << new_dot(actor, counter)
		}
	}
	return result
}

// merge combines another ORSWOT into this one. Active dots seen by both remain,
// dots not observed by the other replica survive as concurrent additions, and
// dots observed but no longer active on either side stay removed.
// This operation is commutative, associative, and idempotent.
pub fn (mut s ORSWOT[T]) merge(other &ORSWOT[T]) {
	mut merged_context := new_dotted_version_vector()
	merged_context.merge(&s.context)
	merged_context.merge(&other.context)
	mut candidates := map[T]u8{}
	for elem, _ in s.entries {
		candidates[elem] = 1
	}
	for elem, _ in other.entries {
		candidates[elem] = 1
	}
	mut merged_entries := map[T]map[string]map[u64]u8{}
	for elem, _ in candidates {
		mut merged_dots := map[string]map[u64]u8{}
		if elem in s.entries {
			for actor, counters in s.entries[elem] {
				for counter, _ in counters {
					dot := new_dot(actor, counter)
					if orswot_has_dot(other, elem, actor, counter)
						|| !other.context.contains(dot) {
						orswot_add_dot(mut merged_dots, actor, counter)
					}
				}
			}
		}
		if elem in other.entries {
			for actor, counters in other.entries[elem] {
				for counter, _ in counters {
					dot := new_dot(actor, counter)
					if orswot_has_dot(s, elem, actor, counter) || !s.context.contains(dot) {
						orswot_add_dot(mut merged_dots, actor, counter)
					}
				}
			}
		}
		if merged_dots.len > 0 {
			merged_entries[elem] = merged_dots
		}
	}
	s.context = merged_context
	s.entries = merged_entries
}

fn orswot_has_dot[T](s &ORSWOT[T], elem T, actor string, counter u64) bool {
	if elem !in s.entries {
		return false
	}
	if actor !in s.entries[elem] {
		return false
	}
	return counter in s.entries[elem][actor]
}

fn orswot_add_dot(mut dots map[string]map[u64]u8, actor string, counter u64) {
	if actor !in dots {
		dots[actor] = map[u64]u8{}
	}
	dots[actor][counter] = 1
}

// == checks whether two ORSWOTs have the same causal context and active dots.
pub fn (l &ORSWOT[T]) == (r &ORSWOT[T]) bool {
	if l.context != r.context || l.entries.len != r.entries.len {
		return false
	}
	for elem, actors in l.entries {
		if elem !in r.entries {
			return false
		}
		other_actors := r.entries[elem]
		if actors.len != other_actors.len {
			return false
		}
		for actor, counters in actors {
			if actor !in other_actors {
				return false
			}
			other_counters := other_actors[actor]
			if counters.len != other_counters.len {
				return false
			}
			for counter, _ in counters {
				if counter !in other_counters {
					return false
				}
			}
		}
	}
	return true
}
