module crdt

import rand

// ORMultiset is a state-based Observed-Remove Multiset (also called a counter
// set or add-wins multiset). Every added occurrence gets a unique dot stored
// in a causal context, so counts can be decremented without per-element
// tombstones. Removing decrements the count of one observed occurrence; the
// removed dot stays in the context, so stale merges cannot resurrect it, while
// concurrent additions that the remover did not observe survive. Concurrent
// removes on different replicas can pick the same occurrence, in which case the
// count drops only once after merging.
pub struct ORMultiset[T] {
mut:
	replica_id string
	context    DottedVersionVector
	entries    map[T]map[string]map[u64]u8
}

// new_or_multiset creates a new empty ORMultiset with a randomly generated identity.
pub fn new_or_multiset[T]() ORMultiset[T] {
	return new_or_multiset_with_id[T](rand.ulid().str())
}

// new_or_multiset_with_id creates a new empty ORMultiset with the given replica identity.
pub fn new_or_multiset_with_id[T](id string) ORMultiset[T] {
	return ORMultiset[T]{
		replica_id: id
		context:    new_dotted_version_vector()
		entries:    map[T]map[string]map[u64]u8{}
	}
}

// id returns the replica identity of this ORMultiset.
pub fn (m &ORMultiset[T]) id() string {
	return m.replica_id
}

// add inserts one occurrence of elem with a fresh dot for this replica and
// returns that dot.
pub fn (mut m ORMultiset[T]) add(elem T) Dot {
	version := m.context.version(m.replica_id)
	if version == max_u64 {
		panic('crdt: ORMultiset dot counter exhausted for replica ${m.replica_id}')
	}
	dot := new_dot(m.replica_id, version + 1)
	m.add_with_dot(elem, dot)
	return dot
}

// add_with_dot inserts one occurrence of elem using a fresh explicit dot. Zero
// dots and dots already observed in the context are ignored so duplicate or
// stale adds cannot be counted twice or resurrect removed occurrences. It
// returns whether the dot was applied.
pub fn (mut m ORMultiset[T]) add_with_dot(elem T, dot Dot) bool {
	if dot.counter == 0 || m.context.contains(dot) {
		return false
	}
	m.context.add(dot)
	if elem !in m.entries {
		m.entries[elem] = map[string]map[u64]u8{}
	}
	if dot.actor !in m.entries[elem] {
		m.entries[elem][dot.actor] = map[u64]u8{}
	}
	m.entries[elem][dot.actor][dot.counter] = 1
	return true
}

// remove decrements the count of elem by removing its lexicographically
// smallest active dot. The dot remains in the causal context, so merging stale
// state cannot restore it. Concurrent removes on different replicas can pick the
// same dot, in which case the count drops only once after merging. It returns
// whether an occurrence was removed.
pub fn (mut m ORMultiset[T]) remove(elem T) bool {
	if elem !in m.entries {
		return false
	}
	mut found := false
	mut actor_removed := ''
	mut counter_removed := u64(0)
	for actor, counters in m.entries[elem] {
		for counter, _ in counters {
			if !found || actor < actor_removed || (actor == actor_removed && counter < counter_removed) {
				found = true
				actor_removed = actor
				counter_removed = counter
			}
		}
	}
	if !found {
		return false
	}
	m.entries[elem][actor_removed].delete(counter_removed)
	if m.entries[elem][actor_removed].len == 0 {
		m.entries[elem].delete(actor_removed)
	}
	if m.entries[elem].len == 0 {
		m.entries.delete(elem)
	}
	return true
}

// count returns the number of active occurrences of elem.
pub fn (m &ORMultiset[T]) count(elem T) int {
	if elem !in m.entries {
		return 0
	}
	mut total := 0
	for _, counters in m.entries[elem] {
		total += counters.len
	}
	return total
}

// len returns the total number of active occurrences in the multiset.
pub fn (m &ORMultiset[T]) len() int {
	mut total := 0
	for elem, _ in m.entries {
		total += m.count(elem)
	}
	return total
}

// is_empty reports whether the multiset holds no active occurrences.
pub fn (m &ORMultiset[T]) is_empty() bool {
	return m.len() == 0
}

// elements returns all active occurrences, with each element repeated
// count(elem) times, in unspecified order.
pub fn (m &ORMultiset[T]) elements() []T {
	mut result := []T{}
	for elem, _ in m.entries {
		for _ in 0 .. m.count(elem) {
			result << elem
		}
	}
	return result
}

// dots returns the active dots for elem, ordered by actor and counter.
pub fn (m &ORMultiset[T]) dots(elem T) []Dot {
	mut result := []Dot{}
	if elem !in m.entries {
		return result
	}
	mut actors := m.entries[elem].keys()
	actors.sort()
	for actor in actors {
		mut counters := m.entries[elem][actor].keys()
		counters.sort()
		for counter in counters {
			result << new_dot(actor, counter)
		}
	}
	return result
}

// merge combines another ORMultiset into this one. Active dots seen by both
// remain, dots not observed by the other replica survive as concurrent
// additions, and dots observed but no longer active stay removed. This
// operation is commutative, associative, and idempotent.
pub fn (mut m ORMultiset[T]) merge(other &ORMultiset[T]) {
	mut merged_context := new_dotted_version_vector()
	merged_context.merge(&m.context)
	merged_context.merge(&other.context)
	mut candidates := map[T]u8{}
	for elem, _ in m.entries {
		candidates[elem] = 1
	}
	for elem, _ in other.entries {
		candidates[elem] = 1
	}
	mut merged_entries := map[T]map[string]map[u64]u8{}
	for elem, _ in candidates {
		mut merged_dots := map[string]map[u64]u8{}
		if elem in m.entries {
			for actor, counters in m.entries[elem] {
				for counter, _ in counters {
					dot := new_dot(actor, counter)
					if or_multiset_has_dot(other, elem, actor, counter)
						|| !other.context.contains(dot) {
						or_multiset_add_dot(mut merged_dots, actor, counter)
					}
				}
			}
		}
		if elem in other.entries {
			for actor, counters in other.entries[elem] {
				for counter, _ in counters {
					dot := new_dot(actor, counter)
					if or_multiset_has_dot(m, elem, actor, counter) || !m.context.contains(dot) {
						or_multiset_add_dot(mut merged_dots, actor, counter)
					}
				}
			}
		}
		if merged_dots.len > 0 {
			merged_entries[elem] = merged_dots
		}
	}
	m.context = merged_context
	m.entries = merged_entries
}

fn or_multiset_has_dot[T](m &ORMultiset[T], elem T, actor string, counter u64) bool {
	if elem !in m.entries {
		return false
	}
	if actor !in m.entries[elem] {
		return false
	}
	return counter in m.entries[elem][actor]
}

fn or_multiset_add_dot(mut dots map[string]map[u64]u8, actor string, counter u64) {
	if actor !in dots {
		dots[actor] = map[u64]u8{}
	}
	dots[actor][counter] = 1
}

// == checks whether two ORMultisets have the same causal context and active dots.
pub fn (l &ORMultiset[T]) == (r &ORMultiset[T]) bool {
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
