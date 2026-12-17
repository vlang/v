module crdt

import rand

struct MVRegisterEntry[T] {
	seq   int
	value T
}

// MVRegister represents a state-based Multi-Value Register (MV-Register) in CRDT.
// Concurrent writes are all preserved instead of being resolved by a timestamp.
// Each write supersedes every value observed by the writing replica, while
// values written concurrently remain available. Replica identities must be unique.
pub struct MVRegister[T] {
	replica_id string
mut:
	clock   map[string]int
	entries map[string]MVRegisterEntry[T]
}

// new_mvregister creates a new empty MVRegister with a random replica identity.
pub fn new_mvregister[T]() MVRegister[T] {
	return MVRegister[T]{
		replica_id: rand.ulid().str()
		clock:      map[string]int{}
		entries:    map[string]MVRegisterEntry[T]{}
	}
}

// new_mvregister_with_id creates a new empty MVRegister with the given replica identity.
pub fn new_mvregister_with_id[T](id string) MVRegister[T] {
	return MVRegister[T]{
		replica_id: id
		clock:      map[string]int{}
		entries:    map[string]MVRegisterEntry[T]{}
	}
}

// id returns the replica identity of this register.
pub fn (r &MVRegister[T]) id() string {
	return r.replica_id
}

// set writes a value, superseding all values currently observed by this replica.
// Concurrent values that this replica has not observed are kept only after they
// are merged into it later.
pub fn (mut r MVRegister[T]) set(value T) {
	mut next_seq := 1
	if r.replica_id in r.clock {
		next_seq = r.clock[r.replica_id] + 1
	}
	mut next_clock := r.clock.clone()
	next_clock[r.replica_id] = next_seq
	r.clock = next_clock
	r.entries = map[string]MVRegisterEntry[T]{}
	r.entries[r.replica_id] = MVRegisterEntry[T]{
		seq:   next_seq
		value: value
	}
}

// values returns all concurrent values in ascending writer identity order.
// Each concurrent write contributes one entry; equal values written concurrently
// are not deduplicated.
pub fn (r &MVRegister[T]) values() []T {
	mut writers := r.entries.keys()
	writers.sort()
	mut result := []T{cap: writers.len}
	for writer in writers {
		result << r.entries[writer].value
	}
	return result
}

// len returns the number of concurrent values currently stored in the register.
pub fn (r &MVRegister[T]) len() int {
	return r.entries.len
}

// merge combines another MVRegister into this one.
// Entries observed and superseded by either side are discarded; concurrent
// entries from both sides are kept. The operation is commutative, associative,
// and idempotent.
pub fn (mut r MVRegister[T]) merge(other &MVRegister[T]) {
	mut merged := map[string]MVRegisterEntry[T]{}
	for writer, entry in r.entries {
		other_clock := other.clock[writer] or { 0 }
		same_dot := writer in other.entries && other.entries[writer].seq == entry.seq
		if entry.seq > other_clock || same_dot {
			merged[writer] = entry
		}
	}
	for writer, entry in other.entries {
		if writer in merged {
			continue
		}
		own_clock := r.clock[writer] or { 0 }
		if entry.seq > own_clock {
			merged[writer] = entry
		}
	}
	mut merged_clock := r.clock.clone()
	for writer, seq in other.clock {
		if writer !in merged_clock || merged_clock[writer] < seq {
			merged_clock[writer] = seq
		}
	}
	r.clock = merged_clock
	r.entries = merged
}

// == checks whether two MVRegisters have the same causal context and live entries.
pub fn (l &MVRegister[T]) == (r &MVRegister[T]) bool {
	if l.clock.len != r.clock.len || l.entries.len != r.entries.len {
		return false
	}
	for writer, seq in l.clock {
		if writer !in r.clock || r.clock[writer] != seq {
			return false
		}
	}
	for writer, entry in l.entries {
		if writer !in r.entries {
			return false
		}
		other_entry := r.entries[writer]
		if other_entry.seq != entry.seq || other_entry.value != entry.value {
			return false
		}
	}
	return true
}
