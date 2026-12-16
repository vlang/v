module crdt

import rand

// DeltaGCounter represents a delta-state grow-only counter (delta G-Counter) in CRDT.
// Like GCounter, its state keeps the maximum count observed for each replica, so a
// full merge is commutative, associative, and idempotent. In addition, every change
// is buffered as a pending delta that take_delta exposes for synchronization.
// Delta entries are absolute per-replica counters rather than increments, which makes
// merge_delta idempotent and safe under retransmission or out-of-order delivery.
pub struct DeltaGCounter {
	identity string
mut:
	counter map[string]int
	pending map[string]int
}

// new_delta_gcounter creates a new DeltaGCounter with a randomly generated unique identity.
pub fn new_delta_gcounter() DeltaGCounter {
	return DeltaGCounter{
		identity: rand.ulid().str()
		counter:  map[string]int{}
		pending:  map[string]int{}
	}
}

// new_delta_gcounter_with_id creates a new DeltaGCounter with a specified replica identity.
pub fn new_delta_gcounter_with_id(id string) DeltaGCounter {
	return DeltaGCounter{
		identity: id
		counter:  map[string]int{}
		pending:  map[string]int{}
	}
}

// id returns the replica identity of this counter.
pub fn (g &DeltaGCounter) id() string {
	return g.identity
}

// increment increments the counter of this replica by 1.
pub fn (mut g DeltaGCounter) increment() {
	g.increment_value(1)
}

// increment_value increments the counter of this replica by the given value.
// The value must be non-negative. Incrementing beyond max_int panics without
// changing the counter.
pub fn (mut g DeltaGCounter) increment_value(val int) {
	if val < 0 {
		panic('cannot decrement a DeltaGCounter')
	}
	if val == 0 {
		return
	}
	previous := g.counter[g.identity] or { 0 }
	if val > max_int - previous {
		panic('crdt: DeltaGCounter counter overflow for replica ${g.identity}')
	}
	next := previous + val
	mut updated_counter := g.counter.clone()
	mut updated_pending := g.pending.clone()
	updated_counter[g.identity] = next
	pending := updated_pending[g.identity] or { 0 }
	if next > pending {
		updated_pending[g.identity] = next
	}
	g.counter = updated_counter
	g.pending = updated_pending
}

// value returns the total accumulated value across all known replicas.
pub fn (g &DeltaGCounter) value() int {
	mut total := 0
	for _, count in g.counter {
		total += count
	}
	return total
}

// take_delta returns the pending delta since the previous call and clears it.
// Each entry holds the latest counter observed for that replica, so applying the
// returned map with merge_delta is idempotent. Remote changes absorbed through
// merge or merge_delta are included as well, allowing deltas to be forwarded.
pub fn (mut g DeltaGCounter) take_delta() map[string]int {
	result := g.pending.clone()
	g.pending = map[string]int{}
	return result
}

// merge combines the full state of another DeltaGCounter into this counter.
// For every replica, the maximum count between both counters is retained, and
// changed entries are buffered for the next take_delta call.
// This operation is commutative, associative, and idempotent.
pub fn (mut g DeltaGCounter) merge(other &DeltaGCounter) {
	mut updated := g.counter.clone()
	mut updated_pending := g.pending.clone()
	for replica, count in other.counter {
		current := updated[replica] or { 0 }
		if count > current {
			updated[replica] = count
			pending := updated_pending[replica] or { 0 }
			if count > pending {
				updated_pending[replica] = count
			}
		}
	}
	g.counter = updated
	g.pending = updated_pending
}

// merge_delta applies a delta returned by take_delta to this counter.
// For every replica, the maximum count between the current state and the delta is
// retained, and changed entries are buffered for the next take_delta call.
// Negative values are rejected with a panic and leave the counter unchanged.
pub fn (mut g DeltaGCounter) merge_delta(delta map[string]int) {
	mut updated := g.counter.clone()
	mut updated_pending := g.pending.clone()
	for replica, count in delta {
		if count < 0 {
			panic('cannot merge negative DeltaGCounter delta')
		}
		current := updated[replica] or { 0 }
		if count > current {
			updated[replica] = count
			pending := updated_pending[replica] or { 0 }
			if count > pending {
				updated_pending[replica] = count
			}
		}
	}
	g.counter = updated
	g.pending = updated_pending
}
