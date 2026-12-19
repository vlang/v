module crdt

import rand

// DeltaPNCounter represents a delta-state positive-negative counter (delta PN-Counter)
// in CRDT. It pairs positive and negative grow-only maps, so its value is the sum of
// positive counts minus the sum of negative counts. Each side keeps the maximum count
// observed for every replica, and changes on either side are buffered as pending
// deltas returned by take_delta as (positive, negative) maps. Delta entries are
// absolute per-replica counters, making merge_delta idempotent and safe under
// retransmission or out-of-order delivery.
pub struct DeltaPNCounter {
	identity string
mut:
	positive         map[string]int
	negative         map[string]int
	pending_positive map[string]int
	pending_negative map[string]int
}

// new_delta_pncounter creates a new DeltaPNCounter with a randomly generated unique identity.
pub fn new_delta_pncounter() DeltaPNCounter {
	identity := rand.ulid().str()
	return DeltaPNCounter{
		identity:         identity
		positive:         map[string]int{}
		negative:         map[string]int{}
		pending_positive: map[string]int{}
		pending_negative: map[string]int{}
	}
}

// new_delta_pncounter_with_id creates a new DeltaPNCounter with a specified replica identity.
pub fn new_delta_pncounter_with_id(id string) DeltaPNCounter {
	return DeltaPNCounter{
		identity:         id
		positive:         map[string]int{}
		negative:         map[string]int{}
		pending_positive: map[string]int{}
		pending_negative: map[string]int{}
	}
}

// id returns the replica identity of this counter.
pub fn (pn &DeltaPNCounter) id() string {
	return pn.identity
}

// increment increments the positive counter of this replica by 1.
pub fn (mut pn DeltaPNCounter) increment() {
	pn.increment_value(1)
}

// increment_value increments the positive counter of this replica by the given value.
// The value must be non-negative. Incrementing beyond max_int panics without
// changing the counter.
pub fn (mut pn DeltaPNCounter) increment_value(incr int) {
	if incr < 0 {
		panic('cannot increment a DeltaPNCounter by a negative value')
	}
	if incr == 0 {
		return
	}
	previous := pn.positive[pn.identity] or { 0 }
	if incr > max_int - previous {
		panic('crdt: DeltaPNCounter counter overflow for replica ${pn.identity}')
	}
	next := previous + incr
	mut updated_positive := pn.positive.clone()
	mut updated_pending := pn.pending_positive.clone()
	updated_positive[pn.identity] = next
	pending := updated_pending[pn.identity] or { 0 }
	if next > pending {
		updated_pending[pn.identity] = next
	}
	pn.positive = updated_positive
	pn.pending_positive = updated_pending
}

// decrement decrements the counter value by 1 by incrementing the negative side.
pub fn (mut pn DeltaPNCounter) decrement() {
	pn.decrement_value(1)
}

// decrement_value decrements the counter value by the given positive magnitude.
// The value must be non-negative. Decrementing beyond max_int panics without
// changing the counter.
pub fn (mut pn DeltaPNCounter) decrement_value(decr int) {
	if decr < 0 {
		panic('cannot decrement by a negative value on a DeltaPNCounter')
	}
	if decr == 0 {
		return
	}
	previous := pn.negative[pn.identity] or { 0 }
	if decr > max_int - previous {
		panic('crdt: DeltaPNCounter counter overflow for replica ${pn.identity}')
	}
	next := previous + decr
	mut updated_negative := pn.negative.clone()
	mut updated_pending := pn.pending_negative.clone()
	updated_negative[pn.identity] = next
	pending := updated_pending[pn.identity] or { 0 }
	if next > pending {
		updated_pending[pn.identity] = next
	}
	pn.negative = updated_negative
	pn.pending_negative = updated_pending
}

// value returns the current effective value of the counter (positive minus negative).
pub fn (pn &DeltaPNCounter) value() int {
	mut positive_total := 0
	for _, count in pn.positive {
		positive_total += count
	}
	mut negative_total := 0
	for _, count in pn.negative {
		negative_total += count
	}
	return positive_total - negative_total
}

// take_delta returns the pending positive and negative deltas since the previous call
// and clears both buffers. Each entry holds the latest counter observed for that
// replica on its side, so applying the maps with merge_delta is idempotent. Remote
// changes absorbed through merge or merge_delta are included as well, allowing deltas
// to be forwarded.
pub fn (mut pn DeltaPNCounter) take_delta() (map[string]int, map[string]int) {
	positive_delta := pn.pending_positive.clone()
	negative_delta := pn.pending_negative.clone()
	pn.pending_positive = map[string]int{}
	pn.pending_negative = map[string]int{}
	return positive_delta, negative_delta
}

fn delta_pncounter_merge_map(current map[string]int, pending map[string]int, incoming map[string]int) (map[string]int, map[string]int) {
	mut updated := current.clone()
	mut updated_pending := pending.clone()
	for replica, count in incoming {
		observed := updated[replica] or { 0 }
		if count > observed {
			updated[replica] = count
			pending_count := updated_pending[replica] or { 0 }
			if count > pending_count {
				updated_pending[replica] = count
			}
		}
	}
	return updated, updated_pending
}

// merge combines the full state of another DeltaPNCounter into this counter.
// Positive and negative sides independently retain the maximum count for every
// replica, and changed entries are buffered for the next take_delta call.
// This operation is commutative, associative, and idempotent.
pub fn (mut pn DeltaPNCounter) merge(other &DeltaPNCounter) {
	merged_positive, merged_pending_positive := delta_pncounter_merge_map(pn.positive,
		pn.pending_positive, other.positive)
	merged_negative, merged_pending_negative := delta_pncounter_merge_map(pn.negative,
		pn.pending_negative, other.negative)
	pn.positive = merged_positive
	pn.negative = merged_negative
	pn.pending_positive = merged_pending_positive
	pn.pending_negative = merged_pending_negative
}

// merge_delta applies positive and negative deltas returned by take_delta to this counter.
// Each side independently retains the maximum count between the current state and the
// delta, and changed entries are buffered for the next take_delta call. Negative
// delta values are rejected with a panic and leave the counter unchanged.
pub fn (mut pn DeltaPNCounter) merge_delta(positive map[string]int, negative map[string]int) {
	for _, count in positive {
		if count < 0 {
			panic('cannot merge negative DeltaPNCounter delta')
		}
	}
	for _, count in negative {
		if count < 0 {
			panic('cannot merge negative DeltaPNCounter delta')
		}
	}
	merged_positive, merged_pending_positive := delta_pncounter_merge_map(pn.positive,
		pn.pending_positive, positive)
	merged_negative, merged_pending_negative := delta_pncounter_merge_map(pn.negative,
		pn.pending_negative, negative)
	pn.positive = merged_positive
	pn.negative = merged_negative
	pn.pending_positive = merged_pending_positive
	pn.pending_negative = merged_pending_negative
}
