module crdt

// VClock represents a vector clock (version vector) for tracking causality between replicas.
// Each replica identity maps to a monotonically increasing logical counter. Merging takes
// the maximum counter observed for every replica.
pub struct VClock {
mut:
	counters map[string]u64
}

// new_vclock creates a new empty VClock.
pub fn new_vclock() VClock {
	return VClock{
		counters: map[string]u64{}
	}
}

// increment advances the counter for replica by one and returns its new value.
// Incrementing a replica whose counter is max_u64 panics without changing it.
pub fn (mut c VClock) increment(replica string) u64 {
	previous := c.counters[replica] or { u64(0) }
	if previous == max_u64 {
		panic('crdt: VClock counter exhausted for replica ${replica}')
	}
	next := previous + 1
	mut updated := c.counters.clone()
	updated[replica] = next
	c.counters = updated
	return next
}

// get returns the counter currently recorded for replica, or 0 when it is absent.
pub fn (c &VClock) get(replica string) u64 {
	return c.counters[replica] or { u64(0) }
}

// set assigns a counter value to replica. Setting a value of 0 removes the replica.
pub fn (mut c VClock) set(replica string, value u64) {
	mut updated := c.counters.clone()
	if value == 0 {
		updated.delete(replica)
	} else {
		updated[replica] = value
	}
	c.counters = updated
}

// len returns the number of replicas with a nonzero counter.
pub fn (c &VClock) len() int {
	return c.counters.len
}

// replicas returns the tracked replica identities in lexicographic order.
pub fn (c &VClock) replicas() []string {
	mut result := c.counters.keys()
	result.sort()
	return result
}

// == checks whether two VClocks record the same counter for every replica.
pub fn (l &VClock) == (r &VClock) bool {
	if l.counters.len != r.counters.len {
		return false
	}
	for replica, count in l.counters {
		if replica !in r.counters || r.counters[replica] != count {
			return false
		}
	}
	return true
}

// merge combines another VClock into this one by keeping the maximum counter for
// every replica. This operation is commutative, associative, and idempotent.
pub fn (mut c VClock) merge(other &VClock) {
	mut merged := c.counters.clone()
	for replica, count in other.counters {
		if replica !in merged || merged[replica] < count {
			merged[replica] = count
		}
	}
	c.counters = merged
}

// happens_before reports whether this clock causally precedes other, meaning every
// counter is less than or equal to the corresponding counter in other and at least
// one is strictly smaller.
pub fn (c &VClock) happens_before(other &VClock) bool {
	mut strictly_less := false
	for replica, count in c.counters {
		other_count := other.counters[replica] or { u64(0) }
		if count > other_count {
			return false
		}
		if count < other_count {
			strictly_less = true
		}
	}
	for replica, count in other.counters {
		if replica !in c.counters && count > 0 {
			strictly_less = true
		}
	}
	return strictly_less
}

// happens_after reports whether this clock causally follows other.
pub fn (c &VClock) happens_after(other &VClock) bool {
	return other.happens_before(c)
}

// concurrent_with reports whether neither clock causally precedes the other.
pub fn (c &VClock) concurrent_with(other &VClock) bool {
	mut has_less := false
	mut has_greater := false
	for replica, count in c.counters {
		other_count := other.counters[replica] or { u64(0) }
		if count < other_count {
			has_less = true
		}
		if count > other_count {
			has_greater = true
		}
	}
	for replica, count in other.counters {
		if replica !in c.counters && count > 0 {
			has_less = true
		}
	}
	return has_less && has_greater
}
