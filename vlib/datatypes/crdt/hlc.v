module crdt

import rand
import time

// HLCTimestamp is a timestamp produced by a Hybrid Logical Clock. It combines a
// physical wall-clock value with a logical counter and the producing replica id.
// Comparison is a deterministic total order: physical, then logical, then replica.
pub struct HLCTimestamp {
pub:
	physical i64
	logical  u64
	replica  string
}

// compare orders timestamps by physical time, logical counter, and replica id.
// It returns -1, 0, or 1.
pub fn (t &HLCTimestamp) compare(other &HLCTimestamp) int {
	if t.physical < other.physical {
		return -1
	}
	if t.physical > other.physical {
		return 1
	}
	if t.logical < other.logical {
		return -1
	}
	if t.logical > other.logical {
		return 1
	}
	if t.replica < other.replica {
		return -1
	}
	if t.replica > other.replica {
		return 1
	}
	return 0
}

// == checks whether two timestamps have the same time and replica id.
pub fn (l &HLCTimestamp) == (r &HLCTimestamp) bool {
	return l.compare(r) == 0
}

// < reports whether this timestamp sorts before other.
pub fn (l &HLCTimestamp) < (r &HLCTimestamp) bool {
	return l.compare(r) < 0
}

// HLC is a Hybrid Logical Clock for a single replica. tick advances the clock
// for a local event and receive incorporates a timestamp from a remote replica.
// The clock stays monotonic even when the wall clock moves backwards or when
// remote timestamps are ahead of the local wall clock.
pub struct HLC {
pub:
	replica_id string
mut:
	physical i64
	logical  u64
}

// new_hlc creates a new HLC with a randomly generated unique replica identity.
pub fn new_hlc() HLC {
	return HLC{
		replica_id: rand.ulid().str()
	}
}

// new_hlc_with_id creates a new HLC with the given replica identity.
pub fn new_hlc_with_id(id string) HLC {
	return HLC{
		replica_id: id
	}
}

// new_hlc_with_state creates an HLC restored from a previously persisted state.
pub fn new_hlc_with_state(id string, physical i64, logical u64) HLC {
	return HLC{
		replica_id: id
		physical:   physical
		logical:    logical
	}
}

// id returns the replica identity of this clock.
pub fn (h &HLC) id() string {
	return h.replica_id
}

// current returns the clock's current timestamp without advancing it.
pub fn (h &HLC) current() HLCTimestamp {
	return HLCTimestamp{
		physical: h.physical
		logical:  h.logical
		replica:  h.replica_id.clone()
	}
}

fn wall_now_millis() i64 {
	return time.now().unix_milli()
}

// tick advances the clock for a local event using the current UTC wall clock.
pub fn (mut h HLC) tick() HLCTimestamp {
	return h.tick_at(wall_now_millis())
}

// tick_at advances the clock for a local event at the given wall time in
// milliseconds. It is useful for deterministic clocks and tests.
pub fn (mut h HLC) tick_at(wall_millis i64) HLCTimestamp {
	if wall_millis > h.physical {
		h.physical = wall_millis
		h.logical = 0
	} else {
		if h.logical == max_u64 {
			panic('crdt: HLC logical counter exhausted for replica ${h.replica_id}')
		}
		h.logical++
	}
	return h.current()
}

// receive incorporates a timestamp received from another replica using the
// current UTC wall clock and returns the updated local timestamp.
pub fn (mut h HLC) receive(remote &HLCTimestamp) HLCTimestamp {
	return h.receive_at(remote, wall_now_millis())
}

// receive_at incorporates a remote timestamp using the given wall time in
// milliseconds and returns the updated local timestamp.
pub fn (mut h HLC) receive_at(remote &HLCTimestamp, wall_millis i64) HLCTimestamp {
	mut max_physical := h.physical
	if remote.physical > max_physical {
		max_physical = remote.physical
	}
	if wall_millis > max_physical {
		max_physical = wall_millis
	}
	if max_physical == h.physical && max_physical == remote.physical {
		max_logical := if h.logical > remote.logical { h.logical } else { remote.logical }
		if max_logical == max_u64 {
			panic('crdt: HLC logical counter exhausted for replica ${h.replica_id}')
		}
		h.logical = max_logical + 1
	} else if max_physical == h.physical {
		if h.logical == max_u64 {
			panic('crdt: HLC logical counter exhausted for replica ${h.replica_id}')
		}
		h.logical++
	} else if max_physical == remote.physical {
		if remote.logical == max_u64 {
			panic('crdt: HLC logical counter exhausted for replica ${h.replica_id}')
		}
		h.physical = remote.physical
		h.logical = remote.logical + 1
	} else {
		h.physical = wall_millis
		h.logical = 0
	}
	return h.current()
}
