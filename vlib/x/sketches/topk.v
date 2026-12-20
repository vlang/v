module sketches

pub struct TopKResult {
pub:
	key   string
	count u64
}

// SpaceSaving tracks the most frequent keys in bounded memory.
pub struct SpaceSaving {
pub:
	capacity int
mut:
	keys   []string
	counts []u64
}

// new_space_saving returns a SpaceSaving tracker that keeps at most `capacity` keys.
pub fn new_space_saving(capacity int) !SpaceSaving {
	if capacity < 1 {
		return error('capacity must be at least 1')
	}
	return SpaceSaving{ capacity: capacity }
}

fn min_index(counts []u64) int {
	mut best := 0
	for i in 1 .. counts.len {
		if counts[i] < counts[best] {
			best = i
		}
	}
	return best
}

// add records `count` occurrences of `key`. When the tracker is full, it
// replaces the key with the smallest count. Counts saturate instead of wrapping.
pub fn (mut s SpaceSaving) add(key string, count u64) {
	// A zero-weight observation must not insert or evict a real one.
	if count == 0 {
		return
	}
	for i in 0 .. s.keys.len {
		if s.keys[i] == key {
			s.counts[i] = saturating_add(s.counts[i], count)
			return
		}
	}
	if s.keys.len < s.capacity {
		s.keys << key
		s.counts << count
		return
	}
	idx := min_index(s.counts)
	min_count := s.counts[idx]
	s.keys[idx] = key
	s.counts[idx] = saturating_add(min_count, count)
}

// count returns the tracked (over)estimate for `key`, or 0 if it is not tracked.
pub fn (s &SpaceSaving) count(key string) u64 {
	for i in 0 .. s.keys.len {
		if s.keys[i] == key {
			return s.counts[i]
		}
	}
	return 0
}

// top returns the `k` most frequent tracked keys, largest count first.
// A `k` of 0 or less returns every tracked key.
pub fn (s &SpaceSaving) top(k int) []TopKResult {
	mut pairs := []TopKResult{len: s.keys.len}
	for i in 0 .. s.keys.len {
		pairs[i] = TopKResult{s.keys[i], s.counts[i]}
	}
	pairs.sort(a.count > b.count)
	n := if k > 0 && k < pairs.len { k } else { pairs.len }
	return pairs[..n].clone()
}
