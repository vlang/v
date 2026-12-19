module crdt

// DottedVersionVector represents a causal context as a set of dots. Each
// actor's contiguous observed prefix is stored compactly in versions, while
// non-contiguous dots above that prefix are kept in explicit. Counter 0 is not
// a valid dot and is ignored by add/contains. Merging takes the union of both
// contexts, compacts contiguous prefixes, and is commutative, associative, and
// idempotent.
pub struct DottedVersionVector {
mut:
	versions map[string]u64
	explicit map[string]map[u64]u8
}

// new_dotted_version_vector creates an empty DottedVersionVector.
pub fn new_dotted_version_vector() DottedVersionVector {
	return DottedVersionVector{
		versions: map[string]u64{}
		explicit: map[string]map[u64]u8{}
	}
}

// from_dots creates a DottedVersionVector containing the given dots.
// Duplicate and out-of-order dots are normalized into compact prefixes.
pub fn from_dots(dots []Dot) DottedVersionVector {
	mut dvv := new_dotted_version_vector()
	for dot in dots {
		dvv.add(dot)
	}
	return dvv
}

// add records dot in the causal context. Counter 0 and already-covered dots
// are ignored; newly completed contiguous dots are compacted into versions.
pub fn (mut dvv DottedVersionVector) add(dot Dot) {
	if dot.counter == 0 {
		return
	}
	current := dvv.versions[dot.actor] or { u64(0) }
	if dot.counter <= current {
		return
	}
	if dot.actor !in dvv.explicit {
		dvv.explicit[dot.actor] = map[u64]u8{}
	}
	mut counters := dvv.explicit[dot.actor].clone()
	counters[dot.counter] = 1
	dvv.explicit[dot.actor] = counters
	dvv.compact_actor(dot.actor)
}

fn (mut dvv DottedVersionVector) compact_actor(actor string) {
	if actor !in dvv.explicit {
		return
	}
	current := dvv.versions[actor] or { u64(0) }
	mut counters := dvv.explicit[actor].clone()
	mut compacted := current
	mut candidate := current + 1
	for {
		if candidate !in counters {
			break
		}
		counters.delete(candidate)
		compacted = candidate
		if candidate == max_u64 {
			break
		}
		candidate++
	}
	if compacted > current {
		mut updated_versions := dvv.versions.clone()
		updated_versions[actor] = compacted
		dvv.versions = updated_versions
	}
	if counters.len == 0 {
		dvv.explicit.delete(actor)
	} else {
		dvv.explicit[actor] = counters
	}
}

// contains reports whether the causal context includes dot.
pub fn (dvv &DottedVersionVector) contains(dot Dot) bool {
	if dot.counter == 0 {
		return false
	}
	version := dvv.versions[dot.actor] or { u64(0) }
	if dot.counter <= version {
		return true
	}
	if dot.actor in dvv.explicit {
		return dot.counter in dvv.explicit[dot.actor]
	}
	return false
}

// version returns the largest contiguous prefix observed for actor, or 0.
// Explicit dots above that prefix are not included; use contains(dot) for them.
pub fn (dvv &DottedVersionVector) version(actor string) u64 {
	return dvv.versions[actor] or { u64(0) }
}

// len returns the number of actors with at least one observed dot.
pub fn (dvv &DottedVersionVector) len() int {
	mut count := dvv.versions.len
	for actor, counters in dvv.explicit {
		if counters.len > 0 && actor !in dvv.versions {
			count++
		}
	}
	return count
}

// is_empty reports whether the context contains no dots.
pub fn (dvv &DottedVersionVector) is_empty() bool {
	return dvv.versions.len == 0 && dvv.explicit.len == 0
}

// actors returns the tracked actor identities in lexicographic order.
pub fn (dvv &DottedVersionVector) actors() []string {
	mut seen := map[string]u8{}
	for actor, version in dvv.versions {
		if version > 0 {
			seen[actor] = 1
		}
	}
	for actor, counters in dvv.explicit {
		if counters.len > 0 {
			seen[actor] = 1
		}
	}
	mut result := seen.keys()
	result.sort()
	return result
}

// dot_count returns the total number of dots in the causal context, including
// the contiguous prefixes and explicit dots.
pub fn (dvv &DottedVersionVector) dot_count() u64 {
	mut total := u64(0)
	for _, version in dvv.versions {
		total += version
	}
	for _, counters in dvv.explicit {
		total += u64(counters.len)
	}
	return total
}

// merge combines another DottedVersionVector into this one by taking the union
// of observed dots and compacting contiguous prefixes.
// This operation is commutative, associative, and idempotent.
pub fn (mut dvv DottedVersionVector) merge(other &DottedVersionVector) {
	mut merged_versions := map[string]u64{}
	for actor, version in dvv.versions {
		if version > 0 {
			merged_versions[actor] = version
		}
	}
	for actor, version in other.versions {
		if version == 0 {
			continue
		}
		current := merged_versions[actor] or { u64(0) }
		if version > current {
			merged_versions[actor] = version
		}
	}
	mut merged_explicit := map[string]map[u64]u8{}
	for actor, counters in dvv.explicit {
		prefix := merged_versions[actor] or { u64(0) }
		mut kept := map[u64]u8{}
		for counter, _ in counters {
			if counter > prefix {
				kept[counter] = 1
			}
		}
		if kept.len > 0 {
			merged_explicit[actor] = kept
		}
	}
	for actor, counters in other.explicit {
		prefix := merged_versions[actor] or { u64(0) }
		mut kept := if actor in merged_explicit {
			merged_explicit[actor].clone()
		} else {
			map[u64]u8{}
		}
		for counter, _ in counters {
			if counter > prefix {
				kept[counter] = 1
			}
		}
		if kept.len > 0 {
			merged_explicit[actor] = kept
		}
	}
	dvv.versions = merged_versions
	dvv.explicit = merged_explicit
	for actor in dvv.explicit.keys() {
		dvv.compact_actor(actor)
	}
}

// == checks whether two DottedVersionVectors represent the same causal set.
pub fn (l &DottedVersionVector) == (r &DottedVersionVector) bool {
	if l.versions.len != r.versions.len || l.explicit.len != r.explicit.len {
		return false
	}
	for actor, version in l.versions {
		if actor !in r.versions || r.versions[actor] != version {
			return false
		}
	}
	for actor, counters in l.explicit {
		if actor !in r.explicit {
			return false
		}
		other_counters := r.explicit[actor]
		if counters.len != other_counters.len {
			return false
		}
		for counter, _ in counters {
			if counter !in other_counters {
				return false
			}
		}
	}
	return true
}

fn (l &DottedVersionVector) is_subset_of(other &DottedVersionVector) bool {
	for actor, version in l.versions {
		other_version := other.versions[actor] or { u64(0) }
		if version > other_version {
			return false
		}
	}
	for actor, counters in l.explicit {
		other_version := other.versions[actor] or { u64(0) }
		for counter, _ in counters {
			if counter <= other_version {
				continue
			}
			if actor !in other.explicit || counter !in other.explicit[actor] {
				return false
			}
		}
	}
	return true
}

// happens_before reports whether this context is a strict subset of other:
// every observed dot is in other and other has at least one additional dot.
pub fn (l &DottedVersionVector) happens_before(other &DottedVersionVector) bool {
	return l.is_subset_of(other) && l != other
}

// happens_after reports whether other causally precedes this context.
pub fn (l &DottedVersionVector) happens_after(other &DottedVersionVector) bool {
	return other.happens_before(l)
}

// concurrent_with reports whether neither context causally precedes the other.
// Equal contexts are not concurrent.
pub fn (l &DottedVersionVector) concurrent_with(other &DottedVersionVector) bool {
	return !l.is_subset_of(other) && !other.is_subset_of(l)
}
