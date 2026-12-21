module font

// GidSet is the set of glyph ids in one run at one moment, as a bitset:
// bit gid is set when the run holds that glyph. 64K glyphs need 8KB, one
// memset to clear, one byte op to mark or test.
//
// It answers the only question the substitution pre-filter asks: does any
// glyph of the run fall in this lookup's first-position coverage? A lookup
// whose answer is no cannot match anywhere in the run — every apply path
// coverage-gates position zero first — so the whole walk over the run,
// including the effective-sequence scan that opens it, is skipped.
struct GidSet {
mut:
	bits []u8
}

// new_gid_set answers an empty set, cleared and ready to mark.
fn new_gid_set() GidSet {
	return GidSet{
		bits: []u8{len: 8192}
	}
}

// release frees the set's bits. Every set is 8 KiB and a run builds several
// per lookup, so a build without a garbage collector would leak them fast.
// It is not a free method, so the set type gains no destructor.
@[manualfree]
fn (mut s GidSet) release() {
	unsafe { s.bits.free() }
	s.bits = []u8{}
}

// clear empties the set for the next run. The bits are zeroed rather than
// tracked because a run holds up to thousands of glyphs and tracking them
// costs the same as the memset it would avoid.
fn (mut s GidSet) clear() {
	for i in 0 .. s.bits.len {
		s.bits[i] = 0
	}
}

// mark records one glyph id in the set.
fn (mut s GidSet) mark(gid u16) {
	s.bits[int(gid) >> 3] |= u8(1 << (int(gid) & 7))
}

// has reports whether the set holds this glyph id.
fn (s &GidSet) has(gid u16) bool {
	return s.bits[int(gid) >> 3] & u8(1 << (int(gid) & 7)) != 0
}

// touches reports whether any glyph of the set falls in any of these
// coverage ranges. The ranges are sorted and disjoint, so each is one
// bounded byte-span check: the first and last bytes masked to the range
// edges, the bytes between read whole.
fn (s &GidSet) touches(ranges []CoverageRange) bool {
	for r in ranges {
		start := int(r.first)
		end := int(r.last)
		if start > end {
			continue
		}
		first_byte := start >> 3
		last_byte := end >> 3
		if first_byte == last_byte {
			mask := (0xff << (start & 7)) & (0xff >> (7 - (end & 7)))
			if int(s.bits[first_byte]) & mask != 0 {
				return true
			}
			continue
		}
		if int(s.bits[first_byte]) & (0xff << (start & 7)) != 0 {
			return true
		}
		if int(s.bits[last_byte]) & (0xff >> (7 - (end & 7))) != 0 {
			return true
		}
		for b in first_byte + 1 .. last_byte {
			if s.bits[b] != 0 {
				return true
			}
		}
	}
	return false
}

// coverage_has reports whether one glyph falls in a sorted coverage range set.
// Ranges are sorted and disjoint by the format, so this is the same binary
// search the apply paths already use rather than a scan of every range.
fn coverage_has(ranges []CoverageRange, gid u16) bool {
	return coverage_index(ranges, gid) != none
}

// gid_in_first_coverage is the one-glyph form of lookup_touches_run: can this
// glyph be position zero of any rule this lookup applies? An unreadable lookup
// answers true, the same as lookup_touches_run, so the filter never skips a
// position the old path would have tried.
fn (g &Gsub) gid_in_first_coverage(li u16, gid u16) bool {
	if int(li) >= g.lookups.len {
		return true
	}
	lookup := g.lookups[li]
	if lookup.kind == gsub_lookup_single {
		for s in lookup.singles {
			if coverage_has(s.ranges, gid) {
				return true
			}
		}
		return false
	}
	if lookup.kind == gsub_lookup_multiple {
		for m in lookup.multiples {
			if coverage_has(m.ranges, gid) {
				return true
			}
		}
		return false
	}
	if lookup.kind == gsub_lookup_alternate {
		for a in lookup.alternates {
			if coverage_has(a.ranges, gid) {
				return true
			}
		}
		return false
	}
	if lookup.kind == gsub_lookup_ligature {
		for ls in lookup.ligatures {
			if ls.first == gid {
				return true
			}
		}
		return false
	}
	if lookup.kind == gsub_lookup_context {
		if coverage_has(lookup.context_coverage, gid) {
			return true
		}
		for cc in lookup.context_classes {
			if coverage_has(cc.coverage, gid) {
				return true
			}
		}
		return false
	}
	if lookup.kind == gsub_lookup_chain_context {
		for c in lookup.chains {
			if c.input.len > 0 && coverage_has(c.input[0], gid) {
				return true
			}
		}
		for cg in lookup.chain_glyphs {
			if coverage_has(cg.coverage, gid) {
				return true
			}
		}
		for cc in lookup.chain_classes {
			if coverage_has(cc.coverage, gid) {
				return true
			}
		}
		return false
	}
	return true
}

// first_coverage_hits marks the glyphs of this run that can start a rule of
// this lookup. One entry per distinct gid, then a constant-time test per
// position in the walk, which is what keeps a 100-lookup calt feature off the
// positions no rule can match.
// add_coverage_range marks every gid in these ranges and returns how many
// were marked, so the caller can cap a hostile coverage before it allocates.
fn add_coverage_range(mut s GidSet, ranges []CoverageRange) int {
	mut n := 0
	for r in ranges {
		if r.first > r.last { continue }
		for gid := r.first; ; gid++ {
			s.mark(gid)
			n++
			if gid == r.last { break }
		}
	}
	return n
}

// first_coverage_set builds the set of gids that can start a rule of this
// lookup. Coverage is static for the font, so the range walk is paid once per
// lookup per run instead of once per distinct gid in the run. An unreadable
// lookup shape answers false and the caller falls back to the per-gid path,
// so an optimization never changes which positions are tried.
fn (g &Gsub) first_coverage_set(li u16, mut set GidSet) bool {
	if int(li) >= g.lookups.len {
		return false
	}
	lookup := g.lookups[li]
	mut total := 0
	match lookup.kind {
		gsub_lookup_single {
			for s in lookup.singles { total += add_coverage_range(mut set, s.ranges) }
		}
		gsub_lookup_multiple {
			for m in lookup.multiples { total += add_coverage_range(mut set, m.ranges) }
		}
		gsub_lookup_alternate {
			for a in lookup.alternates { total += add_coverage_range(mut set, a.ranges) }
		}
		gsub_lookup_ligature {
			for ls in lookup.ligatures {
				total++
				if total > 4096 { return false }
				set.mark(ls.first)
			}
		}
		gsub_lookup_context {
			total += add_coverage_range(mut set, lookup.context_coverage)
			for cc in lookup.context_classes { total += add_coverage_range(mut set, cc.coverage) }
		}
		gsub_lookup_chain_context {
			for c in lookup.chains {
				if c.input.len > 0 { total += add_coverage_range(mut set, c.input[0]) }
			}
			for cg in lookup.chain_glyphs { total += add_coverage_range(mut set, cg.coverage) }
			for cc in lookup.chain_classes { total += add_coverage_range(mut set, cc.coverage) }
		}
		else {
			return false
		}
	}
	return total <= 4096
}

// first_coverage_hits marks the glyphs of this run that can start a rule of
// this lookup. The coverage set is built once, then read per distinct gid.
@[manualfree]
fn (g &Gsub) first_coverage_hits(li u16, items []Ligatable) GidSet {
	mut hits := new_gid_set()
	mut cov := new_gid_set()
	defer {
		cov.release()
	}
	if g.first_coverage_set(li, mut cov) {
		mut tested := new_gid_set()
		for item in items {
			gid := item.gid
			if tested.has(gid) { continue }
			tested.mark(gid)
			if cov.has(gid) { hits.mark(gid) }
		}
		tested.release()
		return hits
	}
	// Fallback: an unreadable or very wide coverage keeps the old per-gid path.
	mut tested := new_gid_set()
	for item in items {
		gid := item.gid
		if tested.has(gid) { continue }
		tested.mark(gid)
		if g.gid_in_first_coverage(li, gid) { hits.mark(gid) }
	}
	tested.release()
	return hits
}

// lookup_touches_run reports whether this lookup's first-position coverage
// names any glyph the run holds. A miss means the walk cannot substitute
// anywhere: singles, multiples, alternates and ligatures all resolve
// position zero through their coverage, and every context and chaining
// matcher coverage-gates position zero before reading anything else.
//
// A lookup with no readable first coverage answers true and runs as
// before: skipping is an optimization, and an unrecognized table shape
// keeps the old path rather than inventing a new miss.
fn (g &Gsub) lookup_touches_run(li u16, set &GidSet) bool {
	if int(li) >= g.lookups.len {
		return true
	}
	lookup := g.lookups[li]
	if lookup.kind == gsub_lookup_single {
		for s in lookup.singles {
			if set.touches(s.ranges) {
				return true
			}
		}
		return false
	}
	if lookup.kind == gsub_lookup_multiple {
		for m in lookup.multiples {
			if set.touches(m.ranges) {
				return true
			}
		}
		return false
	}
	if lookup.kind == gsub_lookup_alternate {
		for a in lookup.alternates {
			if set.touches(a.ranges) {
				return true
			}
		}
		return false
	}
	if lookup.kind == gsub_lookup_ligature {
		for ls in lookup.ligatures {
			if set.has(ls.first) {
				return true
			}
		}
		return false
	}
	if lookup.kind == gsub_lookup_context {
		if set.touches(lookup.context_coverage) {
			return true
		}
		for cc in lookup.context_classes {
			if set.touches(cc.coverage) {
				return true
			}
		}
		// A class subtable whose coverage is empty still gates on it:
		// match_context_class_at names no rule without a covered glyph,
		// so nothing is lost by skipping.
		return false
	}
	if lookup.kind == gsub_lookup_chain_context {
		for c in lookup.chains {
			if c.input.len > 0 && set.touches(c.input[0]) {
				return true
			}
		}
		for cg in lookup.chain_glyphs {
			if set.touches(cg.coverage) {
				return true
			}
		}
		for cc in lookup.chain_classes {
			if set.touches(cc.coverage) {
				return true
			}
		}
		return false
	}
	return true
}
