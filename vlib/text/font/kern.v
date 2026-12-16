module font

// The legacy `kern` table: per-pair kerning from before GPOS.
//
// A format 0 subtable is an ordered list of (left, right, value) triples in
// glyph ids, with value in design units, negative tightening the pair. Only
// the Microsoft variant is read: table version 0, subtable version 0, format
// 0, horizontal values, and none of the minimum, cross-stream or override
// bits. Anything else in the table — vertical subtables, the class-based
// format 2, Apple's override bit, Apple's version-1 table layout — is skipped
// subtable by subtable, the way an unknown GPOS lookup type is skipped rather
// than refused: a font that kerns horizontally through one subtable and
// vertically through another still kerns horizontally here.
//
// What this deliberately does not do is interpret the pairs: they name glyph
// ids, and the shaping pass asks about the glyphs it already produced, the
// same ids the GPOS pair rules are written against. A pair the font names is
// therefore a question with one lookup and no script in it — the table has
// no script or language records, which is the whole reason GPOS replaced it.

// KernPair is one legacy kerning pair: tighten left's advance by value design
// units when right follows it. Value is signed: negative closes the pair up,
// positive opens it.
pub struct KernPair {
pub:
	left  u16
	right u16
	value i16
}

// KernTable is a parsed legacy `kern` table, reduced to its usable pairs.
//
// pairs holds every horizontal format-0 pair of every accepted subtable,
// deduplicated keeping the first occurrence and sorted by (left, right), so
// lookup is a binary search. Duplicates across subtables are pathological —
// a font writes one value per pair — and first-wins keeps the answer
// deterministic whichever subtable a second one repeats.
pub struct KernTable {
pub mut:
	pairs []KernPair
}

// new_kern parses the `kern` table, or returns none when there is nothing
// usable in it: no table at all, a version this reader does not speak, a
// truncation anywhere in what it does read, or no accepted subtable left
// after skipping. A table that only kerns vertically is the same as no table,
// not an error: there is no vertical legacy path to feed it to.
//
// Only format 0 is read. Format 2 (class-based) stays open: no measured font
// needs it here, and a reader verified only against tables built to match it
// is the fixture-matches-reader failure.
pub fn new_kern(raw []u8) ?&KernTable {
	if raw.len < 4 {
		return none
	}
	r := new_reader(raw)
	// Table version 0 is the Microsoft layout and Apple's old one, which
	// share the subtable header this reads. Apple's version-1 table puts
	// 32-bit lengths where this reads 16-bit ones, so it is refused
	// rather than read at half stride.
	if r.u16_at(0) != 0 {
		return none
	}
	n := int(r.u16_at(2))
	mut pairs := []KernPair{}
	mut at := 4
	for _ in 0 .. n {
		if !r.has(at, 6) {
			return none
		}
		ver := r.u16_at(at)
		length := int(r.u16_at(at + 2))
		coverage := r.u16_at(at + 4)
		// A length that cannot hold the fixed part of a format 0 body, or
		// that runs past the table, is corruption rather than a short
		// table: trusting it parks the next subtable at the wrong offset
		// and every pair after it is read from the wrong bytes.
		if length < 14 || !r.has(at, length) {
			return none
		}
		if ver == 0 && coverage >> 8 == 0 && coverage & 0x0001 != 0
			&& coverage & 0x000e == 0 {
			// Format 0, horizontal, without the minimum, cross-stream or
			// override bits: the Microsoft kern subtable. The three words
			// after the pair count are the binary-search accelerator the
			// font was built with; the pairs are read straight through
			// them instead, so a font that wrote them wrongly still reads.
			n_pairs := int(r.u16_at(at + 6))
			if 14 + n_pairs * 6 > length {
				return none
			}
			for k in 0 .. n_pairs {
				base := at + 14 + k * 6
				pairs << KernPair{
					left:  r.u16_at(base)
					right: r.u16_at(base + 2)
					value: r.i16_at(base + 4)
				}
			}
		}
		// Anything else — a vertical subtable, format 2, Apple's override
		// bit, a future version — is skipped by its own length, which is
		// the one field every subtable header carries. (A zero length never
		// reaches here: it fails the length check above.)
		at += length
	}
	if pairs.len == 0 {
		return none
	}
	// Deduplicate keeping the first occurrence, then sort for the binary
	// search below. Sorting first would keep whichever duplicate the sort
	// happened to order first, which is an implementation detail rather
	// than the font's order.
	mut seen := map[u32]bool{}
	mut uniq := []KernPair{cap: pairs.len}
	for p in pairs {
		key := u32(p.left) << 16 | u32(p.right)
		if key !in seen {
			seen[key] = true
			uniq << p
		}
	}
	// An insertion sort by (left, right): the comparator sort() takes is
	// a single comparison, which cannot name two keys, and a general sort
	// here would be proving less than the search below assumes.
	for i in 1 .. uniq.len {
		mut j := i
		for j > 0
			&& (uniq[j].left < uniq[j - 1].left
				|| (uniq[j].left == uniq[j - 1].left && uniq[j].right < uniq[j - 1].right)) {
			uniq[j], uniq[j - 1] = uniq[j - 1], uniq[j]
			j--
		}
	}
	return &KernTable{
		pairs: uniq
	}
}

// offset_for answers the legacy adjustment for one pair of glyph ids, in
// design units: negative tightens, positive opens. None means the table
// names no rule for this pair, which is the common case — most pairs are
// unkerned — and the caller leaves the advance alone rather than inventing
// a value for it.
pub fn (t &KernTable) offset_for(left u16, right u16) ?int {
	mut lo := 0
	mut hi := t.pairs.len
	for lo < hi {
		mid := (lo + hi) >> 1
		p := t.pairs[mid]
		if p.left < left || (p.left == left && p.right < right) {
			lo = mid + 1
		} else if p.left > left || (p.left == left && p.right > right) {
			hi = mid
		} else {
			return int(p.value)
		}
	}
	return none
}
