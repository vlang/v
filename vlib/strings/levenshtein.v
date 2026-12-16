module strings

import math.bits

@[direct_array_access; ignore_overflow]
fn levenshtein_adaptive(a0 string, b0 string) int {
	if a0 == '' { return b0.len }
	if b0 == '' { return a0.len }
	if a0 == b0 { return 0 }
	a := if a0.len <= b0.len { a0 } else { b0 }
	b := if a0.len <= b0.len { b0 } else { a0 }
	mut start := 0
	mut ae := a.len
	mut be := b.len
	if a[0] == b[0] {
		$if !js {
			for ae - start >= 16 {
				// The shorter string has at least 16 bytes remaining.
				if unsafe { vmemcmp(a.str + start, b.str + start, 16) } != 0 { break }
				start += 16
			}
		}
		for start < ae && a[start] == b[start] { start++ }
	}
	if ae > start && a[ae - 1] == b[be - 1] {
		$if !js {
			for ae - start >= 16 {
				// Both suffixes end at least 16 bytes after start.
				if unsafe { vmemcmp(a.str + ae - 16, b.str + be - 16, 16) } != 0 { break }
				ae -= 16
				be -= 16
			}
		}
		for ae > start && a[ae - 1] == b[be - 1] {
			ae--
			be--
		}
	}
	m := ae - start
	n := be - start
	if m == 0 { return n }
	if m == 1 {
		for i in start .. be { if b[i] == a[start] { return n - 1 } }
		return n
	}
	if m <= 8 { return levenshtein_swar(a, b, start, m, n) }
	if m <= 64 { return levenshtein_word(a, b, start, m, n) }
	if m >= 96 {
		mut limit := m / 16
		if limit < 8 { limit = 8 }
		if limit > 128 { limit = 128 }
		if n - m <= limit {
			d := levenshtein_wavefront(a, b, start, m, n, limit)
			if d >= 0 { return d }
		}
	}
	if m <= 128 { return levenshtein_two_words(a, b, start, m, n) }
	// A block may need 34 u64s. Leave room for the array header and alignment
	// when the allocation size must fit into a 32-bit int.
	if (m - 1) / 64 + 1 > (max_int - 31) / (34 * 8) {
		return levenshtein_dp(a, b)
	}
	return levenshtein_dense(a, b, start, m, n)
}

// Compact the alphabet to actual bytes in the pattern. Slot zero stays empty.
// One equality-mask load instead of the old nibble pair per block.
@[direct_array_access; ignore_overflow]
fn levenshtein_dense(a string, b string, start int, m int, n int) int {
	blocks := ((m - 1) >> 6) + 1
	mut slots := [256]u16{}
	mut count := u16(0)
	for i in 0 .. m {
		c := a[start + i]
		if slots[c] == 0 {
			count++
			if count > 31 { return levenshtein_blocks(a, b, start, m, n) }
			slots[c] = count
		}
	}
	pbase := (int(count) + 1) * blocks
	vbase := pbase + blocks
	mut state := []u64{len: vbase + blocks}
	defer {
		$if !autofree {
			// This scratch array is local and has no aliases.
			unsafe { state.free() }
		}
	}
	for k in 0 .. blocks { state[pbase + k] = ~u64(0) }
	for i in 0 .. m {
		state[int(slots[a[start + i]]) * blocks + (i >> 6)] |= u64(1) << u32(i & 63)
	}
	for j in start .. start + n {
		base := int(slots[b[j]]) * blocks
		mut ac := u64(0)
		mut pc := u64(1)
		mut mc := u64(0)
		for k in 0 .. blocks {
			p := state[pbase + k]
			v := state[vbase + k]
			e := state[base + k]
			xv := e | v
			s := (e & p) + p + ac
			// For x=p, y=e&p, carry-out = ((x&y)|((x|y)&~s))>>63.
			ac = (p & (e | ~s)) >> 63
			xh := (s ^ p) | e
			ph := v | ~(xh | p)
			mh := p & xh
			ps := (ph << 1) | pc
			ms := (mh << 1) | mc
			pc = ph >> 63
			mc = mh >> 63
			state[pbase + k] = ms | ~(xv | ps)
			state[vbase + k] = ps & xv
		}
	}
	mut score := n
	for k in 0 .. blocks - 1 {
		score += bits.ones_count_64(state[pbase + k]) - bits.ones_count_64(state[vbase + k])
	}
	mask := ~u64(0) >> u32(63 - ((m - 1) & 63))
	score += bits.ones_count_64(state[vbase - 1] & mask) - bits.ones_count_64(state[vbase + blocks - 1] & mask)
	return score
}

// The terminal column stores vertical first differences. Telescope them:
// D(m,n) = n + popcount(P & valid) - popcount(M & valid).
@[direct_array_access; ignore_overflow]
fn levenshtein_swar(a string, b string, start int, m int, n int) int {
	mut packed := u64(0)
	for i in 0 .. m { packed |= u64(a[start + i]) << u32(i * 8) }
	mask := (u64(1) << u32(m)) - 1
	mut p := ~u64(0)
	mut v := u64(0)
	for j in start .. start + n {
		x := packed ^ (u64(b[j]) * u64(0x0101010101010101))
		equal := ~(((x & u64(0x7f7f7f7f7f7f7f7f)) + u64(0x7f7f7f7f7f7f7f7f)) | x | u64(0x7f7f7f7f7f7f7f7f))
		e := (((equal >> 7) * u64(0x0102040810204080)) >> 56) & mask
		xv := e | v
		xh := (((e & p) + p) ^ p) | e
		ps := ((v | ~(xh | p)) << 1) | 1
		ms := (p & xh) << 1
		p = ms | ~(xv | ps)
		v = ps & xv
	}
	return n + (bits.ones_count_64(p & mask) - bits.ones_count_64(v & mask))
}

@[direct_array_access; ignore_overflow]
fn levenshtein_word(a string, b string, start int, m int, n int) int {
	mut eq := [256]u64{}
	mut bit := u64(1)
	for i in 0 .. m {
		eq[a[start + i]] |= bit
		bit <<= 1
	}
	mut p := ~u64(0)
	mut v := u64(0)
	for j in start .. start + n {
		e := eq[b[j]]
		xv := e | v
		xh := (((e & p) + p) ^ p) | e
		ps := ((v | ~(xh | p)) << 1) | 1
		ms := (p & xh) << 1
		p = ms | ~(xv | ps)
		v = ps & xv
	}
	mask := ~u64(0) >> u32(64 - m)
	return n + (bits.ones_count_64(p & mask) - bits.ones_count_64(v & mask))
}

struct LevenshteinEqPair {
mut:
	lo u64
	hi u64
}

@[direct_array_access; ignore_overflow]
fn levenshtein_two_words(a string, b string, start int, m int, n int) int {
	mut eq := [256]LevenshteinEqPair{}
	mut bit := u64(1)
	for i in 0 .. 64 {
		eq[a[start + i]].lo |= bit
		bit <<= 1
	}
	bit = 1
	for i in 64 .. m {
		eq[a[start + i]].hi |= bit
		bit <<= 1
	}
	mut p0 := ~u64(0)
	mut p1 := ~u64(0)
	mut v0 := u64(0)
	mut v1 := u64(0)
	for j in start .. start + n {
		e := eq[b[j]]
		xv0 := e.lo | v0
		xv1 := e.hi | v1
		s0 := (e.lo & p0) + p0
		s1 := (e.hi & p1) + p1 + u64(s0 < p0)
		xh0 := (s0 ^ p0) | e.lo
		xh1 := (s1 ^ p1) | e.hi
		ph0 := v0 | ~(xh0 | p0)
		ph1 := v1 | ~(xh1 | p1)
		mh0 := p0 & xh0
		mh1 := p1 & xh1
		ps0 := (ph0 << 1) | 1
		ps1 := (ph1 << 1) | (ph0 >> 63)
		ms0 := mh0 << 1
		ms1 := (mh1 << 1) | (mh0 >> 63)
		p0 = ms0 | ~(xv0 | ps0)
		p1 = ms1 | ~(xv1 | ps1)
		v0 = ps0 & xv0
		v1 = ps1 & xv1
	}
	mask := ~u64(0) >> u32(128 - m)
	return n + (bits.ones_count_64(p0) - bits.ones_count_64(v0) + bits.ones_count_64(p1 & mask) - bits.ones_count_64(v1 & mask))
}

// In-place furthest-reaching wavefront. Save the previous left and middle cells before
// overwriting them. The right cell is still unmodified. Outside the previous
// layer, both sentinel cells are -1. No per-layer array copies are required.
@[direct_array_access; ignore_overflow]
fn levenshtein_wavefront(a string, b string, start int, m int, n int, limit int) int {
	mut front := [259]int{}
	diagonal_base := 129
	mut x := 0
	for x < m && x < n && a[start + x] == b[start + x] { x++ }
	if x == m && x == n { return 0 }
	front[diagonal_base] = x
	front[diagonal_base - 1] = -1
	front[diagonal_base + 1] = -1
	for d in 1 .. limit + 1 {
		front[diagonal_base - d - 1] = -1
		front[diagonal_base + d + 1] = -1
		mut left := -1
		mut furthest := 0
		for k in -d .. d + 1 {
			idx := diagonal_base + k
			sub := front[idx]
			del := left
			ins := front[idx + 1]
			left = sub
			mut best := -1
			if sub >= 0 && sub < m && sub - k >= 0 && sub - k < n { best = sub + 1 }
			if del >= 0 && del < m && del - k + 1 >= 0 && del - k + 1 <= n && del + 1 > best {
				best = del + 1
			}
			if ins >= 0 && ins <= m && ins - k - 1 >= 0 && ins - k - 1 < n && ins > best {
				best = ins
			}
			if best < 0 {
				front[idx] = -1
				continue
			}
			mut xx := best
			mut yy := best - k
			if xx < m && yy < n && a[start + xx] == b[start + yy] {
				$if !js {
					for m - xx >= 16 && n - yy >= 16 {
						// The loop bounds guarantee 16 readable bytes in each string.
						if unsafe { vmemcmp(a.str + start + xx, b.str + start + yy, 16) } != 0 {
							break
						}
						xx += 16
						yy += 16
					}
				}
				for xx < m && yy < n && a[start + xx] == b[start + yy] {
					xx++
					yy++
				}
			}
			if xx == m && yy == n { return d }
			front[idx] = xx
			if xx > furthest { furthest = xx }
		}
		// For random inputs this rejects after eight edits. No approximate
		// distance is ever returned; a failed attempt triggers dense Myers.
		if d >= 8 && d % 8 == 0 && furthest < d * 5 { return -1 }
	}
	return -1
}

@[direct_array_access; ignore_overflow]
fn levenshtein_blocks(a string, b string, start int, m int, n int) int {
	blocks := (m - 1) / 64 + 1
	// Two nibble tables, rather than 256 masks per block.
	mut masks := []u64{len: 34 * blocks}
	defer {
		$if !autofree {
			// This scratch array is local and has no aliases.
			unsafe { masks.free() }
		}
	}
	pbase := 32 * blocks
	vbase := 33 * blocks
	for k in 0 .. blocks { masks[pbase + k] = ~u64(0) }
	for i in 0 .. m {
		c := a[start + i]
		k := i / 64
		bit := u64(1) << u32(i % 64)
		masks[int(c & 15) * blocks + k] |= bit
		masks[(16 + int(c >> 4)) * blocks + k] |= bit
	}
	top := u64(1) << u32((m - 1) % 64)
	mut score := m
	for j in start .. start + n {
		c := b[j]
		lo := int(c & 15) * blocks
		hi := (16 + int(c >> 4)) * blocks
		mut addcarry := u64(0)
		mut pcarry := u64(1)
		mut mcarry := u64(0)
		for k in 0 .. blocks {
			pv := masks[pbase + k]
			mv := masks[vbase + k]
			e := masks[lo + k] & masks[hi + k]
			xv := e | mv
			s := (e & pv) + pv
			t := s + addcarry
			addcarry = u64(s < pv || t < s)
			xh := (t ^ pv) | e
			ph := mv | ~(xh | pv)
			mh := pv & xh
			if k == blocks - 1 {
				score += int((ph & top) != 0) - int((mh & top) != 0)
			}
			ps := (ph << 1) | pcarry
			ms := (mh << 1) | mcarry
			pcarry = ph >> 63
			mcarry = mh >> 63
			masks[pbase + k] = ms | ~(xv | ps)
			masks[vbase + k] = ps & xv
		}
	}
	return score
}
