module strings

import math.bits

// levenshtein_pairs returns the byte edit distances between all pairs in words.
// The order is (0,1), (0,2), ..., (1,2), ..., with no diagonal or repeated pairs.
// The limit of 65536 words keeps the pair count below 2^31.
// With 32-bit allocation sizes the limit is 32768 words.
pub fn levenshtein_pairs(words []string) ![]int {
	if words.len > 65536 {
		return error('too many words for a pairwise distance array')
	}
	if max_int == max_i32 {
		// The allocation itself also has to fit in the address space.
		if words.len > 32768 {
			return error('pairwise distance array too large for 32-bit targets')
		}
	}
	if words.len < 2 {
		return []int{}
	}
	$if !native && (tinyc || clang || gcc || msvc || mingw || cplusplus) {
		mut result := []int{len: int(i64(words.len) * (words.len - 1) / 2)}
		lev_pairs_batch(words, mut result)
		return result
	} $else {
		mut result := []int{cap: int(i64(words.len) * (words.len - 1) / 2)}
		for i in 0 .. words.len {
			for j in i + 1 .. words.len {
				result << levenshtein_distance(words[i], words[j])
			}
		}
		return result
	}
}

@[inline]
fn lev_pair_index(n int, a int, b int) int {
	i := min2(a, b)
	j := max2(a, b)
	return int(i64(i) * (2 * n - i - 1) / 2) + (j - i - 1)
}

struct LevPattern {
	index  int
	blocks int
}

@[manualfree]
fn lev_pairs_batch(words []string, mut result []int) {
	mut patterns := []LevPattern{cap: words.len}
	mut runs := []int{cap: words.len}
	defer {
		// Only the result escapes this function. Both index arrays are local.
		unsafe {
			patterns.free()
			runs.free()
		}
	}
	for i, word in words {
		mut same := true
		for c in word {
			if c != word[0] {
				same = false
				break
			}
		}
		if same {
			runs << i
		} else {
			patterns << LevPattern{i, (word.len - 1) / 64 + 1}
		}
	}
	// For a run of one byte, every occurrence can match in order, up to
	// the length of the run. All remaining positions cost one edit each.
	if runs.len > 0 {
		for j, text in words {
			mut count := [256]int{}
			for c in text {
				count[c]++
			}
			for i in runs {
				if i == j {
					continue
				}
				run := words[i]
				matches := if run.len == 0 { 0 } else { min2(run.len, count[run[0]]) }
				result[lev_pair_index(words.len, i, j)] = max2(run.len, text.len) - matches
			}
		}
	}
	// Shorter patterns need fewer blocks. Keep their original indices for the result.
	patterns.sort(a.blocks < b.blocks)
	mut start := 0
	for start + 1 < patterns.len {
		min_blocks := patterns[start].blocks
		if min_blocks == 1 {
			mut stop := start
			mut masks := [][32]u64{len: 256}
			defer {
				// No references to these masks survive the current batch.
				unsafe { masks.free() }
			}
			mut last := [32]u64{}
			for stop < patterns.len && stop - start < 32 && patterns[stop].blocks == 1 {
				s := words[patterns[stop].index]
				last[stop - start] = ~u64(0) >> u32(64 - s.len)
				for k, c in s {
					masks[c][stop - start] |= u64(1) << u32(k)
				}
				stop++
			}
			for j in start + 1 .. patterns.len {
				t := patterns[j].index
				d := lev_pair_short(words[t], masks, last)
				for i in start .. min2(j, stop) {
					result[lev_pair_index(words.len, patterns[i].index, t)] = d[i - start]
				}
			}
			start = stop
			continue
		}
		// Bound temporary storage even when all the strings are long.
		if min_blocks > 16 {
			for i in start .. patterns.len {
				for j in i + 1 .. patterns.len {
					a := patterns[i].index
					b := patterns[j].index
					result[lev_pair_index(words.len, a, b)] = levenshtein_distance(words[a], words[b])
				}
			}
			break
		}
		// Group similar sizes to limit unused blocks in each lane.
		mut stop := start + 1
		for stop < patterns.len && stop - start < 8 && patterns[stop].blocks <= min2(16, min_blocks * 3) {
			stop++
		}
		blocks := patterns[stop - 1].blocks
		// Adjacent lanes hold independent patterns so the compiler can
		// vectorize them. Each mask table serves every subsequent text.
		mut ids := [256]int{}
		mut alphabet := 1
		for i in start .. stop {
			for c in words[patterns[i].index] {
				if ids[c] == 0 {
					ids[c] = alphabet
					alphabet++
				}
			}
		}
		mut masks := [][8]u64{len: alphabet * blocks}
		defer {
			// No references to these masks survive the current batch.
			unsafe { masks.free() }
		}
		mut last := [16][8]u64{}
		for i in start .. stop {
			for k in 0 .. patterns[i].blocks - 1 { last[k][i - start] = ~u64(0) }
			last[patterns[i].blocks - 1][i - start] = ~u64(0) >> u32(64 * patterns[i].blocks - words[patterns[i].index].len)
			for k, c in words[patterns[i].index] {
				masks[ids[c] * blocks + (k >> 6)][i - start] |= u64(1) << u32(k & 63)
			}
		}
		for j in start + 1 .. patterns.len {
			t := patterns[j].index
			active := patterns[min2(j, stop) - 1].blocks
			d := lev_pair_lanes(words[t], ids, masks, blocks, active, last)
			for i in start .. min2(j, stop) {
				a := patterns[i].index
				result[lev_pair_index(words.len, a, t)] = d[i - start]
			}
		}
		start = stop
	}
}

// Advance a 64-byte block. The positive horizontal mask is inverted so
// the first row gets a positive difference from an incoming zero bit.
@[ignore_overflow; inline]
fn lev_pair_step(p u64, m u64, e u64, plus u64, minus u64) (u64, u64, u64, u64) {
	x := e | m
	eq := e | minus
	h := (((eq & p) + p) ^ p) | eq
	ph := (h | p) & ~m
	mh := p & h
	s := (ph << 1) | plus
	next_p := (mh << 1) | minus | (s & ~x)
	next_m := ~s & x
	return next_p, next_m, ph >> 63, mh >> 63
}

// Myers' vertical differences start at +1. Past the last pattern byte,
// zero equality bits act like a suffix of symbols absent from the text.
@[direct_array_access; ignore_overflow; noinline]
fn lev_pair_lanes(text string, ids [256]int, masks [][8]u64, stride int, blocks int, last [16][8]u64) [8]int {
	mut pos := [16][8]u64{init: [8]u64{init: ~u64(0)}}
	mut neg := [16][8]u64{}
	// Advance three columns together, reusing the block while it is in registers.
	// Each column carries its own horizontal differences to the next block.
	mut col := 0
	for ; col <= text.len - 3; col += 3 {
		mut plus := [3][8]u64{}
		mut minus := [3][8]u64{}
		mut rows := [3]int{}
		for step in 0 .. 3 { rows[step] = ids[text[col + step]] * stride }
		for k in 0 .. blocks {
			for lane in 0 .. 8 {
				mut p := pos[k][lane]
				mut m := neg[k][lane]
				for step in 0 .. 3 {
					e := masks[rows[step] + k][lane]
					p, m, plus[step][lane], minus[step][lane] = lev_pair_step(p, m, e, plus[step][lane], minus[step][lane])
				}
				pos[k][lane] = p
				neg[k][lane] = m
			}
		}
	}
	for j in col .. text.len {
		c := text[j]
		mut plus := [8]u64{}
		mut minus := [8]u64{}
		for k in 0 .. blocks {
			row := ids[c] * stride + k
			for lane in 0 .. 8 {
				p := pos[k][lane]
				m := neg[k][lane]
				e := masks[row][lane]
				pos[k][lane], neg[k][lane], plus[lane], minus[lane] = lev_pair_step(p, m, e, plus[lane], minus[lane])
			}
		}
	}
	// The top cell costs text.len. Sum the vertical differences down to
	// each actual pattern length, excluding padding from shorter lanes.
	mut out := [8]int{}
	for k in 0 .. blocks {
		for lane in 0 .. 8 {
			mask := last[k][lane]
			out[lane] += bits.ones_count_64(pos[k][lane] & mask) - bits.ones_count_64(neg[k][lane] & mask)
		}
	}
	for lane in 0 .. 8 {
		out[lane] += text.len
	}
	return out
}

@[direct_array_access; ignore_overflow; noinline]
fn lev_pair_short(text string, masks [][32]u64, last [32]u64) [32]int {

	// A single block needs no carry between rows.
	mut p := [32]u64{init: ~u64(0)}
	mut m := [32]u64{}
	for c in text {
		for i in 0 .. 32 {
			e := masks[c][i]
			x := e | m[i]
			h := (((e & p[i]) + p[i]) ^ p[i]) | e
			s := ((h | p[i]) & ~m[i]) << 1
			p[i] = ((p[i] & h) << 1) | (s & ~x)
			m[i] = ~s & x
		}
	}
	mut dist := [32]int{}
	for i in 0 .. 32 {
		dist[i] = text.len + (bits.ones_count_64(p[i] & last[i]) - bits.ones_count_64(m[i] & last[i]))
	}
	return dist
}
