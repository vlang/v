module strings

import simd

@[inline]
fn min(a int, b int, c int) int {
	mut m := a
	if b < m {
		m = b
	}
	if c < m {
		m = c
	}
	return m
}

@[inline]
fn max2(a int, b int) int {
	if a < b {
		return b
	}
	return a
}

@[inline]
fn min2(a int, b int) int {
	if a < b {
		return a
	}
	return b
}

@[inline]
fn abs2(a int, b int) int {
	if a < b {
		return b - a
	}
	return a - b
}

// levenshtein_distance returns the byte-wise edit distance between `a` and `b`.
@[direct_array_access]
pub fn levenshtein_distance(a string, b string) int {
	// The fast paths need exact u64 operations and a working vmemcmp.
	$if native || tinyc || clang || gcc || msvc || mingw || cplusplus {
		return levenshtein_adaptive(a, b)
	} $else {
		return levenshtein_dp(a, b)
	}
}

// Keep the scalar implementation for the evaluator and other backends.
@[direct_array_access]
fn levenshtein_dp(a string, b string) int {
	if a.len == 0 {
		return b.len
	}
	if b.len == 0 {
		return a.len
	}
	if a == b {
		return 0
	}
	columns := if a.len <= b.len { a } else { b }
	rows := if a.len <= b.len { b } else { a }
	mut row := []int{len: columns.len + 1, init: index}
	for i := 1; i < rows.len + 1; i++ {
		mut prev := i
		for j := 1; j < columns.len + 1; j++ {
			mut current := row[j - 1] // match
			if rows[i - 1] != columns[j - 1] {
				// insertion, substitution, deletion
				current = min(row[j - 1] + 1, prev + 1, row[j] + 1)
			}
			row[j - 1] = prev
			prev = current
		}
		row[columns.len] = prev
	}
	return row[columns.len]
}

// levenshtein_distance_percentage calculates string similarity as a percentage (higher is closer).
// Two empty strings are identical and return 100 percent.
pub fn levenshtein_distance_percentage(a string, b string) f32 {
	d := levenshtein_distance(a, b)
	l := if a.len >= b.len { a.len } else { b.len }
	if l == 0 {
		return 100.0
	}
	return (1.00 - f32(d) / f32(l)) * 100.00
}

// dice_coefficient implements the Sørensen–Dice coefficient.
// It finds the similarity between two strings, and returns a coefficient
// between 0.0 (not similar) and 1.0 (exact match).
pub fn dice_coefficient(s1 string, s2 string) f32 {
	if s1.len == 0 || s2.len == 0 {
		return 0.0
	}
	if s1 == s2 {
		return 1.0
	}
	if s1.len < 2 || s2.len < 2 {
		return 0.0
	}
	a := if s1.len <= s2.len { s1 } else { s2 }
	b := if s1.len <= s2.len { s2 } else { s1 }
	mut first_bigrams := map[u16]int{}
	for i in 0 .. a.len - 1 {
		bigram := (u16(a[i]) << 8) | u16(a[i + 1])
		first_bigrams[bigram]++
	}
	mut intersection_size := 0
	for i in 0 .. b.len - 1 {
		bigram := (u16(b[i]) << 8) | u16(b[i + 1])
		count := first_bigrams[bigram]
		if count > 0 {
			first_bigrams[bigram] = count - 1
			intersection_size++
		}
	}
	return (2.0 * f32(intersection_size)) / (f32(a.len) + f32(b.len) - 2)
}

// hamming_distance uses the Hamming Distance algorithm to calculate
// the distance between two strings `a` and `b` (lower is closer).
@[direct_array_access]
pub fn hamming_distance(a string, b string) int {
	if a.len == 0 && b.len == 0 {
		return 0
	}
	mut match_len := min2(a.len, b.len)
	mut diff_count := abs2(a.len, b.len)
	mut i := 0
	$if prod && !tinyc && !msvc && !native {
		// SIMD fast path: xor 16 bytes at a time, map each differing byte to 1
		// with minimum(x, 1) and accumulate the lanes. The unoptimized C output
		// and the scalar backends are faster with the plain loop below.
		ab := unsafe { a.str.vbytes(a.len) }
		bb := unsafe { b.str.vbytes(b.len) }
		one := simd.splat_u8x16(1)
		mut acc := simd.splat_u8x16(0)
		mut blocks := 0
		for ; i + 16 <= match_len; i += 16 {
			d := simd.load_u8x16_at(ab, i).xor(simd.load_u8x16_at(bb, i))
			acc = acc + d.minimum(one)
			blocks++
			// A lane counts at most one per block, so 15 blocks leave every
			// lane <= 15 and their u8 sum <= 240. Reduce before it can wrap.
			if blocks == 15 {
				diff_count += int(acc.sum())
				acc = simd.splat_u8x16(0)
				blocks = 0
			}
		}
		diff_count += int(acc.sum())
	}
	for ; i < match_len; i++ {
		if a[i] != b[i] {
			diff_count++
		}
	}
	return diff_count
}

// hamming_similarity uses the Hamming Distance algorithm to calculate the distance between two strings `a` and `b`.
// It returns a coefficient between 0.0 (not similar) and 1.0 (exact match).
pub fn hamming_similarity(a string, b string) f32 {
	l := max2(a.len, b.len)
	if l == 0 {
		// Both are empty strings, should return 1.0
		return 1.0
	}
	d := hamming_distance(a, b)
	return 1.00 - f32(d) / f32(l)
}

// jaro_similarity uses the Jaro Distance algorithm to calculate
// the distance between two strings `a` and `b`.
// It returns a coefficient between 0.0 (not similar) and 1.0 (exact match).
@[direct_array_access]
pub fn jaro_similarity(a string, b string) f64 {
	a_len := a.len
	b_len := b.len
	if a_len == 0 && b_len == 0 {
		// Both are empty strings, should return 1.0
		return 1.0
	}
	if a_len == 0 || b_len == 0 {
		return 0
	}

	// Maximum distance upto which matching is allowed
	match_distance := max2(max2(a_len, b_len) / 2 - 1, 0)

	mut a_matches := []bool{len: a_len}
	mut b_matches := []bool{len: b_len}
	mut matches := 0
	mut transpositions := 0.0

	// Traverse through the first string
	for i in 0 .. a_len {
		start := max2(0, i - match_distance)
		end := min2(b_len, i + match_distance + 1)
		for k in start .. end {
			// If there is a match
			if b_matches[k] {
				continue
			}
			if a[i] != b[k] {
				continue
			}
			a_matches[i] = true
			b_matches[k] = true
			matches++
			break
		}
	}
	// If there is no match
	if matches == 0 {
		return 0
	}
	mut k := 0
	// Count number of occurrences where two characters match but
	// there is a third matched character in between the indices
	for i in 0 .. a_len {
		if !a_matches[i] {
			continue
		}
		// Find the next matched character in second string
		for !b_matches[k] {
			k++
		}
		if a[i] != b[k] {
			transpositions++
		}
		k++
	}
	transpositions /= 2
	return (matches / f64(a_len) + matches / f64(b_len) + (matches - transpositions) / matches) / 3
}

// jaro_winkler_similarity uses the Jaro Winkler Distance algorithm to calculate
// the distance between two strings `a` and `b`.
// It returns a coefficient between 0.0 (not similar) and 1.0 (exact match).
// The scaling factor(`p=0.1`) in Jaro-Winkler gives higher weight to prefix
// similarities, making it especially effective for cases where slight misspellings
// or prefixes are common.
@[direct_array_access]
pub fn jaro_winkler_similarity(a string, b string) f64 {
	// Length of the common prefix, up to 4 characters
	lmax := min2(4, min2(a.len, b.len))
	mut l := 0
	for l < lmax && a[l] == b[l] {
		l++
	}
	js := jaro_similarity(a, b)
	// select a multiplier (Winkler suggested p=0.1) for the relative importance of the prefix for the word similarity
	p := 0.1
	ws := js + f64(l) * p * (1 - js)
	return ws
}
