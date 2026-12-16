import strings

// Independent scalar oracle with the ordinary row recurrence.
fn lev_reference(a string, b string) int {
	mut row := []int{len: a.len + 1, init: index}
	for j in 0 .. b.len {
		mut diag := row[0]
		row[0] = j + 1
		for i in 1 .. a.len + 1 {
			old := row[i]
			mut best := row[i - 1] + 1
			if old + 1 < best { best = old + 1 }
			d := diag + int(a[i - 1] != b[j])
			if d < best { best = d }
			row[i] = best
			diag = old
		}
	}
	return row[a.len]
}

fn lev_check(a string, b string) {
	expected := lev_reference(a, b)
	assert strings.levenshtein_distance(a, b) == expected
	assert strings.levenshtein_distance(b, a) == expected
}

fn test_levenshtein_adaptive_exhaustive() {
	mut inputs := ['']
	for n in 1 .. 6 {
		for value in 0 .. (1 << n) {
			mut bytes := []u8{len: n}
			for i in 0 .. n { bytes[i] = u8((value >> i) & 1) }
			inputs << bytes.bytestr()
		}
	}
	for a in inputs {
		for b in inputs { lev_check(a, b) }
	}
}

struct LevRng {
mut:
	state u64
}

@[ignore_overflow]
fn lev_bytes(n int, alphabet int, mut rng LevRng) string {
	mut bytes := []u8{len: n}
	for i in 0 .. n {
		rng.state ^= rng.state << 13
		rng.state ^= rng.state >> 7
		rng.state ^= rng.state << 17
		bytes[i] = u8(rng.state % u64(alphabet))
	}
	return bytes.bytestr()
}

fn test_levenshtein_adaptive_boundaries() {
	mut rng := LevRng{ state: 0x345678abcd }
	for m in [0, 1, 7, 8, 9, 31, 32, 63, 64, 65, 66, 95, 96, 97, 127, 128, 129, 191, 192, 193,
		255, 256, 257, 511, 512, 513] {
		for n in [0, 1, 8, 9, 63, 64, 65, 127, 128, 129, 257, 513] {
			for alphabet in [2, 26, 256] {
				lev_check(lev_bytes(m, alphabet, mut rng), lev_bytes(n, alphabet, mut rng))
			}
		}
	}
}

fn test_levenshtein_adaptive_wavefront_and_bytes() {
	mut rng := LevRng{ state: 0x3485abcd }
	for n in [96, 128, 129, 256, 1024] {
		a := lev_bytes(n, 256, mut rng)
		for edits in 0 .. 13 {
			mut b := a.bytes()
			for i in 0 .. edits {
				b[i * (n - 1) / 12] ^= u8(1)
			}
			lev_check(a, b.bytestr())
			if n > 0 {
				lev_check(a, b[1..].bytestr())
				b << u8(123)
				lev_check(a, b.bytestr())
			}
		}
	}
	lev_check('cafe\u0301', 'cafe')
	lev_check([u8(0), 255, 128, 1].bytestr(), [u8(0), 128, 255, 1].bytestr())
}

fn test_levenshtein_intermediate_edits() {
	mut rng := LevRng{ state: 0x45981f4d }
	for n in [128, 256, 1024, 4096] {
		a := lev_bytes(n, 256, mut rng)
		for edits in [9, 16, 32, 64, 96, 128] {
			if edits > n { continue }
			mut b := a.bytes()
			for i in 0 .. edits {
				b[i * (n - 1) / (edits - 1)] ^= u8(1)
			}
			lev_check(a, b.bytestr())
			lev_check(a, b[1..].bytestr())
		}
	}
}

fn test_levenshtein_wide_affix_boundaries() {
	mut rng := LevRng{ state: 0xf1e72 }
	for n in [0, 1, 7, 8, 15, 16, 17, 31, 32, 33, 63, 64, 65, 127, 128, 129] {
		prefix := lev_bytes(n, 256, mut rng)
		suffix := lev_bytes(n + 1, 256, mut rng)
		lev_check(prefix + 'a' + suffix, prefix + 'b' + suffix)
		lev_check(prefix + 'ab' + suffix, prefix + 'x' + suffix)
		lev_check(prefix + 'a' + suffix, prefix + 'ab' + suffix)
	}
}

fn test_levenshtein_mask_table_boundary() {
	for alphabet in [31, 32] {
		mut a := []u8{len: 1025}
		mut b := []u8{len: 1031}
		for i in 0 .. a.len {
			a[i] = u8(i % alphabet)
		}
		for i in 0 .. b.len {
			b[i] = u8((i * 7 + 1) % alphabet)
		}
		lev_check(a.bytestr(), b.bytestr())
	}
}

fn check_pairs(words []string) {
	before := words.clone()
	got := strings.levenshtein_pairs(words) or { panic(err) }
	mut expected := []int{}
	for i, a in words {
		for j in i + 1 .. words.len {
			expected << strings.levenshtein_distance(a, words[j])
		}
	}
	assert got == expected
	assert words == before
}

fn test_levenshtein_pairs_order_and_bytes() {
	check_pairs([])
	check_pairs(['a'])
	check_pairs(['kitten', '', 'sitting', 'kitten', 'a\x00b', 'a\x00c', 'é', 'e', '🙂',
		'x'.repeat(67)])
	all := []u8{len: 256, init: u8(index)}.bytestr()
	check_pairs([all, all.reverse(), all[1..], '', all[..64], all[64..], all.repeat(5)])
}

fn test_levenshtein_pairs_batches_and_carries() {
	mut words := []string{}
	for n in [65, 1, 63, 127, 128, 129, 64, 7, 8, 9, 17, 18, 255, 256, 257, 1023, 1024, 1025, 1026,
		130, 66, 67, 75, 90, 99, 100, 103, 111, 2, 3, 4, 5, 6] {
		words << []u8{len: n, init: u8((index * 17 + n) % 7)}.bytestr()
	}
	check_pairs(words)
	check_pairs(words.reverse())
}

fn test_levenshtein_pairs_count_overflow() {
	limit := if max_int == max_i32 { 32768 } else { 65536 }
	words := []string{len: limit + 1}
	if _ := strings.levenshtein_pairs(words) {
		assert false
	}
}

fn test_levenshtein_pairs_partial_batches() {
	mut words := []string{}
	for n in 2 .. 69 {
		words << []u8{len: n, init: u8((index + n) % 3)}.bytestr()
	}
	words << ['a'.repeat(130), 'a'.repeat(4), 'b'.repeat(8), '', '', words[32], words[65]]
	check_pairs(words)
}
