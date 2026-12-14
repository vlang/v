import strings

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
