module shape

import text.ucd

// The normalizer decodes its tables once, so one shared instance keeps the
// suite cheap; every test only reads it.
fn nrm_test_normalizer() &Normalizer {
	return new_normalizer(*ucd.new_properties())
}

fn test_nfd_decomposes_precomposed() {
	n := nrm_test_normalizer()
	// U+00E9 LATIN SMALL LETTER E WITH ACUTE is E plus a combining acute.
	assert n.nfd([rune(0xE9)]) == [rune(0x65), rune(0x301)]
	// A character with no decomposition is its own NFD.
	assert n.nfd([rune(0x41), rune(0x42)]) == [rune(0x41), rune(0x42)]
}

fn test_nfd_hangul() {
	n := nrm_test_normalizer()
	// U+AC00 is L U+1100 plus V U+1161; U+AC01 adds T U+11A8.
	assert n.nfd([rune(0xAC00)]) == [rune(0x1100), rune(0x1161)]
	assert n.nfd([rune(0xAC01)]) == [rune(0x1100), rune(0x1161), rune(0x11A8)]
}

fn test_nfc_composes() {
	n := nrm_test_normalizer()
	assert n.nfc([rune(0x65), rune(0x301)]) == [rune(0xE9)]
	// U+00C0 is A plus a combining grave.
	assert n.nfc([rune(0x41), rune(0x300)]) == [rune(0xC0)]
	// Already composed text comes back unchanged.
	assert n.nfc([rune(0xE9)]) == [rune(0xE9)]
}

fn test_nfc_hangul() {
	n := nrm_test_normalizer()
	assert n.nfc([rune(0x1100), rune(0x1161)]) == [rune(0xAC00)]
	assert n.nfc([rune(0x1100), rune(0x1161), rune(0x11A8)]) == [rune(0xAC01)]
}

fn test_nfd_reorders_marks() {
	n := nrm_test_normalizer()
	// U+0302 has combining class 230 and U+0323 has 220, so the canonical
	// order puts the dot below first.
	assert n.nfd([rune(0x61), rune(0x302), rune(0x323)]) == [rune(0x61), rune(0x323), rune(0x302)]
	// Marks of equal class keep their written order.
	assert n.nfd([rune(0x61), rune(0x300), rune(0x301)]) == [rune(0x61), rune(0x300), rune(0x301)]
}

fn test_nfd_mapped_indices() {
	n := nrm_test_normalizer()
	out, map_ := n.nfd_mapped([rune(0xE9), rune(0x41)])
	assert out == [rune(0x65), rune(0x301), rune(0x41)]
	// Both halves of the decomposition name the input character they came from.
	assert map_ == [0, 0, 1]
}

fn test_nfd_mapped_keeps_index_with_reordered_mark() {
	n := nrm_test_normalizer()
	// E-acute followed by a dot below: the acute (230) is reordered behind the
	// dot (220), and each mark carries its own input index through the move.
	out, map_ := n.nfd_mapped([rune(0xE9), rune(0x323)])
	assert out == [rune(0x65), rune(0x323), rune(0x301)]
	assert map_ == [0, 1, 0]
}

fn test_nfd_mapped_ascii() {
	n := nrm_test_normalizer()
	out, map_ := n.nfd_mapped([rune(0x61), rune(0x62)])
	assert out == [rune(0x61), rune(0x62)]
	assert map_ == [0, 1]
}

fn test_marks_out_of_order() {
	n := nrm_test_normalizer()
	assert !n.marks_out_of_order([rune(0x61), rune(0x323), rune(0x302)])
	assert n.marks_out_of_order([rune(0x61), rune(0x302), rune(0x323)])
	// A leading run of marks is judged like any other.
	assert n.marks_out_of_order([rune(0x302), rune(0x323)])
	assert !n.marks_out_of_order([rune(0x323), rune(0x302)])
	// Equal classes are ordered, not out of order.
	assert !n.marks_out_of_order([rune(0x300), rune(0x301)])
}

fn test_quick_check() {
	n := nrm_test_normalizer()
	assert n.is_nfd_qc_yes(rune(0x41))
	assert !n.is_nfd_qc_yes(rune(0xE9))
	assert n.is_nfc_qc_yes(rune(0xE9))
	assert n.is_normalized_nfd([rune(0x41), rune(0x42)])
	assert !n.is_normalized_nfd([rune(0xE9)])
	assert n.is_normalized_nfc([rune(0xE9)])
}

fn test_try_compose() {
	n := nrm_test_normalizer()
	assert n.try_compose(rune(0x65), rune(0x301)) == rune(0xE9)
	assert n.try_compose(rune(0x41), rune(0x300)) == rune(0xC0)
	// Hangul composes arithmetically, before the table.
	assert n.try_compose(rune(0x1100), rune(0x1161)) == rune(0xAC00)
	assert n.try_compose(rune(0x41), rune(0x42)) == 0
}

fn test_parse_decompositions() {
	entries := parse_decompositions('00C0 0041 0300\n\n0041\n0042 0043\n')
	assert entries.len == 2
	assert entries[0].cp == u32(0xC0)
	assert entries[0].to == [u32(0x41), u32(0x300)]
	assert entries[1].cp == u32(0x42)
	assert entries[1].to == [u32(0x43)]
	assert parse_decompositions('').len == 0
}

fn test_parse_compositions() {
	entries := parse_compositions('0041 0300 00C0\n0041\n')
	assert entries.len == 1
	assert entries[0].starter == u32(0x41)
	assert entries[0].second == u32(0x300)
	assert entries[0].composite == u32(0xC0)
	assert parse_compositions('').len == 0
}

fn test_split_fields() {
	assert split_fields(' 0041  0300 ') == ['0041', '0300']
	assert split_fields('').len == 0
	assert split_fields('41').len == 1
}

fn test_in_ranges() {
	ranges := [
		ucd.CodeRange{ lo: 10, hi: 20, value: 1 },
		ucd.CodeRange{ lo: 30, hi: 40, value: 2 },
	]
	assert in_ranges(ranges, 10)
	assert in_ranges(ranges, 20)
	assert !in_ranges(ranges, 21)
	assert !in_ranges(ranges, 29)
	assert in_ranges(ranges, 30)
	assert in_ranges(ranges, 40)
	assert !in_ranges(ranges, 41)
	assert !in_ranges(ranges, 5)
	assert !in_ranges([]ucd.CodeRange{}, 10)
}

fn test_check_tables_of_real_data() {
	n := nrm_test_normalizer()
	// The generated tables are sorted, terminated and non-empty.
	assert n.check_tables() == ''
}

fn test_normalizing_max_expansion() {
	assert normalizing_max_expansion == 8
}
