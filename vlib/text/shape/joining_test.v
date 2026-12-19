module shape

import text.ucd

// joining_test pins Arabic joining on the presentation-form tables: the
// chosen form for a letter is derived from UAX#53, and the form codepoint
// it maps to is read from the generated table.

const join_beh = 0x628
const join_seen = 0x633
const join_lam = 0x644
const join_alef = 0x627
const join_meem = 0x645
const join_fatha = 0x64E
const join_vs16 = 0xFE0F

fn join_props() &ucd.Properties {
	return ucd.new_properties()
}

fn join_types(p &ucd.Properties, cps []rune) []ucd.JoiningType {
	mut types := []ucd.JoiningType{len: cps.len}
	for i, cp in cps {
		types[i] = p.joining_type_of(cp)
	}
	return types
}

fn test_form_for() {
	assert form_for(true, true) == .medial
	assert form_for(true, false) == .final
	assert form_for(false, true) == .initial
	assert form_for(false, false) == .isolated
}

fn test_is_ascii_joining() {
	assert is_ascii_joining('abc\t'.runes())
	assert !is_ascii_joining([rune(0x01)])
	assert !is_ascii_joining([rune(0x7F)])
	assert !is_ascii_joining([rune(join_alef)])
}

fn test_shape_arabic_ascii_fast_path() {
	s := new_shaper()
	run := s.shape_arabic(join_props(), [rune(0x61), rune(0x31), rune(0x20)])
	assert run.glyphs.len == 3
	assert run.glyphs[0].cps == [rune(0x61)]
	assert run.glyphs[0].script == 'Latn'
	assert run.glyphs[0].form == .isolated
	assert run.glyphs[0].start == 0 && run.glyphs[0].end == 1
	// Digits and spaces are Common, not Latin.
	assert run.glyphs[1].script == 'Zyyy'
	assert run.glyphs[2].script == 'Zyyy'
}

fn test_shape_arabic_empty() {
	s := new_shaper()
	run := s.shape_arabic(join_props(), []rune{})
	assert run.glyphs.len == 0
}

fn test_shape_arabic_two_letters() {
	s := new_shaper()
	// Beh Beh: the first is initial (form 2, U+FE91), the second final
	// (form 1, U+FE90).
	run := s.shape_arabic(join_props(), [rune(join_beh), rune(join_beh)])
	assert run.glyphs.len == 2
	assert run.glyphs[0].form == .initial
	assert run.glyphs[0].cps == [rune(0xFE91)]
	assert run.glyphs[1].form == .final
	assert run.glyphs[1].cps == [rune(0xFE90)]
}

fn test_shape_arabic_word_with_lam_alef() {
	s := new_shaper()
	// Seen Lam Alef Meem: seen is initial, lam-alef fuses final, and the
	// meem after the alef is isolated because alef does not join forward.
	run := s.shape_arabic(join_props(), [rune(join_seen), rune(join_lam), rune(join_alef),
		rune(join_meem)])
	assert run.glyphs.len == 3
	assert run.glyphs[0].form == .initial
	assert run.glyphs[0].cps == [rune(0xFEB3)]
	assert run.glyphs[1].cps == [rune(0xFEFC)]
	assert run.glyphs[1].base == [rune(join_lam), rune(join_alef)]
	assert run.glyphs[1].start == 1 && run.glyphs[1].end == 3
	assert run.glyphs[2].form == .isolated
	assert run.glyphs[2].cps == [rune(0xFEE1)]
}

fn test_shape_arabic_lam_without_alef() {
	s := new_shaper()
	run := s.shape_arabic(join_props(), [rune(join_lam), rune(join_beh)])
	assert run.glyphs.len == 2
	assert run.glyphs[0].form == .initial
	assert run.glyphs[0].cps == [rune(0xFEDF)]
	assert run.glyphs[1].form == .final
}

fn test_shape_arabic_non_joiner_breaks_join() {
	s := new_shaper()
	run := s.shape_arabic(join_props(), [rune(join_beh), zero_width_non_joiner, rune(join_beh)])
	// The control is dropped from the run entirely.
	assert run.glyphs.len == 2
	assert run.glyphs[0].form == .isolated
	assert run.glyphs[1].form == .isolated
	assert run.glyphs[0].cps == [rune(0xFE8F)]
	assert run.glyphs[1].cps == [rune(0xFE8F)]
}

fn test_shape_arabic_mark_attaches() {
	s := new_shaper()
	run := s.shape_arabic(join_props(), [rune(join_beh), rune(join_fatha)])
	assert run.glyphs.len == 2
	assert run.glyphs[0].form == .isolated
	assert run.glyphs[1].is_mark
	assert run.glyphs[1].cps == [rune(join_fatha)]
	assert run.glyphs[1].start == 1 && run.glyphs[1].end == 2
	// The mark takes the base letter's script rather than Inherited.
	assert run.glyphs[1].script == 'Arab'
}

fn test_shape_arabic_variation_selector_is_collected() {
	s := new_shaper()
	// Heart plus VS16: the selector is not a glyph, it is handed to the
	// character in front of it.
	run := s.shape_arabic(join_props(), [rune(0x2764), rune(join_vs16)])
	assert run.glyphs.len == 1
	assert run.glyphs[0].cps == [rune(0x2764)]
	assert run.glyphs[0].selectors == [rune(join_vs16)]
}

fn test_shape_arabic_leading_variation_selector_dropped() {
	s := new_shaper()
	run := s.shape_arabic(join_props(), [rune(join_vs16), rune(join_beh)])
	assert run.glyphs.len == 1
	assert run.glyphs[0].cps == [rune(0xFE8F)]
	assert run.glyphs[0].selectors.len == 0
}

fn test_compute_joins_plain_pair() {
	p := join_props()
	cps := [rune(join_beh), rune(join_beh)]
	types := join_types(p, cps)
	mut jp := []bool{len: 2}
	mut jn := []bool{len: 2}
	compute_joins(cps, mut jp, mut jn, types)
	assert jp == [false, true]
	assert jn == [true, false]
}

fn test_compute_joins_non_joiner_blocks() {
	p := join_props()
	cps := [rune(join_beh), zero_width_non_joiner, rune(join_beh)]
	types := join_types(p, cps)
	mut jp := []bool{len: 3}
	mut jn := []bool{len: 3}
	compute_joins(cps, mut jp, mut jn, types)
	assert !jp[2]
	assert !jn[0]
}

fn test_compute_joins_joiner_forces() {
	p := join_props()
	cps := [rune(join_beh), zero_width_joiner, rune(join_beh)]
	types := join_types(p, cps)
	mut jp := []bool{len: 3}
	mut jn := []bool{len: 3}
	compute_joins(cps, mut jp, mut jn, types)
	assert jn[0]
	assert jp[2]
	// The joiner itself is connected on both sides.
	assert jp[1]
	assert jn[1]
}

fn test_compute_joins_mark_is_transparent() {
	p := join_props()
	// Beh Fatha Beh: the mark does not hide the beh behind it.
	cps := [rune(join_beh), rune(join_fatha), rune(join_beh)]
	types := join_types(p, cps)
	mut jp := []bool{len: 3}
	mut jn := []bool{len: 3}
	compute_joins(cps, mut jp, mut jn, types)
	assert jn[0]
	assert jp[2]
	assert !jp[1]
	assert !jn[1]
}

fn test_next_letter_skips_transparent() {
	p := join_props()
	cps := [rune(join_beh), rune(join_fatha), rune(join_beh)]
	types := join_types(p, cps)
	assert next_letter(cps, 0, types) == 2
	assert next_letter(cps, 2, types) == -1
}

fn test_connect_controls_override() {
	p := join_props()
	// A non-joiner between two facing letters prevents the join.
	cps := [rune(join_beh), zero_width_non_joiner, rune(join_beh)]
	types := join_types(p, cps)
	mut jp := []bool{len: 3}
	mut jn := []bool{len: 3}
	connect(cps, 0, 2, mut jp, mut jn, types)
	assert !jn[0]
	assert !jp[2]
	// A joiner forces it even between letters that would not connect.
	cps2 := [rune(join_alef), zero_width_joiner, rune(join_alef)]
	types2 := join_types(p, cps2)
	mut jp2 := []bool{len: 3}
	mut jn2 := []bool{len: 3}
	connect(cps2, 0, 2, mut jp2, mut jn2, types2)
	assert jn2[0]
	assert jp2[2]
}

fn test_find_form() {
	s := new_shaper()
	assert s.find_form(rune(join_beh), u16(.isolated)) == u32(0xFE8F)
	assert s.find_form(rune(join_beh), u16(.final)) == u32(0xFE90)
	assert s.find_form(rune(join_beh), u16(.initial)) == u32(0xFE91)
	assert s.find_form(rune(join_beh), u16(.medial)) == u32(0xFE92)
	// A codepoint or a form with no entry answers zero.
	assert s.find_form(rune(0x41), u16(.isolated)) == 0
	assert s.find_form(rune(join_beh), 99) == 0
}

fn test_find_ligature() {
	s := new_shaper()
	assert s.find_ligature(u32(join_lam), u32(join_alef), u16(.isolated)) == u32(0xFEFB)
	assert s.find_ligature(u32(join_lam), u32(join_alef), u16(.final)) == u32(0xFEFC)
	assert s.find_ligature(u32(join_lam), u32(join_beh), u16(.isolated)) == 0
}

fn test_new_shaper_tables() {
	s := new_shaper()
	assert s.forms.len > 0
	assert s.ligatures.len > 0
}

fn test_parse_form_entries() {
	entries := parse_form_entries('0628 0 FE8F\n\n0628 2 FE91\nbad\n')
	assert entries.len == 2
	assert entries[0].cp == u32(join_beh)
	assert entries[0].form == u16(0)
	assert entries[0].glyph == u32(0xFE8F)
	assert entries[1].form == u16(2)
}

fn test_parse_ligature_entries() {
	entries := parse_ligature_entries('0644 0627 0 FEFB\n0644 0627\n')
	assert entries.len == 1
	assert entries[0].first == u32(join_lam)
	assert entries[0].second == u32(join_alef)
	assert entries[0].form == u16(0)
	assert entries[0].glyph == u32(0xFEFB)
}

fn test_split_on_spaces() {
	assert split_on_spaces(' a  b ') == ['a', 'b']
	assert split_on_spaces('').len == 0
}

fn test_joining_constants() {
	assert zero_width_non_joiner == rune(0x200C)
	assert zero_width_joiner == rune(0x200D)
}
