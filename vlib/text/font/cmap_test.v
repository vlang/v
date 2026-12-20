module font

import os

// Cmap is tested from both sides: the bundled fonts prove the real tables
// parse and map, and hand-built subtables of each readable format prove the
// format-specific readers (including the ones no bundled font carries).

const cmap_test_font_dir = @VMODROOT + '/examples/assets/fonts'

fn cmap_test_load(name string) []u8 {
	path := '${cmap_test_font_dir}/${name}'
	assert os.is_file(path), 'missing bundled font ${path}'
	return os.read_bytes(path) or { panic(err) }
}

fn cmap_test_of(name string) ![]Cmap {
	data := cmap_test_load(name)
	sfnt := parse_sfnt(data)!
	return parse_cmap(sfnt.table_data(tag_cmap))
}

// CmapTestEntry is one subtable record of a hand-built cmap table.
struct CmapTestEntry {
	platform u16
	encoding u16
	sub      []u8
}

fn cmap_test_put_u16(mut out []u8, v u16) {
	out << u8(v >> 8)
	out << u8(v & 0xff)
}

fn cmap_test_put_u24(mut out []u8, v u32) {
	out << u8((v >> 16) & 0xff)
	out << u8((v >> 8) & 0xff)
	out << u8(v & 0xff)
}

fn cmap_test_put_u32(mut out []u8, v u32) {
	out << u8((v >> 24) & 0xff)
	out << u8((v >> 16) & 0xff)
	out << u8((v >> 8) & 0xff)
	out << u8(v & 0xff)
}

// cmap_test_table lays out the cmap header, its records and the subtables,
// computing each record's offset from the start of the table the way the
// format expects.
fn cmap_test_table(entries []CmapTestEntry) []u8 {
	mut off := 4 + entries.len * 8
	mut size := off
	for e in entries {
		size += e.sub.len
	}
	mut out := []u8{cap: size}
	cmap_test_put_u16(mut out, 0)
	cmap_test_put_u16(mut out, u16(entries.len))
	for e in entries {
		cmap_test_put_u16(mut out, e.platform)
		cmap_test_put_u16(mut out, e.encoding)
		cmap_test_put_u32(mut out, u32(off))
		off += e.sub.len
	}
	for e in entries {
		out << e.sub
	}
	return out
}

// cmap_test_format4 has three segments: 0x41..0x42 through glyphIdArray
// (idRangeOffset path), 0x50..0x51 through idDelta, and the 0xFFFF terminator.
fn cmap_test_format4() []u8 {
	seg_count := 3
	length := 14 + seg_count * 8 + 2 + 2 * 2
	mut s := []u8{cap: length}
	cmap_test_put_u16(mut s, 4)
	cmap_test_put_u16(mut s, u16(length))
	cmap_test_put_u16(mut s, 0) // language
	cmap_test_put_u16(mut s, u16(seg_count * 2))
	cmap_test_put_u16(mut s, 4) // searchRange, not read back
	cmap_test_put_u16(mut s, 1) // entrySelector
	cmap_test_put_u16(mut s, 0) // rangeShift
	for end in [u16(0x42), u16(0x51), u16(0xffff)]! {
		cmap_test_put_u16(mut s, end)
	}
	cmap_test_put_u16(mut s, 0) // reservedPad
	for start in [u16(0x41), u16(0x50), u16(0xffff)]! {
		cmap_test_put_u16(mut s, start)
	}
	cmap_test_put_u16(mut s, 0) // idDelta: identity for the glyphIdArray segment
	cmap_test_put_u16(mut s, u16(0xffc0)) // idDelta: -0x40, 0x50 maps to 0x10
	cmap_test_put_u16(mut s, 1) // idDelta: terminator maps to 0
	cmap_test_put_u16(mut s, 6) // idRangeOffset: 2 * segCount, the glyphIdArray start
	cmap_test_put_u16(mut s, 0)
	cmap_test_put_u16(mut s, 0)
	cmap_test_put_u16(mut s, 5) // glyph for 0x41
	cmap_test_put_u16(mut s, 6) // glyph for 0x42
	return s
}

fn cmap_test_format6() []u8 {
	length := 10 + 2 * 3
	mut s := []u8{cap: length}
	cmap_test_put_u16(mut s, 6)
	cmap_test_put_u16(mut s, u16(length))
	cmap_test_put_u16(mut s, 0) // language
	cmap_test_put_u16(mut s, 65) // firstCode
	cmap_test_put_u16(mut s, 3) // entryCount
	for gid in [u16(7), u16(8), u16(9)]! {
		cmap_test_put_u16(mut s, gid)
	}
	return s
}

fn cmap_test_format12() []u8 {
	length := 16 + 2 * 12
	mut s := []u8{cap: length}
	cmap_test_put_u16(mut s, 12)
	cmap_test_put_u16(mut s, 0) // reserved
	cmap_test_put_u32(mut s, u32(length))
	cmap_test_put_u32(mut s, 0) // language
	cmap_test_put_u32(mut s, 2) // numGroups
	// 0x41..0x43 maps to 10, 11, 12.
	cmap_test_put_u32(mut s, 0x41)
	cmap_test_put_u32(mut s, 0x43)
	cmap_test_put_u32(mut s, 10)
	// 0x50..0x52 maps to 20, 21, 22.
	cmap_test_put_u32(mut s, 0x50)
	cmap_test_put_u32(mut s, 0x52)
	cmap_test_put_u32(mut s, 20)
	return s
}

// cmap_test_format14 has one variation selector record pointing at a default
// table covering 0x50..0x51 and a non-default table naming 0x41 and 0x50. Its
// records start at offset 10 with no count, as the format says.
fn cmap_test_format14() []u8 {
	def_off := 21
	def_len := 4 + 4
	nodef_off := def_off + def_len
	nodef_len := 4 + 2 * 5
	length := nodef_off + nodef_len
	mut s := []u8{cap: length}
	cmap_test_put_u16(mut s, 14)
	cmap_test_put_u32(mut s, u32(length))
	cmap_test_put_u32(mut s, 0) // language
	// one record: selector, default-table offset, non-default-table offset
	cmap_test_put_u24(mut s, 0xfe0f)
	cmap_test_put_u32(mut s, u32(def_off))
	cmap_test_put_u32(mut s, u32(nodef_off))
	// default table: one span of two codepoints
	cmap_test_put_u32(mut s, 1)
	cmap_test_put_u24(mut s, 0x50)
	s << u8(1) // additionalCount: 0x50 and 0x51
	// non-default table: two explicit base-to-glyph mappings
	cmap_test_put_u32(mut s, 2)
	cmap_test_put_u24(mut s, 0x41)
	cmap_test_put_u16(mut s, 50)
	cmap_test_put_u24(mut s, 0x50)
	cmap_test_put_u16(mut s, 70)
	return s
}

fn test_format_readable_names_the_parsed_formats() {
	for format in [0, 4, 6, 12, 13, 14] {
		assert cmap_format_readable(format), 'format ${format} is parsed'
	}
	for format in [2, 8, 10, 99, -1] {
		assert !cmap_format_readable(format), 'format ${format} is not parsed'
	}
}

fn test_bundled_fonts_map_known_codepoints() {
	cases := {
		'RobotoMono-Regular.ttf': u16(35) // A
		'Imprima-Regular.ttf':    u16(36) // A
		'Graduate-Regular.ttf':   u16(36) // A
	}
	for name, a_gid in cases {
		cmaps := cmap_test_of(name)!
		assert cmaps.len > 0, name
		assert glyph_index_for(cmaps, 0x41) == a_gid, name
		assert glyph_index_for(cmaps, 0x61) != 0, name // a
		assert glyph_index_for(cmaps, 0x30) != 0, name // 0
		assert glyph_index_for(cmaps, 0x20) != 0, name // space
		// A codepoint no text font maps has no glyph.
		assert glyph_index_for(cmaps, 0x10ffff) == 0, name
		// The reverse direction names the codepoint the forward one used.
		assert (codepoint_for(cmaps, a_gid) or { 0 }) == 0x41, name
		assert codepoint_for(cmaps, 0) == none, name
		// Every parsed subtable is well formed and covers something.
		mut last_score := 0x7fffffff
		for c in cmaps {
			assert cmap_format_readable(c.format), name
			assert c.mapped_count() > 0, name
			assert c.score <= last_score, '${name}: subtables must be best-scored first'
			last_score = c.score
		}
	}
}

fn test_raw_cmap_formats_lists_every_subtable() {
	data := cmap_test_load('RobotoMono-Regular.ttf')
	sfnt := parse_sfnt(data)!
	raw := raw_cmap_formats(sfnt.table_data(tag_cmap))
	assert raw.len == parse_cmap(sfnt.table_data(tag_cmap)).len
	assert 4 in raw
	assert 6 in raw
	assert raw_cmap_formats([]u8{}).len == 0
	assert raw_cmap_formats([u8(0), 0, 0, 0]).len == 0
}

fn test_cmap_table_with_bad_records_is_dropped() {
	assert parse_cmap([]u8{}).len == 0
	// One record whose subtable offset is past the end of the table.
	mut bad := []u8{cap: 12}
	cmap_test_put_u16(mut bad, 0)
	cmap_test_put_u16(mut bad, 1)
	cmap_test_put_u16(mut bad, 3)
	cmap_test_put_u16(mut bad, 1)
	cmap_test_put_u32(mut bad, 1000)
	assert parse_cmap(bad).len == 0
	// A subtable of an unreadable format carries nothing useful and is dropped.
	mut unknown := []u8{cap: 4}
	cmap_test_put_u16(mut unknown, 99)
	cmap_test_put_u16(mut unknown, 0)
	table := cmap_test_table([CmapTestEntry{ platform: 3, encoding: 1, sub: unknown }])
	assert parse_cmap(table).len == 0
}

fn test_format4_delta_and_glyph_id_array() {
	table := cmap_test_table([CmapTestEntry{
		platform: 3
		encoding: 1
		sub:      cmap_test_format4()
	}])
	cmaps := parse_cmap(table)
	assert cmaps.len == 1
	c := cmaps[0]
	assert c.format == 4
	assert c.start_code.len == 3
	assert c.lookup_glyph(0x41) or { 0 } == 5
	assert c.lookup_glyph(0x42) or { 0 } == 6
	assert c.lookup_glyph(0x43) == none
	assert c.lookup_glyph(0x50) or { 0 } == 0x10
	assert c.lookup_glyph(0x51) or { 0 } == 0x11
	assert c.mapped_count() == 4
	assert c.codepoint_for(5) or { 0 } == 0x41
	assert c.codepoint_for(6) or { 0 } == 0x42
	assert c.codepoint_for(0x10) or { 0 } == 0x50
	assert c.codepoint_for(0x11) or { 0 } == 0x51
	assert c.codepoint_for(7) == none
}

fn test_format6_flat_array() {
	table := cmap_test_table([CmapTestEntry{
		platform: 1
		encoding: 0
		sub:      cmap_test_format6()
	}])
	cmaps := parse_cmap(table)
	assert cmaps.len == 1
	c := cmaps[0]
	assert c.format == 6
	assert c.first_code == 65
	assert c.lookup_glyph(65) or { 0 } == 7
	assert c.lookup_glyph(67) or { 0 } == 9
	assert c.lookup_glyph(64) == none
	assert c.lookup_glyph(68) == none
	assert c.mapped_count() == 3
	assert c.codepoint_for(8) or { 0 } == 66
}

fn test_format12_group_walk() {
	table := cmap_test_table([CmapTestEntry{
		platform: 3
		encoding: 10
		sub:      cmap_test_format12()
	}])
	cmaps := parse_cmap(table)
	assert cmaps.len == 1
	c := cmaps[0]
	assert c.format == 12
	assert c.groups.len == 2
	assert c.lookup_glyph(0x41) or { 0 } == 10
	assert c.lookup_glyph(0x42) or { 0 } == 11
	assert c.lookup_glyph(0x43) or { 0 } == 12
	assert c.lookup_glyph(0x40) == none
	assert c.lookup_glyph(0x44) == none
	assert c.lookup_glyph(0x50) or { 0 } == 20
	assert c.lookup_glyph(0x52) or { 0 } == 22
	assert c.lookup_glyph(0x53) == none
	// mapped_count walks the BMP only, so the fixture stays inside it.
	assert c.mapped_count() == 6
	assert c.codepoint_for(11) or { 0 } == 0x42
	assert c.codepoint_for(500) == none
}

fn test_format14_variation_sequences() {
	table := cmap_test_table([
		CmapTestEntry{
			platform: 0
			encoding: 5
			sub:      cmap_test_format14()
		},
		CmapTestEntry{
			platform: 3
			encoding: 10
			sub:      cmap_test_format12()
		},
	])
	cmaps := parse_cmap(table)
	assert cmaps.len == 2
	// The format 12 subtable outranks the variation one and comes first.
	assert cmaps[0].format == 12
	mut vs := Cmap{}
	mut found := false
	for c in cmaps {
		if c.format == 14 {
			vs = c
			found = true
		}
	}
	assert found, 'the format 14 subtable must survive parsing'
	assert vs.selectors.len == 1
	assert vs.selectors[0].selector == 0xfe0f
	assert vs.vs_ranges.len == 1
	assert vs.vs_maps.len == 2
	fallback := fn (cp u32) ?u16 {
		return u16(cp & 0xffff)
	}
	assert (vs.lookup_variation(0x41, 0xfe0f, fallback) or { 0 }) == 50
	// A non-default mapping wins over the default span for the same base.
	assert (vs.lookup_variation(0x50, 0xfe0f, fallback) or { 0 }) == 70
	// A base only in the default span answers the base's own glyph.
	assert (vs.lookup_variation(0x51, 0xfe0f, fallback) or { 0 }) == 0x51
	assert vs.lookup_variation(0x42, 0xfe0f, fallback) == none
	assert vs.lookup_variation(0x41, 0xfe0e, fallback) == none
	assert vs.lookup_glyph(0x41) == none
	// Two default bases plus the one non-default base no span covers.
	assert vs.mapped_count() == 3
	assert vs_covers(vs.vs_ranges, 0x50)
	assert vs_covers(vs.vs_ranges, 0x51)
	assert !vs_covers(vs.vs_ranges, 0x52)
	// The public entry points chain the subtables in preference order.
	assert glyph_index_variation_for(cmaps, 0x51, 0xfe0f) == 21
	assert glyph_index_variation_for(cmaps, 0x41, 0xfe0f) == 50
	assert has_variation_sequence(cmaps, 0x50, 0xfe0f)
	assert !has_variation_sequence(cmaps, 0x50, 0xfe0e)
}

fn test_variation_on_fonts_without_format14() {
	for name in ['RobotoMono-Regular.ttf', 'Imprima-Regular.ttf'] {
		cmaps := cmap_test_of(name)!
		// No subtable has an opinion about a variation sequence, so the raw
		// lookup answers 0 and the caller falls back to the plain glyph.
		assert glyph_index_variation_for(cmaps, 0x41, 0xfe0f) == 0, name
		assert !has_variation_sequence(cmaps, 0x41, 0xfe0f), name
	}
}
