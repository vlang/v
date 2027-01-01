module main

import os

fn map_rune(rows []CaseRange, c u32, lower bool) u32 {
	mut start := 0
	mut end := rows.len
	for start < end {
		mid := (start + end) / 2
		r := rows[mid]
		if c >= u32(r.s) && c <= u32(r.e) {
			off := if lower { r.l } else { r.u }
			if off == rune_maps_ul {
				k := (c - u32(r.s)) % 2
				return if lower { c + (1 - k) } else { c - k }
			}
			if off == rune_maps_utl {
				k := (c - u32(r.s)) % 3
				return if lower { c + (2 - k) } else { c - k }
			}
			return u32(i64(c) + i64(off))
		}
		if c < u32(r.s) {
			end = mid
		} else {
			start = mid + 1
		}
	}
	return c
}

fn test_build_ranges_special_and_constant_modes() {
	mut m := CaseMaps{}
	// Alternating upper/lower pairs, starting with an uppercase rune.
	for c := u32(0x100); c <= 0x103; c++ {
		if c % 2 == 0 {
			m.uppers[c] = c
			m.lowers[c] = c + 1
		} else {
			m.uppers[c] = c - 1
			m.lowers[c] = c
		}
	}
	// Alternating upper/title/lower triples (simple upper/lower are the ends).
	for c := u32(0x1C4); c <= 0x1C6; c++ {
		m.uppers[c] = 0x1C4
		m.lowers[c] = 0x1C6
	}
	// Constant offset run.
	for c := u32(0x200); c <= 0x203; c++ {
		m.uppers[c] = c - 0x100
		m.lowers[c] = c + 0x100
	}
	// Single isolated mapping.
	m.lowers[0x300] = 0x301

	rows := build_ranges(m)
	assert rows == [
		CaseRange{ s: 0x100, e: 0x103, u: rune_maps_ul, l: rune_maps_ul },
		CaseRange{ s: 0x1C4, e: 0x1C6, u: rune_maps_utl, l: rune_maps_utl },
		CaseRange{ s: 0x200, e: 0x203, u: -256, l: 256 },
		CaseRange{ s: 0x300, e: 0x300, u: 0, l: 1 },
	]

	// The generated table must decode to exactly the input mappings, and stay
	// identity everywhere else (ASCII, surrogates, unassigned code points).
	for c := u32(0); c <= max_rune; c++ {
		assert map_rune(rows, c, false) == upper_of(m, c), 'upper at U+${c:x}'
		assert map_rune(rows, c, true) == lower_of(m, c), 'lower at U+${c:x}'
	}
}

fn test_render_stamps_unicode_version_and_format() {
	rows := [
		CaseRange{ s: 0xB5, e: 0xB5, u: 743, l: 0 },
		CaseRange{ s: 0xC0, e: 0xD6, u: 0, l: 32 },
	]
	out := render('15.0.0', rows)
	assert out.starts_with('module builtin\n')
	assert out.contains('Simple case mappings from Unicode 15.0.0.')
	assert out.contains('https://www.unicode.org/Public/15.0.0/ucd/UnicodeData.txt')
	assert out.contains('v run vlib/builtin/gen/make_rune_map.v -- <ucd-dir> 15.0.0')
	assert out.contains('const rune_maps = [ i32(0xB5), 0xB5, 743, 0, // this being on the same line')
	assert out.contains('\t0xC0, 0xD6, 0, 32,\n')
	assert out.ends_with(']!\n// vfmt on\n')
}

fn test_parse_unicode_data_simple_mappings() {
	path := os.join_path(os.temp_dir(), 'make_rune_map_test_UnicodeData.txt')
	content := '0041;LATIN CAPITAL LETTER A;Lu;0;L;;;;;N;;;;0061;\n' +
		'0061;LATIN SMALL LETTER A;Ll;0;L;;;;;N;;;0041;;0041\n' +
		'0130;LATIN CAPITAL LETTER I WITH DOT ABOVE;Lu;0;L;0049 0307;;;;N;LATIN CAPITAL LETTER I DOT;;;0069;\n'
	os.write_file(path, content)!
	defer {
		os.rm(path) or {}
	}
	m := parse_unicode_data(path)!
	assert m.uppers.len == 1
	assert m.lowers.len == 2
	assert upper_of(m, 0x41) == 0x41
	assert lower_of(m, 0x41) == 0x61
	assert upper_of(m, 0x61) == 0x41
	assert lower_of(m, 0x130) == 0x69
}
