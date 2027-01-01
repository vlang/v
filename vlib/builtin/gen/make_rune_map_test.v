module main

import os

const tmp_dir = os.join_path(os.vtmp_dir(), 'make_rune_map_test_${os.getpid()}')
const last_row = '10FFFD;<Plane 16 Private Use, Last>;Co;0;L;;;;;N;;;;;\n'
const a_grave_rows = '00C0;LATIN CAPITAL LETTER A WITH GRAVE;Lu;0;L;0041 0300;;;;N;;;;00E0;\n' +
	'00E0;LATIN SMALL LETTER A WITH GRAVE;Ll;0;L;0061 0300;;;;N;;;00C0;;00C0\n'

fn testsuite_begin() {
	os.mkdir_all(tmp_dir)!
}

fn testsuite_end() {
	os.rmdir_all(tmp_dir) or {}
}

// write_ucd creates a UCD directory with the given UnicodeData.txt content.
fn write_ucd(name string, content string) !string {
	dir := os.join_path(tmp_dir, name)
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, 'UnicodeData.txt'), content)!
	return dir
}

fn parse_error(name string, content string) !string {
	dir := write_ucd(name, content)!
	parse_unicode_data(os.join_path(dir, 'UnicodeData.txt')) or { return err.msg() }
	return ''
}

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

	rows := build_ranges(m)!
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
	content := '0041;LATIN CAPITAL LETTER A;Lu;0;L;;;;;N;;;;0061;\n' +
		'0061;LATIN SMALL LETTER A;Ll;0;L;;;;;N;;;0041;;0041\n' +
		'0130;LATIN CAPITAL LETTER I WITH DOT ABOVE;Lu;0;L;0049 0307;;;;N;LATIN CAPITAL LETTER I DOT;;;0069;\n' + last_row
	dir := write_ucd('simple', content)!
	m := parse_unicode_data(os.join_path(dir, 'UnicodeData.txt'))!
	assert m.uppers.len == 1
	assert m.lowers.len == 2
	assert upper_of(m, 0x41) == 0x41
	assert lower_of(m, 0x41) == 0x61
	assert upper_of(m, 0x61) == 0x41
	assert lower_of(m, 0x130) == 0x69
}

fn test_parse_unicode_data_rejects_malformed_rows() {
	short := '00E0;LATIN SMALL LETTER A WITH GRAVE;Ll;0;L;0061 0300;;;;N;;;00C0;\n'
	assert parse_error('short', a_grave_rows + short + last_row)!.ends_with('UnicodeData.txt:3: expected 15 fields, got 14')
	long := last_row.trim_space() + ';\n'
	assert parse_error('long', a_grave_rows + long)!.ends_with('UnicodeData.txt:3: expected 15 fields, got 16')
	bad := a_grave_rows.replace(';00E0;\n', ';00G0;\n')
	assert parse_error('bad', bad + last_row)!.ends_with('UnicodeData.txt:1: invalid code point `00G0`')
	big := a_grave_rows.replace(';00E0;\n', ';110000;\n')
	assert parse_error('big', big + last_row)!.ends_with('UnicodeData.txt:1: code point `110000` is out of range')
}

fn test_parse_unicode_data_rejects_incomplete_files() {
	assert parse_error('no_last_row', a_grave_rows)!.ends_with('UnicodeData.txt:2: incomplete file: the last code point is 00E0, expected 10FFFD')
	assert parse_error('empty', '')!.contains('incomplete file')
}

fn test_build_ranges_rejects_offsets_used_as_markers() {
	for off in [rune_maps_ul, rune_maps_utl] {
		for lower in [false, true] {
			mut m := CaseMaps{}
			target := u32(0x300 + off)
			if lower {
				m.lowers[0x300] = target
			} else {
				m.uppers[0x300] = target
			}
			mut msg := ''
			build_ranges(m) or { msg = err.msg() }
			assert msg == 'U+0300: case offset ${off} is reserved as a sequence marker in rune_maps', 'lower: ${lower}'
		}
	}
}

struct CliFailure {
	args     []string
	expected string
}

fn test_cli() {
	exe := os.join_path(tmp_dir, 'make_rune_map.exe')
	build := os.exec([@VEXE, '-o', exe, os.join_path(@DIR, 'make_rune_map.v')])
	assert build.exit_code == 0, build.output

	good := write_ucd('cli_good', a_grave_rows + last_row)!
	short := write_ucd('cli_short', a_grave_rows + '0100;A\n' + last_row)!
	truncated := write_ucd('cli_truncated', a_grave_rows)!
	missing := os.join_path(tmp_dir, 'missing')
	target := os.join_path(tmp_dir, 'rune_map.v')

	for failure in [
		CliFailure{[good, '1.0.0', '-o', target, '--check'], 'unknown option `--check`'},
		CliFailure{[good, '1.0.0', target], 'usage:'},
		CliFailure{[good, '1.0.0', '-o', '-check'], 'usage:'},
		CliFailure{[short, '1.0.0', '-o', target], ':3: expected 15 fields, got 2'},
		CliFailure{[truncated, '1.0.0', '-o', target], 'incomplete file'},
		CliFailure{[missing, '1.0.0', '-o', target], 'error: '},
		CliFailure{[good, '1.0.0', '-o', target, '-check'], 'does NOT match'},
	] {
		os.write_file(target, 'untouched')!
		mut cmd := [exe]
		cmd << failure.args
		res := os.exec(cmd)
		assert res.exit_code == 1, '${failure.args}: ${res.output}'
		assert res.output.contains(failure.expected), '${failure.args}: ${res.output}'
		assert !res.output.contains('panic'), '${failure.args}: ${res.output}'
		assert os.read_file(target)! == 'untouched', '${failure.args}'
	}

	written := os.exec([exe, good, '1.0.0', '-o', target])
	assert written.exit_code == 0, written.output
	assert os.read_file(target)!.contains('i32(0xC0), 0xC0, 0, 32,')
	checked := os.exec([exe, good, '1.0.0', '-o', target, '-check'])
	assert checked.exit_code == 0, checked.output
}
