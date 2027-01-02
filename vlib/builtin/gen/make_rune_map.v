module main

import os
import strings

// make_rune_map regenerates vlib/builtin/rune_map.v from the Unicode Character
// Database simple case mappings (UnicodeData.txt fields 12 and 13).
// Usage:
//   v run vlib/builtin/gen/make_rune_map.v -- <ucd-dir> <version> [-check] [-o <path>]
// <ucd-dir> must contain UnicodeData.txt from the release named by <version>,
// e.g. https://www.unicode.org/Public/15.0.0/ucd/UnicodeData.txt
// No network access is required. -check compares the generated table with the
// existing vlib/builtin/rune_map.v without writing anything. -o selects another
// file to write, or to compare with when used together with -check.

const max_rune = 0x10FFFF
const first_non_ascii = 0x80
const unicode_data_fields = 15
// UnicodeData.txt always ends with the last code point of the Plane 16 Private Use range.
const last_unicode_data_rune = 0x10FFFD
const rune_maps_ul = -3
const rune_maps_utl = -2

enum OffsetMode {
	constant
	alternating_pair
	alternating_triple
}

struct CaseMaps {
mut:
	uppers map[u32]u32
	lowers map[u32]u32
}

struct CaseRange {
	s i32
	e i32
	u i32
	l i32
}

fn upper_of(m CaseMaps, c u32) u32 {
	if c in m.uppers {
		return m.uppers[c]
	}
	return c
}

fn lower_of(m CaseMaps, c u32) u32 {
	if c in m.lowers {
		return m.lowers[c]
	}
	return c
}

fn parse_code_point(s string) !u32 {
	cp := u32(s.parse_uint(16, 32) or { return error('invalid code point `${s}`') })
	if cp > max_rune {
		return error('code point `${s}` is out of range')
	}
	return cp
}

fn parse_unicode_data(path string) !CaseMaps {
	mut m := CaseMaps{}
	mut last := u32(0)
	lines := os.read_lines(path)!
	for i, line in lines {
		if line == '' || line.starts_with('#') {
			continue
		}
		f := line.split(';')
		if f.len != unicode_data_fields {
			return error('${path}:${i + 1}: expected ${unicode_data_fields} fields, got ${f.len}')
		}
		cp := parse_code_point(f[0]) or { return error('${path}:${i + 1}: ${err}') }
		if f[12] != '' {
			m.uppers[cp] = parse_code_point(f[12]) or { return error('${path}:${i + 1}: ${err}') }
		}
		if f[13] != '' {
			m.lowers[cp] = parse_code_point(f[13]) or { return error('${path}:${i + 1}: ${err}') }
		}
		last = cp
	}
	if last != last_unicode_data_rune {
		return error('${path}:${lines.len}: incomplete file: the last code point is ${last:04X}, expected ${last_unicode_data_rune:X}')
	}
	return m
}

// classify checks whether c starts an alternating upper/lower pair or an
// alternating upper/title/lower triple, as decoded by builtin's map_to.
fn classify(c u32, m CaseMaps) OffsetMode {
	if c + 1 <= max_rune && upper_of(m, c) == c && lower_of(m, c) == c + 1
		&& upper_of(m, c + 1) == c && lower_of(m, c + 1) == c + 1 {
		return .alternating_pair
	}
	if c + 2 <= max_rune && upper_of(m, c) == c && lower_of(m, c) == c + 2
		&& upper_of(m, c + 1) == c && lower_of(m, c + 1) == c + 2
		&& upper_of(m, c + 2) == c && lower_of(m, c + 2) == c + 2 {
		return .alternating_triple
	}
	return .constant
}

fn matches(c u32, start u32, mode OffsetMode, m CaseMaps) bool {
	u := upper_of(m, c)
	l := lower_of(m, c)
	match mode {
		.alternating_pair {
			k := (c - start) % 2
			return u == c - k && l == c + (1 - k)
		}
		.alternating_triple {
			k := (c - start) % 3
			return u == c - k && l == c + (2 - k)
		}
		.constant {
			return i64(u) - i64(c) == i64(upper_of(m, start)) - i64(start)
				&& i64(l) - i64(c) == i64(lower_of(m, start)) - i64(start)
		}
	}
}

fn offsets(start u32, mode OffsetMode, m CaseMaps) (i32, i32) {
	match mode {
		.alternating_pair {
			return rune_maps_ul, rune_maps_ul
		}
		.alternating_triple {
			return rune_maps_utl, rune_maps_utl
		}
		.constant {
			return i32(i64(upper_of(m, start)) - i64(start)), i32(i64(lower_of(m, start)) - i64(start))
		}
	}
}

// build_ranges converts the mappings to rune_maps rows. It fails for a constant
// offset equal to one of the sequence markers, since map_to would misread it.
fn build_ranges(m CaseMaps) ![]CaseRange {
	mut rows := []CaseRange{}
	mut c := u32(first_non_ascii)
	for c <= max_rune {
		if c >= 0xD800 && c <= 0xDFFF {
			c = 0xE000
			continue
		}
		if upper_of(m, c) == c && lower_of(m, c) == c {
			c++
			continue
		}
		mode := classify(c, m)
		uoff, loff := offsets(c, mode, m)
		if mode == .constant {
			for off in [uoff, loff] {
				if off in [rune_maps_ul, rune_maps_utl] {
					return error('U+${c:04X}: case offset ${off} is reserved as a sequence marker in rune_maps')
				}
			}
		}
		mut e := c
		for e + 1 <= max_rune && !(e + 1 >= 0xD800 && e + 1 <= 0xDFFF)
			&& matches(e + 1, c, mode, m) {
			e++
		}
		rows << CaseRange{
			s: i32(c)
			e: i32(e)
			u: uoff
			l: loff
		}
		c = e + 1
	}
	return rows
}

fn render(version string, rows []CaseRange) string {
	mut sb := strings.new_builder(1 << 15)
	sb.write_string('module builtin\n\n')
	sb.write_string('enum MapMode {\n\tto_upper\n\tto_lower\n\tto_title\n}\n\n')
	sb.write_string('// vfmt off\n')
	sb.write_string('// Simple case mappings from Unicode ${version}. Source: UnicodeData.txt\n')
	sb.write_string('// (fields 12 and 13): https://www.unicode.org/Public/${version}/ucd/UnicodeData.txt\n')
	sb.write_string('// Regenerate: v run vlib/builtin/gen/make_rune_map.v -- <ucd-dir> ${version}\n')
	sb.write_string('/*\nstruct RuneMap {\n\ts int // start\n\te int // end\n')
	sb.write_string('\tu int // upper offset\n\tl int // lower offset\n}\n*/\n')
	sb.write_string('const rune_maps_columns_in_row = 4\n')
	sb.write_string('// upper, lower, upper, lower, ... sequence\n')
	sb.write_string('const rune_maps_ul = -3 // NOTE: this should *NOT* be used anywhere in rune_maps, as a normal offset.\n')
	sb.write_string('// upper, title, lower, upper, title, lower, ... sequence\n')
	sb.write_string('const rune_maps_utl = -2 // NOTE: this should *NOT* be used anywhere in rune_maps, as a normal offset.\n')
	sb.write_string('// The rune_maps table below, has rows, each containing 4 integers, equivalent to the RuneMap struct from above.\n')
	sb.write_string('// It is represented that way, instead of the more natural array of structs, to save on the .c encoding used for the initialisation.\n')
	sb.write_string('// The overhead for representing it as an array of structs was ~28KB in .c, while with the flat array of ints, it is ~7.5KB.\n')
	sb.write_string('// Given that xz can compress it to ~1.8KB, it could be probably represented in an even more compact way...\n')
	sb.write_string("const rune_maps = [ i32(0x${rows[0].s:X}), 0x${rows[0].e:X}, ${rows[0].u}, ${rows[0].l}, // this being on the same line, is needed as a workaround for a bug in v2's parser\n")
	for r in rows[1..] {
		sb.write_string('\t0x${r.s:X}, 0x${r.e:X}, ${r.u}, ${r.l},\n')
	}
	sb.write_string(']!\n// vfmt on\n')
	return sb.str()
}

fn usage() {
	eprintln('usage: make_rune_map <ucd-dir> <version> [-check] [-o <path>]')
}

fn fail(msg string) {
	eprintln('error: ${msg}')
	exit(1)
}

fn main() {
	mut positional := []string{}
	mut check := false
	mut output := ''
	mut args := os.args[1..].clone()
	if args.len > 0 && args[0] == '--' {
		args = args[1..]
	}
	for i := 0; i < args.len; i++ {
		match args[i] {
			'-check' {
				check = true
			}
			'-o' {
				if i + 1 >= args.len || args[i + 1].starts_with('-') {
					usage()
					exit(1)
				}
				i++
				output = args[i]
			}
			else {
				if args[i].starts_with('-') {
					eprintln('error: unknown option `${args[i]}`')
					usage()
					exit(1)
				}
				positional << args[i]
			}
		}
	}
	if positional.len != 2 {
		usage()
		exit(1)
	}
	ucd_dir := positional[0]
	version := positional[1]
	if output == '' {
		output = os.join_path(@VMODROOT, 'vlib', 'builtin', 'rune_map.v')
	}
	m := parse_unicode_data(os.join_path(ucd_dir, 'UnicodeData.txt')) or {
		fail(err.msg())
		return
	}
	rows := build_ranges(m) or {
		fail(err.msg())
		return
	}
	if rows.len == 0 {
		fail('no non-ASCII case mappings found in ${ucd_dir}')
	}
	generated := render(version, rows)
	if check {
		existing := os.read_file(output) or {
			fail('${output}: ${err}')
			return
		}
		if existing.replace('\r\n', '\n') != generated {
			fail('${output} does NOT match Unicode ${version} UCD data')
		}
		println('${output} matches Unicode ${version} UCD data (${rows.len} ranges)')
		return
	}
	os.write_file(output, generated) or {
		fail('${output}: ${err}')
		return
	}
	println('wrote ${output} from Unicode ${version} UCD data')
}
