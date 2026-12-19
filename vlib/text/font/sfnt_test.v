module font

import os

// The three TrueType fonts the repository already ships for the text
// examples are the real inputs for the container tests: no fixture is
// invented when a real font is in the tree.
const sfnt_test_font_dir = @VMODROOT + '/examples/assets/fonts'
const sfnt_test_fonts = ['RobotoMono-Regular.ttf', 'Imprima-Regular.ttf', 'Graduate-Regular.ttf']

fn sfnt_test_load(name string) []u8 {
	path := '${sfnt_test_font_dir}/${name}'
	assert os.is_file(path), 'missing bundled font ${path}'
	return os.read_bytes(path) or { panic(err) }
}

fn test_parse_bundled_truetype_fonts() {
	for name in sfnt_test_fonts {
		data := sfnt_test_load(name)
		sfnt := parse_sfnt(data) or {
			assert false, '${name}: ${err}'
			continue
		}
		assert sfnt.sfnt_version == sfnt_version_truetype, name
		assert sfnt.base == 0, name
		for tag in [tag_cmap, tag_head, tag_hhea, tag_hmtx, tag_maxp, tag_glyf, tag_loca] {
			assert sfnt.has(tag), '${name} is missing ${tag}'
		}
		assert sfnt.has_glyf_outlines(), name
		assert !sfnt.is_cff(), name
		assert sfnt.tables.len >= 10, name
	}
}

fn test_record_and_table_views() {
	data := sfnt_test_load('RobotoMono-Regular.ttf')
	sfnt := parse_sfnt(data)!
	rec := sfnt.record(tag_head) or {
		assert false, 'head table record is missing'
		return
	}
	assert rec.offset > 0
	assert rec.length > 0
	assert sfnt.table_data(tag_head).len == rec.length
	r := sfnt.table_reader(tag_head) or {
		assert false, 'head table reader is missing'
		return
	}
	assert r.len() == rec.length
	assert r.u16_at(0) == 1 // head major version
	// The head magic sits 12 bytes into the table, and the directory entry
	// offset is what has_magic_at is given.
	assert sfnt.has_magic_at(rec.offset + 12, 0x5F0F3CF5)
	assert !sfnt.has_magic_at(rec.offset + 12, 0x5F0F3CF4)
	assert sfnt.has_magic_at(0, sfnt_version_truetype)
}

fn test_absent_tables_answer_empty() {
	data := sfnt_test_load('Imprima-Regular.ttf')
	sfnt := parse_sfnt(data)!
	assert !sfnt.has('zzzz')
	assert sfnt.table_data('zzzz').len == 0
	if _ := sfnt.table_reader('zzzz') {
		assert false, 'an absent table must not hand back a reader'
	}
	if _ := sfnt.record('zzzz') {
		assert false, 'an absent table must not hand back a record'
	}
}

fn test_parse_sfnt_rejects_short_and_bad_headers() {
	if _ := parse_sfnt([]u8{}) {
		assert false, 'an empty file must not parse'
	} else {
		assert err.msg().contains('too short')
	}
	if _ := parse_sfnt([u8(0), 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11]) {
		assert false, 'a header with no known version must not parse'
	} else {
		assert err.msg().contains('unrecognised sfnt version')
	}
	// A version the reader knows but a table count no file could hold.
	mut corrupt := []u8{}
	corrupt << [u8(0x00), 0x01, 0x00, 0x00]
	corrupt << [u8(0xff), 0xff]
	corrupt << [u8(0), 0, 0, 0, 0, 0]
	if _ := parse_sfnt(corrupt) {
		assert false, 'an implausible table count must not parse'
	} else {
		assert err.msg().contains('implausible table count')
	}
	// A well-formed header whose directory has zero entries has no font.
	mut empty := []u8{}
	empty << [u8(0x00), 0x01, 0x00, 0x00]
	empty << [u8(0), 0]
	empty << [u8(0), 0, 0, 0, 0, 0]
	if _ := parse_sfnt(empty) {
		assert false, 'a directory with no tables must not parse'
	} else {
		assert err.msg().contains('no tables found')
	}
}

fn test_parse_sfnt_at_rejects_out_of_range_base() {
	data := sfnt_test_load('RobotoMono-Regular.ttf')
	if _ := parse_sfnt_at(data, -1) {
		assert false, 'a negative base must not parse'
	} else {
		assert err.msg().contains('out of range')
	}
	if _ := parse_sfnt_at(data, data.len) {
		assert false, 'a base past the end must not parse'
	} else {
		assert err.msg().contains('out of range')
	}
}

fn test_parse_sfnt_reads_first_ttc_member() {
	ttf := sfnt_test_load('RobotoMono-Regular.ttf')
	plain := parse_sfnt(ttf)!
	mut ttc := []u8{}
	ttc << 'ttcf'.bytes()
	ttc << [u8(0), 1, 0, 0] // version 1.0
	ttc << [u8(0), 0, 0, 1] // one font
	ttc << [u8(0), 0, 0, 16] // offset of the first font: right after the header
	ttc << ttf
	// Table offsets in a collection are absolute to the file, so the embedded
	// font's directory entries move by the header size.
	num_tables := int(u16_be(ttc, 16 + 4))
	for i in 0 .. num_tables {
		rec := 16 + 12 + i * 16 + 8
		off := int(u32_be(ttc, rec)) + 16
		ttc[rec] = u8((off >> 24) & 0xff)
		ttc[rec + 1] = u8((off >> 16) & 0xff)
		ttc[rec + 2] = u8((off >> 8) & 0xff)
		ttc[rec + 3] = u8(off & 0xff)
	}
	sfnt := parse_sfnt(ttc)!
	assert sfnt.base == 16
	assert sfnt.sfnt_version == plain.sfnt_version
	assert sfnt.tables.len == plain.tables.len
	assert sfnt.table_data(tag_cmap) == plain.table_data(tag_cmap)
	// A collection header with nowhere to point is refused, not read at 0.
	truncated := ttc[..14].clone()
	if _ := parse_sfnt(truncated) {
		assert false, 'a truncated ttc header must not parse'
	} else {
		assert err.msg().contains('truncated ttc header')
	}
}

fn test_parse_sfnt_reads_otto_cff_font() {
	mut otto := []u8{}
	otto << 'OTTO'.bytes()
	otto << [u8(0), 1] // one table
	otto << [u8(0), 0, 0, 0, 0, 0] // search fields, not read back
	otto << 'CFF '.bytes()
	otto << [u8(0), 0, 0, 0] // checksum
	otto << [u8(0), 0, 0, 28] // offset: right after the directory
	otto << [u8(0), 0, 0, 4] // length
	otto << [u8(1), 2, 3, 4]
	sfnt := parse_sfnt(otto)!
	assert sfnt.is_cff()
	assert sfnt.has(tag_cff)
	assert !sfnt.has_glyf_outlines()
	assert sfnt.table_data(tag_cff) == [u8(1), 2, 3, 4]
	// A directory entry pointing past the end is dropped rather than read.
	mut bad := otto.clone()
	bad[20] = 0xff
	bad[21] = 0xff
	if _ := parse_sfnt(bad) {
		assert false, 'a font whose only table is out of range must not parse'
	} else {
		assert err.msg().contains('no tables found')
	}
}
