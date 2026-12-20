module font

import compress.zlib
import os

// WOFF1 unwrapping is tested by building containers here: the rebuilt sfnt
// must carry the same table bytes the container held, its checksums must add
// up, and corrupt lengths must error instead of producing a font made of the
// wrong bytes.

const woff_test_font_dir = @VMODROOT + '/examples/assets/fonts'

fn woff_test_ttf() []u8 {
	path := '${woff_test_font_dir}/RobotoMono-Regular.ttf'
	assert os.is_file(path), 'missing bundled font ${path}'
	return os.read_bytes(path) or { panic(err) }
}

// woff_test_header writes the 44-byte WOFF1 header. The length and
// totalSfntSize fields are not read back by the unwrapper, so they stay zero.
fn woff_test_header(flavor u32, num_tables u16) []u8 {
	// Reserve the header and one 20-byte directory entry per table.
	mut out := []u8{cap: 44 + 20 * int(num_tables)}
	woff_append_u32(mut out, woff_signature)
	woff_append_u32(mut out, flavor)
	woff_append_u32(mut out, 0) // length
	woff_append_u16(mut out, num_tables)
	woff_append_u16(mut out, 0) // reserved
	woff_append_u32(mut out, 0) // totalSfntSize
	woff_append_u16(mut out, 1) // majorVersion
	woff_append_u16(mut out, 0) // minorVersion
	for _ in 0 .. 5 {
		woff_append_u32(mut out, 0) // meta and private block fields
	}
	assert out.len == 44
	return out
}

fn woff_test_append_entry(mut out []u8, tag string, off u32, clen u32, orig u32) {
	out << tag.bytes()
	woff_append_u32(mut out, off)
	woff_append_u32(mut out, clen)
	woff_append_u32(mut out, orig)
	woff_append_u32(mut out, 0) // origChecksum, recomputed on rebuild
}

const woff_test_magic = 'wOFF'.bytes()
const woff2_test_magic = 'wOF2'.bytes()

fn test_woff_magic_predicates() {
	short_magic := woff_test_magic[..2]
	ttf := woff_test_ttf()
	assert !is_woff(ttf)
	assert !is_woff2(ttf)
	assert is_woff(woff_test_magic)
	assert !is_woff(woff2_test_magic)
	assert is_woff2(woff2_test_magic)
	assert !is_woff2(woff_test_magic)
	assert !is_woff(short_magic)
	assert !is_woff2(short_magic)
}

fn test_maybe_woff_to_sfnt_passes_plain_sfnt_through() {
	ttf := woff_test_ttf()
	out := maybe_woff_to_sfnt(ttf)!
	assert out.len == ttf.len
	assert out == ttf
	// The WOFF2 branch is reached from here too, and a truncated one refuses.
	if _ := maybe_woff_to_sfnt(woff2_test_magic) {
		assert false, 'a truncated WOFF2 must not unwrap'
	} else {
		assert err.msg().contains('woff2: truncated header')
	}
}

fn test_woff_to_sfnt_rebuilds_tables() {
	// head carries checkSumAdjustment at bytes 8..12, which the rebuild
	// rewrites; the rest of the table must survive verbatim.
	head := [u8(0), 1, 0, 0, 0, 0, 0x10, 0, 0, 0, 0, 0, 0x5f, 0x0f, 0x3c, 0xf5]
	cmap := [u8(0), 0, 0, 1, 0, 3, 0, 1, 0, 0, 0, 12, 0, 0]
	packed := zlib.compress(cmap) or { panic(err) }
	assert packed.len != cmap.len
	mut woff := woff_test_header(sfnt_version_truetype, 2)
	woff_test_append_entry(mut woff, 'head', 84, u32(head.len), u32(head.len))
	woff_test_append_entry(mut woff, 'cmap', u32(84 + head.len), u32(packed.len), u32(cmap.len))
	woff << head
	woff << packed
	out := woff_to_sfnt(woff)!
	sfnt := parse_sfnt(out)!
	assert sfnt.has('head')
	assert sfnt.has('cmap')
	assert sfnt.tables.len == 2
	assert sfnt.table_data('cmap') == cmap
	rebuilt_head := sfnt.table_data('head')
	assert rebuilt_head.len == head.len
	for i in 0 .. 8 {
		assert rebuilt_head[i] == head[i]
	}
	for i in 12 .. head.len {
		assert rebuilt_head[i] == head[i]
	}
	// The stamped adjustment makes the whole file sum to the sfnt magic.
	assert woff_checksum(out) == woff_head_adjustment_magic
	for _, table in sfnt.tables {
		assert table.offset % 4 == 0
	}
}

fn test_woff_head_checksum_zeroes_the_adjustment() {
	head := [u8(0), 1, 0, 0, 0, 0, 0x10, 0, 1, 2, 3, 4, 0x5f, 0x0f, 0x3c, 0xf5]
	mut zeroed := head.clone()
	for i in 8 .. 12 {
		zeroed[i] = u8(0)
	}
	assert woff_head_dir_checksum(head) == woff_checksum(zeroed)
	assert woff_head_dir_checksum(head) != woff_checksum(head)
	// A table too short to hold the field is checksummed as it is.
	short := [u8(1), 2, 3]
	assert woff_head_dir_checksum(short) == woff_checksum(short)
}

fn test_woff_checksum_pads_the_tail() {
	assert woff_checksum([u8(0), 0, 0, 1]) == 1
	assert woff_checksum([u8(1), 2, 3]) == 0x01020300
	assert woff_checksum([u8(0xff), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]) == u32(0xfffffffe)
	assert woff_checksum([]u8{}) == 0
}

fn test_woff_to_sfnt_rejects_bad_containers() {
	if _ := woff_to_sfnt(woff_test_ttf()) {
		assert false, 'plain sfnt is not a WOFF'
	} else {
		assert err.msg().contains('not a WOFF container')
	}
	if _ := woff_to_sfnt(woff_test_magic) {
		assert false, 'a truncated header must not unwrap'
	} else {
		assert err.msg().contains('truncated header')
	}
	if _ := woff_to_sfnt(woff_test_header(0x12345678, 1)) {
		assert false, 'an unknown flavor must not unwrap'
	} else {
		assert err.msg().contains('unrecognised sfnt flavor')
	}
	if _ := woff_to_sfnt(woff_test_header(sfnt_version_truetype, 0)) {
		assert false, 'zero tables must not unwrap'
	} else {
		assert err.msg().contains('implausible table count')
	}
	if _ := woff_to_sfnt(woff_test_header(sfnt_version_truetype, 1)) {
		assert false, 'a truncated directory must not unwrap'
	} else {
		assert err.msg().contains('truncated table directory')
	}
}

fn test_woff_to_sfnt_rejects_bad_table_entries() {
	// A table body past the end of the file.
	mut overrun := woff_test_header(sfnt_version_truetype, 1)
	woff_test_append_entry(mut overrun, 'cmap', 100, 10, 10)
	if _ := woff_to_sfnt(overrun) {
		assert false, 'an overrunning table must not unwrap'
	} else {
		assert err.msg().contains('overruns the file')
	}
	// A claimed inflated length past the 64 MB limit, refused before inflating.
	mut bomb := woff_test_header(sfnt_version_truetype, 1)
	woff_test_append_entry(mut bomb, 'cmap', 64, 1, u32(65 << 20))
	bomb << u8(0)
	if _ := woff_to_sfnt(bomb) {
		assert false, 'an oversized table must not unwrap'
	} else {
		assert err.msg().contains('over the')
	}
	// Two tables sharing the same bytes.
	mut overlap := woff_test_header(sfnt_version_truetype, 2)
	woff_test_append_entry(mut overlap, 'cmap', 84, 2, 2)
	woff_test_append_entry(mut overlap, 'head', 84, 2, 2)
	overlap << '\x01\x02'.bytes()
	if _ := woff_to_sfnt(overlap) {
		assert false, 'overlapping tables must not unwrap'
	} else {
		assert err.msg().contains('overlaps table')
	}
	// Compressed bytes that are not a zlib stream.
	mut broken := woff_test_header(sfnt_version_truetype, 1)
	woff_test_append_entry(mut broken, 'cmap', 64, 2, 3)
	broken << '\xff\xff'.bytes()
	if _ := woff_to_sfnt(broken) {
		assert false, 'a broken zlib stream must not unwrap'
	} else {
		assert err.msg().contains('failed to inflate')
	}
	// A stream that inflates to a different length than the header claims.
	short := zlib.compress([u8(1), 2, 3]) or { panic(err) }
	mut lying := woff_test_header(sfnt_version_truetype, 1)
	woff_test_append_entry(mut lying, 'cmap', 64, u32(short.len), 4)
	lying << short
	if _ := woff_to_sfnt(lying) {
		assert false, 'a length mismatch must not unwrap'
	} else {
		assert err.msg().contains('header says 4')
	}
}
