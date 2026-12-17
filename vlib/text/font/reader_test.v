module font

// Reader is the bounds-checked big-endian view every table parser reads
// through, so its clamping and sign handling are tested directly rather
// than only through whichever table happens to use each width.

fn test_reader_unsigned_widths() {
	data := [u8(0x12), 0x34, 0x56, 0x78, 0x9a, 0xbc, 0xde, 0xf0]
	r := new_reader(data)
	assert r.len() == 8
	assert r.u8_at(0) == 0x12
	assert r.u8_at(7) == 0xf0
	assert r.u16_at(0) == 0x1234
	assert r.u16_at(2) == 0x5678
	assert r.u24_at(0) == 0x123456
	assert r.u24_at(4) == 0x9abcde
	assert r.u32_at(0) == 0x12345678
	assert r.u32_at(4) == 0x9abcdef0
	assert r.u64_at(0) == 0x123456789abcdef0
}

fn test_reader_signed_widths() {
	data := [u8(0xff), 0xff, 0x80, 0x00, 0x7f, 0xff, 0xff, 0xff]
	r := new_reader(data)
	assert r.i16_at(0) == -1
	assert r.i16_at(2) == -32768
	assert r.i16_at(4) == 32767
	assert r.i32_at(0) == -32768 // 0xffff8000
	assert r.i32_at(2) == -2147450881 // 0x80007fff
	assert r.i32_at(4) == 2147483647
}

fn test_reader_reads_past_the_end_are_zero() {
	r := new_reader([u8(1), 2, 3])
	assert r.u8_at(-1) == 0
	assert r.u8_at(3) == 0
	assert r.u16_at(2) == 0
	assert r.u24_at(1) == 0
	assert r.u32_at(0) == 0
	assert r.u64_at(0) == 0
	assert r.i16_at(2) == 0
	assert r.i32_at(0) == 0
}

fn test_reader_has_reports_full_extents() {
	r := new_reader([u8(1), 2, 3, 4])
	assert r.has(0, 4)
	assert r.has(4, 0)
	assert r.has(2, 2)
	assert !r.has(0, 5)
	assert !r.has(3, 2)
	assert !r.has(-1, 1)
	assert !r.has(1, -1)
}

fn test_reader_tag_at_keeps_printable_bytes_only() {
	r := new_reader([u8(`G`), `S`, `U`, `B`, 0x00, 0xff])
	assert r.tag_at(0) == 'GSUB'
	assert r.tag_at(4) == '....'
	assert r.tag_at(5) == '....'
	assert r.tag_at(100) == '....'
}

fn test_imin_and_imax() {
	assert imin(3, 5) == 3
	assert imin(-1, 2) == -1
	assert imin(4, 4) == 4
	assert imax(3, 5) == 5
	assert imax(-1, -2) == -1
	assert imax(4, 4) == 4
}
