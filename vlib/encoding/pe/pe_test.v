// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module pe

const pe_offset = 0x40

fn set_u16(mut b []u8, pos int, v u16) {
	assert pos + 2 <= b.len
	b[pos] = u8(v)
	b[pos + 1] = u8(v >> 8)
}

fn set_u32(mut b []u8, pos int, v u32) {
	assert pos + 4 <= b.len
	b[pos] = u8(v)
	b[pos + 1] = u8(v >> 8)
	b[pos + 2] = u8(v >> 16)
	b[pos + 3] = u8(v >> 24)
}

fn set_u64(mut b []u8, pos int, v u64) {
	set_u32(mut b, pos, u32(v))
	set_u32(mut b, pos + 4, u32(v >> 32))
}

fn set_section_name(mut b []u8, pos int, name string) {
	assert name.len <= 8
	for i, c in name {
		b[pos + i] = c
	}
}

// minimal_pe builds a small but structurally valid PE image in memory: a DOS
// stub, one PE32 or PE32+ optional header with all 16 data directories, and two
// sections (.text and .rdata). Offsets are computed from the format, not
// duplicated as magic numbers, except where the format itself fixes them.
fn minimal_pe(is_64 bool) []u8 {
	mut b := []u8{len: 0x600, init: 0}
	optional_size := if is_64 { 112 + 16 * 8 } else { 96 + 16 * 8 }
	// DOS header.
	b[0] = `M`
	b[1] = `Z`
	set_u32(mut b, 0x3c, pe_offset)
	// PE signature.
	b[pe_offset] = `P`
	b[pe_offset + 1] = `E`
	// COFF file header.
	set_u16(mut b, pe_offset + 4, if is_64 { u16(0x8664) } else { u16(0x014c) })
	set_u16(mut b, pe_offset + 6, 2) // number of sections
	set_u32(mut b, pe_offset + 8, 0x12345678) // timestamp
	set_u16(mut b, pe_offset + 20, u16(optional_size))
	set_u16(mut b, pe_offset + 22, 0x0022) // executable image | large address aware
	// Optional header. Fields from offset 40 on share their offsets between
	// PE32 and PE32+.
	opt := pe_offset + 24
	set_u16(mut b, opt, if is_64 { u16(0x20b) } else { u16(0x10b) })
	set_u32(mut b, opt + 16, 0x1000) // entry point
	if is_64 {
		set_u64(mut b, opt + 24, 0x140000000)
	} else {
		set_u32(mut b, opt + 28, 0x400000)
	}
	set_u32(mut b, opt + 32, 0x1000) // section alignment
	set_u32(mut b, opt + 36, 0x200) // file alignment
	set_u32(mut b, opt + 56, 0x2000) // size of image
	set_u32(mut b, opt + 60, 0x200) // size of headers
	set_u16(mut b, opt + 68, 3) // windows_cui
	set_u16(mut b, opt + 70, 0x0140) // aslr | nx
	dirs := opt + if is_64 { 112 } else { 96 }
	set_u32(mut b, opt + if is_64 { 108 } else { 92 }, 16) // number of directories
	set_u32(mut b, dirs + 1 * 8, 0x1100) // import table RVA
	set_u32(mut b, dirs + 1 * 8 + 4, 0x28)
	set_u32(mut b, dirs + 4 * 8, 0x500) // certificate table file offset
	set_u32(mut b, dirs + 4 * 8 + 4, 0x10)
	// Section table.
	sections := opt + optional_size
	set_section_name(mut b, sections, '.text')
	set_u32(mut b, sections + 8, 0x100) // virtual size
	set_u32(mut b, sections + 12, 0x1000) // virtual address
	set_u32(mut b, sections + 16, 0x100) // raw size
	set_u32(mut b, sections + 20, 0x200) // raw offset
	set_u32(mut b, sections + 36, 0x60000020) // code | execute | read
	second := sections + 40
	set_section_name(mut b, second, '.rdata')
	set_u32(mut b, second + 8, 0x100) // virtual size larger than raw size
	set_u32(mut b, second + 12, 0x1100)
	set_u32(mut b, second + 16, 0x80)
	set_u32(mut b, second + 20, 0x400)
	set_u32(mut b, second + 36, 0x40000040) // initialized data | read
	return b
}

fn test_parse_pe32_plus() {
	f := parse_bytes(minimal_pe(true))!
	assert f.machine == .amd64
	assert f.is_64bit
	assert f.entry_point == 0x1000
	assert f.image_base == 0x140000000
	assert f.subsystem == .windows_cui
	assert f.section_alignment == 0x1000
	assert f.file_alignment == 0x200
	assert f.size_of_image == 0x2000
	assert f.timestamp == 0x12345678
	assert f.is_executable()
	assert !f.is_dll()
	assert f.supports_aslr()
	assert f.supports_nx()
	assert f.sections.len == 2
	assert f.sections[0].name == '.text'
	assert f.sections[0].virtual_address == 0x1000
	assert f.sections[0].raw_offset == 0x200
	assert f.sections[1].name == '.rdata'
	assert f.directories.len == 16
}

fn test_parse_pe32() {
	f := parse_bytes(minimal_pe(false))!
	assert f.machine == .i386
	assert !f.is_64bit
	assert f.image_base == 0x400000
	assert f.entry_point == 0x1000
	assert f.directories.len == 16
}

fn rva_error(f &File, rva u32) string {
	offset := f.rva_to_offset(rva) or { return err.msg() }
	_ = offset
	return ''
}

fn test_rva_to_offset() {
	f := parse_bytes(minimal_pe(true))!
	// Inside .text.
	assert f.rva_to_offset(0x1000)! == 0x200
	assert f.rva_to_offset(0x10ff)! == 0x2ff
	// Inside .rdata.
	assert f.rva_to_offset(0x1100)! == 0x400
	assert f.rva_to_offset(0x1150)! == 0x450
	// In the headers, which are mapped 1:1 below size_of_headers.
	assert f.rva_to_offset(0x100)! == 0x100
	// In a section but past its file-backed data.
	assert rva_error(f, 0x11f0) == 'pe: rva 4592 is not backed by file data'
	// Not mapped at all.
	assert rva_error(f, 0x2000) == 'pe: rva 8192 is not inside any section'
}

fn test_rva_to_offset_checks_input_length() {
	for is_64 in [false, true] {
		data := minimal_pe(is_64)
		// Both sections are described, but the file ends in the header padding.
		headers := parse_bytes(data[..0x1c0])!
		assert headers.rva_to_offset(0x1bf)! == 0x1bf
		assert rva_error(headers, 0x1c0) == 'pe: rva 448 is not backed by file data'
		assert rva_error(headers, 0x1000) == 'pe: rva 4096 is not backed by file data'

		// A partial section maps only the bytes that are present.
		partial := parse_bytes(data[..0x280])!
		assert partial.rva_to_offset(0x107f)! == 0x27f
		assert rva_error(partial, 0x1080) == 'pe: rva 4224 is not backed by file data'
	}
}

fn test_rva_to_offset_does_not_wrap_raw_offset() {
	mut data := minimal_pe(true)
	first_section := pe_offset + 24 + 112 + 16 * 8
	set_u32(mut data, first_section + 20, 0xffffffff)
	f := parse_bytes(data)!
	assert rva_error(f, 0x1001) == 'pe: rva 4097 is not backed by file data'
}

fn test_section_and_directory_lookup() {
	f := parse_bytes(minimal_pe(true))!
	assert f.section_for_rva(0x1100)?.name == '.rdata'
	assert f.section_for_rva(0x2000) == none
	assert f.directory(.import_table)?.address == 0x1100
	assert f.directory(.import_table)?.size == 0x28
	assert f.directory(.certificate_table)?.address == 0x500
	assert f.directory(.debug) == none
}

fn test_global_ptr_directory_is_address_only() {
	mut b := minimal_pe(true)
	dirs := pe_offset + 24 + 112
	set_u32(mut b, dirs + 8 * 8, 0x1000) // Global Ptr address
	set_u32(mut b, dirs + 8 * 8 + 4, 0) // the spec mandates a zero size
	f := parse_bytes(b)!
	assert f.directory(.global_ptr)?.address == 0x1000
}

fn test_directory_count_is_clamped_before_conversion() {
	mut b := minimal_pe(true)
	set_u32(mut b, pe_offset + 24 + 108, 0xffffffff)
	// Clamped to 16 in u32, the directories still fit the optional header.
	f := parse_bytes(b)!
	assert f.directories.len == 16
}

fn test_non_executable_image() {
	mut b := minimal_pe(true)
	set_u16(mut b, pe_offset + 22, 0x0020) // large address aware only
	f := parse_bytes(b)!
	assert !f.is_dll()
	assert !f.is_executable()
}

fn test_dll_flag() {
	mut b := minimal_pe(true)
	set_u16(mut b, pe_offset + 22, 0x2022) // dll | executable image | large address aware
	f := parse_bytes(b)!
	assert f.is_dll()
	assert !f.is_executable()
}

fn parse_error(data []u8) string {
	f := parse_bytes(data) or { return err.msg() }
	_ = f
	return ''
}

fn test_rejects_malformed_images() {
	assert parse_error([]u8{}) == 'pe: not a PE image (missing MZ header)'
	mut short := []u8{len: 0x20, init: 0}
	short[0] = `M`
	short[1] = `Z`
	assert parse_error(short) == 'pe: not a PE image (missing MZ header)'

	mut bad_offset := minimal_pe(true)
	set_u32(mut bad_offset, 0x3c, 0x10000)
	assert parse_error(bad_offset) == 'pe: invalid PE header offset'

	mut bad_signature := minimal_pe(true)
	bad_signature[pe_offset] = `X`
	assert parse_error(bad_signature) == 'pe: not a PE image (missing PE signature)'

	mut bad_optional_size := minimal_pe(true)
	set_u16(mut bad_optional_size, pe_offset + 20, 0)
	assert parse_error(bad_optional_size) == 'pe: invalid optional header size'

	mut bad_magic := minimal_pe(true)
	set_u16(mut bad_magic, pe_offset + 24, 0x999)
	assert parse_error(bad_magic) == 'pe: unknown optional header magic 0x0999'

	mut short_optional := minimal_pe(true)
	set_u16(mut short_optional, pe_offset + 20, 200) // too short for 16 directories
	assert parse_error(short_optional) == 'pe: data directories exceed the optional header'

	truncated_sections := minimal_pe(true)[..0x150]
	assert parse_error(truncated_sections) == 'pe: section table exceeds the file'
}

fn test_section_with_zero_virtual_size_uses_raw_size() {
	for is_64 in [false, true] {
		mut data := minimal_pe(is_64)
		second := pe_offset + 24 + int(read_u16(data, pe_offset + 20)!) + 40
		set_u32(mut data, second + 8, 0)
		f := parse_bytes(data)!
		assert f.sections[1].virtual_size == 0
		assert f.section_for_rva(0x1100)?.name == '.rdata'
		assert f.rva_to_offset(0x117f)! == 0x47f
		assert f.section_for_rva(0x1180) == none
	}
}
