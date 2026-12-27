// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module macho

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

fn set_u32_be(mut b []u8, pos int, v u32) {
	assert pos + 4 <= b.len
	b[pos] = u8(v >> 24)
	b[pos + 1] = u8(v >> 16)
	b[pos + 2] = u8(v >> 8)
	b[pos + 3] = u8(v)
}

fn set_u64(mut b []u8, pos int, v u64) {
	set_u32(mut b, pos, u32(v))
	set_u32(mut b, pos + 4, u32(v >> 32))
}

fn put_name(mut b []u8, pos int, s string, max int) {
	assert s.len <= max
	for i, c in s {
		b[pos + i] = c
	}
}

fn align_4(n int) int {
	return (n + 3) & ~3
}

// build_macho64 builds a synthetic 64-bit executable image: one __TEXT segment
// with one section, a symbol table with two symbols, LC_UUID, LC_MAIN,
// LC_CODE_SIGNATURE and one LC_LOAD_DYLIB.
fn build_macho64() []u8 {
	dylib_name := '/usr/lib/libSystem.B.dylib'
	segment_size := 72 + 80
	symtab_size := 24
	uuid_size := 24
	main_size := 24
	code_sig_size := 16
	dylib_size := align_4(24 + dylib_name.len + 1)
	sizeofcmds := segment_size + symtab_size + uuid_size + main_size + code_sig_size +
		dylib_size
	symoff := 32 + sizeofcmds
	nsyms := 2
	stroff := symoff + nsyms * 16
	strtab := '\x00_main\x00start\x00'
	mut b := []u8{len: 0x400, init: 0}
	// Header.
	set_u32(mut b, 0, 0xfeedfacf)
	set_u32(mut b, 4, 0x01000007) // x86_64
	set_u32(mut b, 8, 3) // cpu subtype
	set_u32(mut b, 12, 2) // execute
	set_u32(mut b, 16, 6) // ncmds
	set_u32(mut b, 20, u32(sizeofcmds))
	set_u32(mut b, 24, 0x00200085) // flags
	// LC_SEGMENT_64.
	mut p := 32
	set_u32(mut b, p, 0x19)
	set_u32(mut b, p + 4, u32(segment_size))
	put_name(mut b, p + 8, '__TEXT', 16)
	set_u64(mut b, p + 24, 0x100000000) // vmaddr
	set_u64(mut b, p + 32, 0x1000) // vmsize
	set_u64(mut b, p + 40, 0) // fileoff
	set_u64(mut b, p + 48, 0x1000) // filesize
	set_u32(mut b, p + 56, 7) // maxprot
	set_u32(mut b, p + 60, 5) // initprot
	set_u32(mut b, p + 64, 1) // nsects
	section := p + 72
	put_name(mut b, section, '__text', 16)
	put_name(mut b, section + 16, '__TEXT', 16)
	set_u64(mut b, section + 32, 0x100000200) // addr
	set_u64(mut b, section + 40, 0x40) // size
	set_u32(mut b, section + 48, 0x200) // offset
	set_u32(mut b, section + 52, 4) // align
	set_u32(mut b, section + 64, 0x80000400) // flags
	p += segment_size
	// LC_SYMTAB.
	set_u32(mut b, p, 0x2)
	set_u32(mut b, p + 4, u32(symtab_size))
	set_u32(mut b, p + 8, u32(symoff))
	set_u32(mut b, p + 12, u32(nsyms))
	set_u32(mut b, p + 16, u32(stroff))
	set_u32(mut b, p + 20, u32(strtab.len))
	p += symtab_size
	// LC_UUID.
	set_u32(mut b, p, 0x1b)
	set_u32(mut b, p + 4, u32(uuid_size))
	for i in 0 .. 16 {
		b[p + 8 + i] = u8(i)
	}
	p += uuid_size
	// LC_MAIN.
	set_u32(mut b, p, 0x80000028)
	set_u32(mut b, p + 4, u32(main_size))
	set_u64(mut b, p + 8, 0x200)
	p += main_size
	// LC_CODE_SIGNATURE.
	set_u32(mut b, p, 0x1d)
	set_u32(mut b, p + 4, u32(code_sig_size))
	set_u32(mut b, p + 8, 0x300)
	set_u32(mut b, p + 12, 0x20)
	p += code_sig_size
	// LC_LOAD_DYLIB.
	set_u32(mut b, p, 0xc)
	set_u32(mut b, p + 4, u32(dylib_size))
	set_u32(mut b, p + 8, 24) // name offset, relative to the command
	put_name(mut b, p + 24, dylib_name, dylib_name.len + 1)
	// Symbol table: n_strx, n_type, n_sect, n_desc, n_value.
	set_u32(mut b, symoff, 1)
	b[symoff + 4] = 0x0f // N_SECT | N_EXT
	b[symoff + 5] = 1 // section index
	set_u64(mut b, symoff + 8, 0x100000200)
	set_u32(mut b, symoff + 16, 7)
	b[symoff + 20] = 0x0f
	b[symoff + 21] = 1
	set_u64(mut b, symoff + 24, 0x100000240)
	// String table.
	for i, c in strtab {
		b[stroff + i] = c
	}
	return b
}

// build_macho32 builds a synthetic 32-bit object file with one segment and one
// section.
fn build_macho32() []u8 {
	segment_size := 56 + 68
	mut b := []u8{len: 0x200, init: 0}
	set_u32(mut b, 0, 0xfeedface)
	set_u32(mut b, 4, 7) // x86
	set_u32(mut b, 8, 3)
	set_u32(mut b, 12, 1) // object
	set_u32(mut b, 16, 1) // ncmds
	set_u32(mut b, 20, u32(segment_size))
	mut p := 28
	set_u32(mut b, p, 0x1) // LC_SEGMENT
	set_u32(mut b, p + 4, u32(segment_size))
	put_name(mut b, p + 8, '__DATA', 16)
	set_u32(mut b, p + 24, 0x2000) // vmaddr
	set_u32(mut b, p + 28, 0x1000) // vmsize
	set_u32(mut b, p + 32, 0x100) // fileoff
	set_u32(mut b, p + 36, 0x100) // filesize
	set_u32(mut b, p + 40, 7)
	set_u32(mut b, p + 44, 3)
	set_u32(mut b, p + 48, 1) // nsects
	section := p + 56
	put_name(mut b, section, '__data', 16)
	put_name(mut b, section + 16, '__DATA', 16)
	set_u32(mut b, section + 32, 0x2100) // addr
	set_u32(mut b, section + 36, 0x10) // size
	set_u32(mut b, section + 40, 0x110) // offset
	return b
}

fn build_fat(a []u8, cpu_a u32, b []u8, cpu_b u32) []u8 {
	off_a := 0x1000
	off_b := off_a + ((a.len + 0xff) & ~0xff)
	mut f := []u8{len: off_b + b.len, init: 0}
	set_u32_be(mut f, 0, 0xcafebabe)
	set_u32_be(mut f, 4, 2)
	set_u32_be(mut f, 8, cpu_a)
	set_u32_be(mut f, 12, 3)
	set_u32_be(mut f, 16, u32(off_a))
	set_u32_be(mut f, 20, u32(a.len))
	set_u32_be(mut f, 24, 12)
	set_u32_be(mut f, 28, cpu_b)
	set_u32_be(mut f, 32, 0)
	set_u32_be(mut f, 36, u32(off_b))
	set_u32_be(mut f, 40, u32(b.len))
	set_u32_be(mut f, 44, 12)
	for i, c in a {
		f[off_a + i] = c
	}
	for i, c in b {
		f[off_b + i] = c
	}
	return f
}

fn thin_error(data []u8) string {
	f := parse_bytes(data) or { return err.msg() }
	_ = f
	return ''
}

fn fat_error(data []u8) string {
	ff := parse_fat_bytes(data) or { return err.msg() }
	_ = ff
	return ''
}

fn symbols_error(f &File) string {
	symbols := f.symbols() or { return err.msg() }
	_ = symbols
	return ''
}

fn test_parse_thin_64() {
	f := parse_bytes(build_macho64())!
	assert f.is_64bit
	assert f.cpu == .x86_64
	assert f.cpu_subtype == 3
	assert f.file_type == .execute
	assert f.flags == 0x00200085
	assert f.uuid == '00010203-0405-0607-0809-0a0b0c0d0e0f'
	assert f.entry_offset == 0x200
	assert f.code_signature.offset == 0x300
	assert f.code_signature.size == 0x20
	assert f.has_code_signature()
	assert !f.is_encrypted
	assert f.dylibs == ['/usr/lib/libSystem.B.dylib']
	assert f.segments.len == 1
	assert f.segments[0].name == '__TEXT'
	assert f.segments[0].vmaddr == 0x100000000
	assert f.segments[0].filesize == 0x1000
	assert f.segments[0].initprot == 5
	assert f.sections.len == 1
	assert f.sections[0].name == '__text'
	assert f.sections[0].segment == '__TEXT'
	assert f.sections[0].addr == 0x100000200
	assert f.sections[0].size == 0x40
	assert f.sections[0].offset == 0x200
	assert f.sections[0].flags == 0x80000400
}

fn test_symbols() {
	f := parse_bytes(build_macho64())!
	symbols := f.symbols()!
	assert symbols.len == 2
	assert symbols[0].name == '_main'
	assert symbols[0].typ == 0x0f
	assert symbols[0].sect == 1
	assert symbols[0].value == 0x100000200
	assert symbols[1].name == 'start'
	assert symbols[1].value == 0x100000240
}

fn test_parse_thin_32() {
	f := parse_bytes(build_macho32())!
	assert !f.is_64bit
	assert f.cpu == .x86
	assert f.file_type == .object
	assert f.segments.len == 1
	assert f.segments[0].name == '__DATA'
	assert f.segments[0].vmaddr == 0x2000
	assert f.segments[0].fileoff == 0x100
	assert f.sections.len == 1
	assert f.sections[0].name == '__data'
	assert f.sections[0].addr == 0x2100
	assert f.sections[0].offset == 0x110
	// No LC_SYMTAB, so there is nothing to read.
	assert symbols_error(f) == 'macho: no symbol table'
}

fn test_fat_binary() {
	fat := build_fat(build_macho64(), 0x01000007, build_macho32(), 12)
	ff := parse_fat_bytes(fat)!
	assert ff.arches.len == 2
	assert ff.arches[0].cpu == .x86_64
	assert ff.arches[0].align == 12
	assert ff.arches[1].cpu == .arm
	first := ff.file(0)!
	assert first.cpu == .x86_64
	assert first.is_64bit
	second := ff.file(1)!
	assert second.cpu == .x86
	assert !second.is_64bit
	if _ := ff.file(2) {
		assert false
	} else {
		assert err.msg() == 'macho: architecture index 2 out of range'
	}
}

fn test_rejects_malformed_images() {
	assert thin_error([]u8{}) == 'macho: truncated Mach-O header'
	assert thin_error([u8(`M`), `Z`]) == 'macho: truncated Mach-O header'

	mut bad_magic := build_macho64()
	set_u32(mut bad_magic, 0, 0x12345678)
	assert thin_error(bad_magic) == 'macho: bad magic, not a Mach-O file'

	mut big_endian := build_macho64()
	set_u32(mut big_endian, 0, 0xcffaedfe)
	assert thin_error(big_endian) == 'macho: only little-endian images are supported'

	fat := build_fat(build_macho64(), 0x01000007, build_macho32(), 12)
	assert thin_error(fat) == 'macho: fat binary, use parse_fat_bytes'

	mut oversized_cmd := build_macho64()
	set_u32(mut oversized_cmd, 32 + 4, 0xffffff00) // cmdsize of the first load command
	assert thin_error(oversized_cmd) == 'macho: load command exceeds the file'

	mut zero_cmd := build_macho64()
	set_u32(mut zero_cmd, 32 + 4, 0) // cmdsize of the first load command
	assert thin_error(zero_cmd) == 'macho: invalid load command size 0'

	mut bad_symtab := build_macho64()
	set_u32(mut bad_symtab, 32 + 152 + 8, 0x3ff) // symoff past the file
	f := parse_bytes(bad_symtab)!
	assert symbols_error(f) == 'macho: symbol table out of bounds'

	mut bad_fat := build_fat(build_macho64(), 0x01000007, build_macho32(), 12)
	set_u32_be(mut bad_fat, 20, 0x7fffffff) // slice size
	assert fat_error(bad_fat) == 'macho: fat architecture slice exceeds the file'

	assert fat_error([]u8{}) == 'macho: truncated fat header'
	assert fat_error(build_macho64()) == 'macho: not a fat Mach-O header'
}

// single_command_image builds a 64-bit Mach-O header with one load command.
fn single_command_image(cmd u32, cmd_size int) []u8 {
	mut b := []u8{len: 32 + cmd_size, init: 0}
	set_u32(mut b, 0, 0xfeedfacf)
	set_u32(mut b, 16, 1) // ncmds
	set_u32(mut b, 20, u32(cmd_size)) // sizeofcmds
	set_u32(mut b, 32, cmd)
	set_u32(mut b, 36, u32(cmd_size))
	return b
}

fn test_short_load_commands_are_rejected() {
	assert thin_error(single_command_image(0x1b, 8)) == 'macho: truncated LC_UUID'
	assert thin_error(single_command_image(0x2, 8)) == 'macho: truncated LC_SYMTAB'
	assert thin_error(single_command_image(0xc, 8)) == 'macho: truncated dylib command'
	assert thin_error(single_command_image(0x1d, 8)) == 'macho: truncated LC_CODE_SIGNATURE'
	assert thin_error(single_command_image(0x21, 16)) == 'macho: truncated encryption info command'
	assert thin_error(single_command_image(0x80000028, 12)) == 'macho: truncated LC_MAIN'
}

fn test_load_command_limits_ignore_trailing_file_bytes() {
	mut main_cmd := single_command_image(0x80000028, 16)
	main_cmd << []u8{len: 8}
	assert thin_error(main_cmd) == 'macho: truncated LC_MAIN'
	mut encrypted := single_command_image(0x2c, 20)
	encrypted << []u8{len: 4}
	assert thin_error(encrypted) == 'macho: truncated encryption info command'
	mut dylib := single_command_image(0xc, 16)
	dylib << []u8{len: 16}
	set_u32(mut dylib, 40, 12)
	assert thin_error(dylib) == 'macho: truncated dylib command'
	mut header_name := single_command_image(0xd, 32)
	set_u32(mut header_name, 40, 20)
	assert thin_error(header_name) == 'macho: dylib name overlaps command header'
}

fn test_encryption_info_sizes() {
	mut info := single_command_image(0x21, 20)
	set_u32(mut info, 48, 1)
	assert parse_bytes(info)!.is_encrypted
	mut info64 := single_command_image(0x2c, 24)
	set_u32(mut info64, 48, 1)
	assert parse_bytes(info64)!.is_encrypted
}

fn test_id_dylib_is_not_a_dependency() {
	mut b := build_macho64()
	// The fixture's last load command is LC_LOAD_DYLIB: the segment, symtab,
	// uuid, main and code signature commands precede it.
	dylib := 32 + (72 + 80) + 24 + 24 + 24 + 16
	set_u32(mut b, dylib, 0xd)
	f := parse_bytes(b)!
	assert f.dylibs.len == 0
	assert f.id_dylib == '/usr/lib/libSystem.B.dylib'
}

fn test_lazy_dylib_is_a_dependency() ! {
	mut image := single_command_image(0x20, 40)
	set_u32(mut image, 40, 24)
	put_name(mut image, 56, 'lazy.dylib', 16)
	f := parse_bytes(image)!
	assert f.dylibs == ['lazy.dylib']
	assert f.id_dylib == ''
}
