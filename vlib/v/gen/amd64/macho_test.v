module amd64

import os
import v.gen.elf

fn read_u32_le_macho(b []u8, off int) u32 {
	return u32(b[off]) | (u32(b[off + 1]) << 8) | (u32(b[off + 2]) << 16) | (u32(b[off + 3]) << 24)
}

fn read_u64_le_macho(b []u8, off int) u64 {
	return u64(read_u32_le_macho(b, off)) | (u64(read_u32_le_macho(b, off + 4)) << 32)
}

fn cstr_at(b []u8, off int) string {
	mut end := off
	for b[end] != 0 {
		end++
	}
	return b[off..end].bytestr()
}

// write_macho_from_elf must remap ELF symbol indexes (the ELF null entry is
// dropped) and rebase section-relative ELF values to Mach-O section addresses:
// __cstring starts at text_len and __data at text_len + cstring_len.
fn test_macho_from_elf_remaps_symbols_and_rebases_values() {
	mut e := elf.ElfObject.new(elf.em_x86_64)
	e.text_data = []u8{len: 16, init: 0x90}
	e.rodata = [u8(`h`), `i`]
	e.data_data = [u8(1), 2, 3, 4]
	e.add_symbol('text_fn', 0, true, 1)
	e.add_symbol('message', 0, false, 3)
	e.add_symbol('counter', 0, false, 2)
	ext := e.add_undefined('ext_fn')
	e.add_text_reloc(4, ext, 4, -4) // R_X86_64_PLT32

	path := os.join_path(os.temp_dir(), 'macho_remap_test.o')
	write_macho_from_elf(e, path)
	data := os.read_bytes(path) or { panic(err) }

	// Scan load commands for LC_SYMTAB (0x2).
	ncmds := read_u32_le_macho(data, 16)
	mut off := 32
	mut symoff := -1
	mut nsyms := -1
	mut stroff := -1
	for _ in 0 .. ncmds {
		cmd := read_u32_le_macho(data, off)
		cmdsize := read_u32_le_macho(data, off + 4)
		if cmd == 0x2 {
			symoff = int(read_u32_le_macho(data, off + 8))
			nsyms = int(read_u32_le_macho(data, off + 12))
			stroff = int(read_u32_le_macho(data, off + 16))
		}
		off += int(cmdsize)
	}
	assert symoff > 0
	assert nsyms == 4
	assert stroff > 0

	// nlist_64 entries are 16 bytes: strx, type, sect, desc, value.
	mut names := []string{}
	mut sects := []u8{}
	mut values := []u64{}
	mut types := []u8{}
	for i in 0 .. nsyms {
		base := symoff + i * 16
		strx := read_u32_le_macho(data, base)
		types << data[base + 4]
		sects << data[base + 5]
		values << read_u64_le_macho(data, base + 8)
		names << cstr_at(data, stroff + int(strx))
	}
	assert names == ['_text_fn', '_message', '_counter', '_ext_fn']
	assert sects == [u8(1), 2, 3, 0]
	assert values[0] == 0
	assert values[1] == 16, 'rodata symbol must be rebased to __cstring address'
	assert values[2] == 18, 'data symbol must be rebased to __data address'
	assert types[3] == 0x01

	// Relocations live in the __text section header (first section_64 after
	// the 72-byte LC_SEGMENT_64 body): reloff at +56, nreloc at +60.
	sect0 := 32 + 72
	reloff := int(read_u32_le_macho(data, sect0 + 56))
	nreloc := int(read_u32_le_macho(data, sect0 + 60))
	assert nreloc == 1
	r_addr := read_u32_le_macho(data, reloff)
	r_info := read_u32_le_macho(data, reloff + 4)
	assert r_addr == 4
	assert r_info & 0xffffff == 3, 'relocation must reference the remapped Mach-O index'
	assert r_info & (1 << 24) != 0 // pcrel
	assert r_info & (1 << 27) != 0 // extern
	assert r_info >> 28 == 2 // x86_64_reloc_branch for PLT32
}
