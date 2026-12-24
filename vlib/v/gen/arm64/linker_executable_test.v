module arm64

import os

// A linked Mach-O image is parsed back so the test asserts the fields a loader
// would read, not just that linking produced a file.

struct ImageSection {
	name   string
	addr   u64
	size   u64
	offset u32
	flags  u32
}

struct ImageSegment {
	name     string
	vmaddr   u64
	vmsize   u64
	fileoff  u64
	filesize u64
	sections []ImageSection
}

struct LinkedImage {
mut:
	segments     map[string]ImageSegment
	dylibs       []string
	entry_off    u64
	stack_size   u64
	codesig_off  u32
	codesig_size u32
	symoff       u32
	nsyms        u32
	stroff       u32
	strsize      u32
	bind_size    u32
}

fn image_u32(data []u8, off int) u32 {
	return u32(data[off]) | (u32(data[off + 1]) << 8) | (u32(data[off + 2]) << 16) | (u32(data[off + 3]) << 24)
}

fn image_u64(data []u8, off int) u64 {
	return u64(image_u32(data, off)) | (u64(image_u32(data, off + 4)) << 32)
}

fn parse_linked_image(data []u8) LinkedImage {
	mut image := LinkedImage{
		segments: map[string]ImageSegment{}
	}
	mut off := 32
	for _ in 0 .. image_u32(data, 16) {
		cmd := image_u32(data, off)
		size := int(image_u32(data, off + 4))
		match cmd {
			0x19 { // LC_SEGMENT_64
				mut sections := []ImageSection{}
				for s in 0 .. int(image_u32(data, off + 64)) {
					base := off + 72 + s * 80
					sections << ImageSection{
						name:   data[base..base + 16].bytestr().trim_right('\0')
						addr:   image_u64(data, base + 32)
						size:   image_u64(data, base + 40)
						offset: image_u32(data, base + 48)
						flags:  image_u32(data, base + 64)
					}
				}
				segment := ImageSegment{
					name:     data[off + 8..off + 24].bytestr().trim_right('\0')
					vmaddr:   image_u64(data, off + 24)
					vmsize:   image_u64(data, off + 32)
					fileoff:  image_u64(data, off + 40)
					filesize: image_u64(data, off + 48)
					sections: sections
				}
				image.segments[segment.name] = segment
			}
			0x80000028 { // LC_MAIN
				image.entry_off = image_u64(data, off + 8)
				image.stack_size = image_u64(data, off + 16)
			}
			0x1d { // LC_CODE_SIGNATURE
				image.codesig_off = image_u32(data, off + 8)
				image.codesig_size = image_u32(data, off + 12)
			}
			0x2 { // LC_SYMTAB
				image.symoff = image_u32(data, off + 8)
				image.nsyms = image_u32(data, off + 12)
				image.stroff = image_u32(data, off + 16)
				image.strsize = image_u32(data, off + 20)
			}
			0xc { // LC_LOAD_DYLIB
				name_off := int(image_u32(data, off + 8))
				mut end := off + name_off
				for data[end] != 0 {
					end++
				}
				image.dylibs << data[off + name_off..end].bytestr()
			}
			0x80000022 { // LC_DYLD_INFO_ONLY
				image.bind_size = image_u32(data, off + 20)
			}
			else {}
		}
		off += size
	}
	return image
}

// sample_program_object is a four-word program that calls an external function,
// addresses a string, and loads an external address through the GOT.
fn sample_program_object() &MachOObject {
	mut m := MachOObject.new()
	// 0: bl _exit      4: ret
	// 8: adrp x9, str  12: add x9, x9, #0
	// 16: adrp x10, _exit  20: ldr x10, [x10]
	// 24: adrp x11, _exit  28: ldr x11, [x11]
	m.text_data = [
		u8(0x00),
		0x00,
		0x00,
		0x94, // bl, filled in by a relocation
		0xC0,
		0x03,
		0x5F,
		0xD6, // ret
		0x09,
		0x00,
		0x00,
		0x90, // adrp x9, #0
		0x29,
		0x01,
		0x00,
		0x91, // add x9, x9, #0
		0x0A,
		0x00,
		0x00,
		0x90, // adrp x10, #0
		0x4A,
		0x01,
		0x40,
		0xF9, // ldr x10, [x10]
		0x0B,
		0x00,
		0x00,
		0x90, // adrp x11, #0
		0x6B,
		0x01,
		0x40,
		0xF9, // ldr x11, [x11]
	]
	m.str_data = 'hi\0'.bytes()
	m.data_data = []u8{len: 16}
	m.add_symbol('_main', 0, true, 1)
	// Section-relative values as gen_post_pass stores them: strings start
	// after the text, data after the aligned strings.
	string_sym := m.add_symbol('L_str', 32, false, 2)
	m.add_symbol('_counter', 40, true, 3)
	exit_sym := m.add_undefined('_exit')
	m.add_reloc(0, exit_sym, arm64_reloc_branch26, true)
	m.add_reloc(8, string_sym, arm64_reloc_page21, true)
	m.add_reloc(12, string_sym, arm64_reloc_pageoff12, false)
	m.add_reloc(16, exit_sym, arm64_reloc_page21, true)
	m.add_reloc(20, exit_sym, arm64_reloc_pageoff12, false)
	m.add_reloc(24, exit_sym, arm64_reloc_got_load_page21, true)
	m.add_reloc(28, exit_sym, arm64_reloc_got_load_pageoff12, false)
	return m
}

// decode_adrp returns the page displacement of an ADRP instruction.
fn decode_adrp(word u32) i64 {
	mut imm := (i64((word >> 5) & 0x7FFFF) << 2) | i64((word >> 29) & 0x3)
	if imm & (i64(1) << 20) != 0 {
		imm -= i64(1) << 21
	}
	return imm
}

// decode_imm12 returns the unsigned scaled offset of a load/store or ADD.
fn decode_imm12(word u32) u32 {
	return (word >> 10) & 0xFFF
}

// decode_branch26 returns the signed byte displacement of a B/BL.
fn decode_branch26(word u32) i64 {
	mut imm := i64(word & 0x3FFFFFF)
	if imm & (i64(1) << 25) != 0 {
		imm -= i64(1) << 26
	}
	return imm * 4
}

fn test_link_writes_a_mach_o_executable() {
	path := os.join_path(os.vtmp_dir(), 'arm64_link_${os.getpid()}')
	defer {
		os.rm(path) or {}
	}
	m := sample_program_object()
	mut l := Linker.new(m)
	l.link(path, '_main')
	data := os.read_bytes(path)!

	assert image_u32(data, 0) == 0xfeedfacf
	assert image_u32(data, 4) == u32(cpu_type_arm64)
	assert image_u32(data, 12) == u32(mh_execute)

	image := parse_linked_image(data)
	pagezero := image.segments['__PAGEZERO'] or { panic('missing __PAGEZERO') }
	text := image.segments['__TEXT'] or { panic('missing __TEXT') }
	data_seg := image.segments['__DATA'] or { panic('missing __DATA') }
	linkedit := image.segments['__LINKEDIT'] or { panic('missing __LINKEDIT') }

	// The segments are laid out one after another from the base address.
	assert pagezero.vmsize == u64(1) << 32
	assert text.vmaddr == base_addr
	assert data_seg.vmaddr == text.vmaddr + text.vmsize
	assert linkedit.fileoff == data_seg.fileoff + data_seg.filesize
	assert text.fileoff == 0

	// The entry point is the start of the program text.
	text_section := text.sections[0]
	assert text_section.name == '__text'
	assert text_section.size == u64(m.text_data.len)
	assert text_section.offset % 16 == 0
	assert image.entry_off == u64(text_section.offset)
	assert image.stack_size == u64(64) * 1024 * 1024
	assert text_section.flags == (s_attr_pure_instructions | s_attr_some_instructions)

	// One external C function gets one 12-byte stub and one 8-byte GOT slot.
	stubs := text.sections[1]
	assert stubs.name == '__stubs'
	assert stubs.size == 12
	got := data_seg.sections[1]
	assert got.name == '__got'
	assert got.size == 8

	entry := int(image.entry_off)
	// The first instruction is a BL to the stub, followed by the RET.
	assert (image_u32(data, entry) & 0xFC000000) == u32(0x94000000)
	assert text.vmaddr + u64(entry) + u64(decode_branch26(image_u32(data, entry))) == stubs.addr
	assert image_u32(data, entry + 4) == asm_ret()

	// The stub loads the GOT entry and branches through it.
	stub0 := image_u32(data, int(stubs.offset))
	stub1 := image_u32(data, int(stubs.offset) + 4)
	stub2 := image_u32(data, int(stubs.offset) + 8)
	assert (stub0 & 0x9F00001F) == u32(0x90000010) // adrp x16
	assert (stub1 & 0xFFC003FF) == u32(0xF9400210) // ldr x16, [x16, #imm]
	assert stub2 == u32(0xD61F0200) // br x16
	got_page := (text.vmaddr + u64(stubs.offset)) & ~u64(0xFFF) + (u64(decode_adrp(stub0)) << 12)
	assert got_page == (got.addr & ~u64(0xFFF))
	assert (u64(decode_imm12(stub1)) << 3) == (got.addr & 0xFFF)

	// ADRP + ADD of the string literal resolves to its linked address.
	string_addr := text_section.addr + 32
	pc := text.vmaddr + u64(entry) + 8
	string_page := (pc & ~u64(0xFFF)) + (u64(decode_adrp(image_u32(data, entry + 8))) << 12)
	assert string_page == (string_addr & ~u64(0xFFF))
	assert u64(decode_imm12(image_u32(data, entry + 12))) == (string_addr & 0xFFF)

	// ADRP + LDR of the GOT entry resolves there as well.
	got_pc := text.vmaddr + u64(entry) + 24
	got_load_page := (got_pc & ~u64(0xFFF)) + (u64(decode_adrp(image_u32(data, entry + 24))) << 12)
	assert got_load_page == (got.addr & ~u64(0xFFF))
	assert (u64(decode_imm12(image_u32(data, entry + 28))) << 3) == (got.addr & 0xFFF)

	// libSystem is always loaded, and the external symbol is bound lazily.
	assert image.dylibs[0] == '/usr/lib/libSystem.B.dylib'
	assert image.bind_size > 0
	// The internal symbol table names the entry function for debuggers.
	assert image.nsyms >= 1
	strtab := data[int(image.stroff)..int(image.stroff + image.strsize)].bytestr()
	assert strtab.contains('_main')

	// The ad-hoc code signature is the last thing in the file.
	assert image.codesig_size > 0
	assert int(image.codesig_off) + int(image.codesig_size) == data.len
	assert data[int(image.codesig_off)..int(image.codesig_off) + 4] == [u8(0xfa), 0xde, 0x0c, 0xc0]
}
