// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

// Module macho parses Mach-O images (executables, dylibs, bundles, object files
// and fat binaries): the header, load commands, segments, sections and symbol
// table. It never loads or executes an image.
module macho

import os

// Cpu names a Mach-O CPU type. Discriminants are the raw cpu_type_t values.
pub enum Cpu {
	unknown = 0
	x86     = 7
	x86_64  = 0x01000007
	arm     = 12
	arm64   = 0x0100000C
	ppc     = 18
	ppc64   = 0x01000012
}

// cpu_from_value maps a cpu_type_t value.
fn cpu_from_value(v u32) Cpu {
	match v {
		7 { return .x86 }
		0x01000007 { return .x86_64 }
		12 { return .arm }
		0x0100000C { return .arm64 }
		18 { return .ppc }
		0x01000012 { return .ppc64 }
		else { return .unknown }
	}
}

// FileType names the kind of Mach-O image.
pub enum FileType {
	unknown     = 0
	object      = 1
	execute     = 2
	fvmlib      = 3
	core        = 4
	preload     = 5
	dylib       = 6
	dylinker    = 7
	bundle      = 8
	dylib_stub  = 9
	dsym        = 10
	kext_bundle = 11
	fileset     = 12
}

// file_type_from_value maps a filetype_t value.
fn file_type_from_value(v u32) FileType {
	match v {
		1 { return .object }
		2 { return .execute }
		3 { return .fvmlib }
		4 { return .core }
		5 { return .preload }
		6 { return .dylib }
		7 { return .dylinker }
		8 { return .bundle }
		9 { return .dylib_stub }
		10 { return .dsym }
		11 { return .kext_bundle }
		12 { return .fileset }
		else { return .unknown }
	}
}

// Segment is one LC_SEGMENT/LC_SEGMENT_64 entry.
pub struct Segment {
pub:
	name     string
	vmaddr   u64
	vmsize   u64
	fileoff  u64
	filesize u64
	maxprot  u32
	initprot u32
}

// Section is one section of a segment.
pub struct Section {
pub:
	name    string
	segment string
	addr    u64
	size    u64
	offset  u32
	flags   u32
}

// Symbol is one nlist entry with its name resolved through the string table.
pub struct Symbol {
pub:
	name  string
	typ   u8
	sect  u8
	desc  u16
	value u64
}

// DataRange is a file offset and size, used for linkedit data such as the
// code signature.
pub struct DataRange {
pub:
	offset u32
	size   u32
}

// File is a parsed Mach-O image. Sections are flattened in segment order.
pub struct File {
mut:
	data          []u8
	symtab_offset u32
	symtab_count  u32
	strtab_offset u32
	strtab_size   u32
pub:
	is_64bit    bool
	cpu         Cpu
	cpu_subtype u32
	file_type   FileType
	flags       u32
pub mut:
	entry_offset   u64
	uuid           string
	id_dylib       string // LC_ID_DYLIB: the image's own install name
	segments       []Segment
	sections       []Section
	dylibs         []string // dependencies, including lazy loads
	code_signature DataRange
	is_encrypted   bool
}

// has_code_signature reports whether the image carries a code signature.
pub fn (f &File) has_code_signature() bool {
	return f.code_signature.size > 0
}

// parse_file reads and parses the thin Mach-O file at `path`.
pub fn parse_file(path string) !&File {
	return parse_bytes(os.read_bytes(path)!)
}

// parse_bytes parses one thin Mach-O image. It rejects fat binaries with a
// clear error: use parse_fat_bytes for those.
pub fn parse_bytes(data []u8) !&File {
	if data.len < 28 {
		return error('macho: truncated Mach-O header')
	}
	magic := read_u32(data, 0)!
	is_64bit := match magic {
		0xfeedfacf { true }
		0xfeedface { false }
		0xcafebabe, 0xbebafeca { return error('macho: fat binary, use parse_fat_bytes') }
		0xcefaedfe, 0xcffaedfe { return error('macho: only little-endian images are supported') }
		else { return error('macho: bad magic, not a Mach-O file') }
	}
	header_size := if is_64bit { 32 } else { 28 }
	if data.len < header_size {
		return error('macho: truncated Mach-O header')
	}
	ncmds := read_u32(data, 16)!
	sizeofcmds := read_u32(data, 20)!
	if u64(header_size) + u64(sizeofcmds) > u64(data.len) {
		return error('macho: load commands exceed the file')
	}
	mut f := &File{
		data:        data.clone()
		is_64bit:    is_64bit
		cpu:         cpu_from_value(read_u32(data, 4)!)
		cpu_subtype: read_u32(data, 8)!
		file_type:   file_type_from_value(read_u32(data, 12)!)
		flags:       read_u32(data, 24)!
	}
	f.parse_load_commands(ncmds, header_size, int(sizeofcmds))!
	return f
}

fn (mut f File) parse_load_commands(ncmds u32, header_size int, sizeofcmds int) ! {
	commands_end := header_size + sizeofcmds
	mut pos := header_size
	for _ in 0 .. ncmds {
		if pos + 8 > commands_end {
			return error('macho: truncated load command')
		}
		cmd := read_u32(f.data, pos)!
		cmd_size := read_u32(f.data, pos + 4)!
		if cmd_size < 8 || cmd_size % 4 != 0 {
			return error('macho: invalid load command size ${cmd_size}')
		}
		if u64(pos) + u64(cmd_size) > u64(commands_end) {
			return error('macho: load command exceeds the file')
		}
		match cmd {
			0x1 { f.parse_segment(pos, int(cmd_size), false)! }
			0x19 { f.parse_segment(pos, int(cmd_size), true)! }
			0x2 { f.parse_symtab(pos, int(cmd_size))! }
			0x1b { f.parse_uuid(pos, int(cmd_size))! }
			0x1d {
				if cmd_size < 16 {
					return error('macho: truncated LC_CODE_SIGNATURE')
				}
				f.code_signature = DataRange{
					offset: read_u32(f.data, pos + 8)!
					size:   read_u32(f.data, pos + 12)!
				}
			}
			0x21, 0x2c {
				if cmd_size < 20 || (cmd == 0x2c && cmd_size < 24) {
					return error('macho: truncated encryption info command')
				}
				f.is_encrypted = read_u32(f.data, pos + 16)! != 0
			}
			0x80000028 {
				if cmd_size < 24 {
					return error('macho: truncated LC_MAIN')
				}
				f.entry_offset = read_u64(f.data, pos + 8)!
			}
			0xc, 0x20, 0x80000018, 0x8000001f, 0x80000023 {
				f.dylibs << f.dylib_name(pos, int(cmd_size))!
			}
			0xd {
				// LC_ID_DYLIB is the image's own install name, not a dependency.
				f.id_dylib = f.dylib_name(pos, int(cmd_size))!
			}
			else {}
		}
		pos += int(cmd_size)
	}
}

fn (mut f File) parse_segment(pos int, cmd_size int, is_64bit bool) ! {
	header := if is_64bit { 72 } else { 56 }
	section_size := if is_64bit { 80 } else { 68 }
	if cmd_size < header {
		return error('macho: truncated segment command')
	}
	name := fixed_string(f.data, pos + 8, 16)
	nsects := read_u32(f.data, pos + if is_64bit { 64 } else { 48 })!
	if u64(header) + u64(nsects) * u64(section_size) > u64(cmd_size) {
		return error('macho: segment sections exceed the load command')
	}
	f.segments << Segment{
		name:     name
		vmaddr:   read_word(f.data, pos + 24, is_64bit)!
		vmsize:   read_word(f.data, pos + if is_64bit { 32 } else { 28 }, is_64bit)!
		fileoff:  read_word(f.data, pos + if is_64bit { 40 } else { 32 }, is_64bit)!
		filesize: read_word(f.data, pos + if is_64bit { 48 } else { 36 }, is_64bit)!
		maxprot:  read_u32(f.data, pos + if is_64bit { 56 } else { 40 })!
		initprot: read_u32(f.data, pos + if is_64bit { 60 } else { 44 })!
	}
	for i in 0 .. int(nsects) {
		base := pos + header + i * section_size
		f.sections << Section{
			name:    fixed_string(f.data, base, 16)
			segment: fixed_string(f.data, base + 16, 16)
			addr:    read_word(f.data, base + 32, is_64bit)!
			size:    read_word(f.data, base + if is_64bit { 40 } else { 36 }, is_64bit)!
			offset:  read_u32(f.data, base + if is_64bit { 48 } else { 40 })!
			flags:   read_u32(f.data, base + if is_64bit { 64 } else { 56 })!
		}
	}
}

fn (mut f File) parse_symtab(pos int, cmd_size int) ! {
	if cmd_size < 24 {
		return error('macho: truncated LC_SYMTAB')
	}
	f.symtab_offset = read_u32(f.data, pos + 8)!
	f.symtab_count = read_u32(f.data, pos + 12)!
	f.strtab_offset = read_u32(f.data, pos + 16)!
	f.strtab_size = read_u32(f.data, pos + 20)!
}

fn (mut f File) parse_uuid(pos int, cmd_size int) ! {
	if cmd_size < 24 || pos + 24 > f.data.len {
		return error('macho: truncated LC_UUID')
	}
	raw := f.data[pos + 8..pos + 24].hex()
	f.uuid = '${raw[0..8]}-${raw[8..12]}-${raw[12..16]}-${raw[16..20]}-${raw[20..32]}'
}

fn (mut f File) dylib_name(pos int, cmd_size int) !string {
	if cmd_size < 24 {
		return error('macho: truncated dylib command')
	}
	name_offset := read_u32(f.data, pos + 8)!
	if name_offset < 24 {
		return error('macho: dylib name overlaps command header')
	}
	return lc_string(f.data, pos, cmd_size, name_offset)!
}

// symbols reads the symbol table and resolves names through the string table.
pub fn (f &File) symbols() ![]Symbol {
	if f.symtab_count == 0 || f.strtab_size == 0 {
		return error('macho: no symbol table')
	}
	entry_size := if f.is_64bit { 16 } else { 12 }
	if u64(f.symtab_offset) + u64(f.symtab_count) * u64(entry_size) > u64(f.data.len) {
		return error('macho: symbol table out of bounds')
	}
	if u64(f.strtab_offset) + u64(f.strtab_size) > u64(f.data.len) {
		return error('macho: string table out of bounds')
	}
	strtab := f.data[f.strtab_offset..f.strtab_offset + f.strtab_size]
	mut out := []Symbol{cap: f.symtab_count}
	for i in 0 .. int(f.symtab_count) {
		base := int(f.symtab_offset) + i * entry_size
		name_offset := read_u32(f.data, base)!
		out << Symbol{
			name:  cstring(strtab, name_offset)!
			typ:   f.data[base + 4]
			sect:  f.data[base + 5]
			desc:  read_u16(f.data, base + 6)!
			value: read_word(f.data, base + 8, f.is_64bit)!
		}
	}
	return out
}

// FatArch describes one slice of a fat binary, as listed in its header.
pub struct FatArch {
pub:
	cpu         Cpu
	cpu_subtype u32
	offset      u32
	size        u32
	align       u32
}

// FatFile is a parsed universal (fat) binary: a list of slices over one buffer.
pub struct FatFile {
	data []u8
pub:
	arches []FatArch
}

// parse_fat_file reads and parses the fat binary at `path`.
pub fn parse_fat_file(path string) !&FatFile {
	return parse_fat_bytes(os.read_bytes(path)!)
}

// parse_fat_bytes parses a fat Mach-O header. The header is always big-endian;
// the slices it points at are ordinary thin images. 64-bit fat headers are not
// supported.
pub fn parse_fat_bytes(data []u8) !&FatFile {
	if data.len < 8 {
		return error('macho: truncated fat header')
	}
	magic := read_u32_be(data, 0)!
	if magic == 0xcafebabf {
		return error('macho: 64-bit fat headers are not supported')
	}
	if magic != 0xcafebabe {
		return error('macho: not a fat Mach-O header')
	}
	count := read_u32_be(data, 4)!
	if count == 0 {
		return error('macho: fat binary with no architectures')
	}
	if count > 64 {
		return error('macho: unreasonable fat architecture count ${count}')
	}
	if u64(8) + u64(count) * 20 > u64(data.len) {
		return error('macho: fat architecture table exceeds the file')
	}
	mut arches := []FatArch{cap: count}
	for i in 0 .. int(count) {
		base := 8 + i * 20
		offset := read_u32_be(data, base + 8)!
		size := read_u32_be(data, base + 12)!
		if u64(offset) + u64(size) > u64(data.len) {
			return error('macho: fat architecture slice exceeds the file')
		}
		arches << FatArch{
			cpu:         cpu_from_value(read_u32_be(data, base)!)
			cpu_subtype: read_u32_be(data, base + 4)!
			offset:      offset
			size:        size
			align:       read_u32_be(data, base + 16)!
		}
	}
	return &FatFile{
		data:   data.clone()
		arches: arches
	}
}

// file parses the slice at `index`.
pub fn (ff &FatFile) file(index int) !&File {
	if index < 0 || index >= ff.arches.len {
		return error('macho: architecture index ${index} out of range')
	}
	arch := ff.arches[index]
	return parse_bytes(ff.data[arch.offset..arch.offset + arch.size])
}

fn fixed_string(data []u8, pos int, max int) string {
	mut end := pos
	for end < pos + max && end < data.len && data[end] != 0 {
		end++
	}
	return data[pos..end].bytestr()
}

fn lc_string(data []u8, cmd_pos int, cmd_size int, str_offset u32) !string {
	if str_offset >= u32(cmd_size) {
		return error('macho: load command string offset out of bounds')
	}
	start := cmd_pos + int(str_offset)
	mut end := start
	for end < cmd_pos + cmd_size && data[end] != 0 {
		end++
	}
	return data[start..end].bytestr()
}

fn cstring(data []u8, offset u32) !string {
	if offset >= u32(data.len) {
		return error('macho: string table offset out of bounds')
	}
	start := int(offset)
	mut end := start
	for end < data.len && data[end] != 0 {
		end++
	}
	return data[start..end].bytestr()
}

fn read_u16(data []u8, pos int) !u16 {
	if pos < 0 || pos + 2 > data.len {
		return error('macho: unexpected end of data')
	}
	return u16(data[pos]) | u16(data[pos + 1]) << 8
}

fn read_u32(data []u8, pos int) !u32 {
	if pos < 0 || pos + 4 > data.len {
		return error('macho: unexpected end of data')
	}
	return u32(data[pos]) | u32(data[pos + 1]) << 8 | u32(data[pos + 2]) << 16 |
		u32(data[pos + 3]) << 24
}

fn read_u32_be(data []u8, pos int) !u32 {
	if pos < 0 || pos + 4 > data.len {
		return error('macho: unexpected end of data')
	}
	return u32(data[pos]) << 24 | u32(data[pos + 1]) << 16 | u32(data[pos + 2]) << 8 |
		u32(data[pos + 3])
}

fn read_u64(data []u8, pos int) !u64 {
	low := u64(read_u32(data, pos)!)
	high := u64(read_u32(data, pos + 4)!)
	return low | high << 32
}

fn read_word(data []u8, pos int, is_64bit bool) !u64 {
	if is_64bit {
		return read_u64(data, pos)
	}
	return u64(read_u32(data, pos)!)
}
