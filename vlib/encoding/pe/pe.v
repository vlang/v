// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

// Module pe parses the headers of PE/COFF images (Windows executables and DLLs):
// the DOS stub, the COFF file header, the PE32/PE32+ optional header, the data
// directories and the section table. It does not load or execute an image.
module pe

import os

// Machine names a COFF machine type. Unlisted machines map to .unknown.
// Discriminants are the raw IMAGE_FILE_MACHINE_* values.
pub enum Machine {
	unknown = 0xFFFF
	i386    = 0x014C
	amd64   = 0x8664
	arm     = 0x01C0
	armnt   = 0x01C4
	arm64   = 0xAA64
	ia64    = 0x0200
}

// machine_from_value maps an IMAGE_FILE_MACHINE_* value.
fn machine_from_value(v u16) Machine {
	match v {
		0x014C { return .i386 }
		0x8664 { return .amd64 }
		0x01C0 { return .arm }
		0x01C4 { return .armnt }
		0xAA64 { return .arm64 }
		0x0200 { return .ia64 }
		else { return .unknown }
	}
}

// Subsystem names the Windows subsystem an image runs under.
pub enum Subsystem {
	unknown         = 0
	native          = 1
	windows_gui     = 2
	windows_cui     = 3
	efi_application = 10
}

// subsystem_from_value maps an IMAGE_SUBSYSTEM_* value.
fn subsystem_from_value(v u16) Subsystem {
	match v {
		1 { return .native }
		2 { return .windows_gui }
		3 { return .windows_cui }
		10 { return .efi_application }
		else { return .unknown }
	}
}

// DirectoryKind names an entry of the optional header data directory array.
// Discriminants are the raw directory indexes.
pub enum DirectoryKind {
	export_table            = 0
	import_table            = 1
	resource_table          = 2
	exception_table         = 3
	certificate_table       = 4
	base_relocation_table   = 5
	debug                   = 6
	architecture            = 7
	global_ptr              = 8
	tls_table               = 9
	load_config             = 10
	bound_import            = 11
	import_address_table    = 12
	delay_import_descriptor = 13
	clr_runtime_header      = 14
	reserved                = 15
}

// directory_kind_from_value maps a directory index.
fn directory_kind_from_value(v u32) DirectoryKind {
	match v {
		0 { return .export_table }
		1 { return .import_table }
		2 { return .resource_table }
		3 { return .exception_table }
		4 { return .certificate_table }
		5 { return .base_relocation_table }
		6 { return .debug }
		7 { return .architecture }
		8 { return .global_ptr }
		9 { return .tls_table }
		10 { return .load_config }
		11 { return .bound_import }
		12 { return .import_address_table }
		13 { return .delay_import_descriptor }
		14 { return .clr_runtime_header }
		else { return .reserved }
	}
}

// DataDirectory is one optional header directory entry. `address` is an RVA
// for every directory except .certificate_table, whose address is a file
// offset into the attribute certificate table (Authenticode signature).
pub struct DataDirectory {
pub:
	kind    DirectoryKind
	address u32
	size    u32
}

// Section is one PE section header.
pub struct Section {
pub:
	name            string
	virtual_size    u32
	virtual_address u32
	raw_size        u32
	raw_offset      u32
	characteristics u32
}

// File is a parsed PE image header.
pub struct File {
	file_size u64
pub:
	machine             Machine
	sections_count      u16
	timestamp           u32
	characteristics     u16
	is_64bit            bool
	entry_point         u32
	image_base          u64
	section_alignment   u32
	file_alignment      u32
	size_of_image       u32
	size_of_headers     u32
	checksum            u32
	subsystem           Subsystem
	dll_characteristics u16
	directories         []DataDirectory
	sections            []Section
}

// is_dll reports whether the image is a dynamic library.
pub fn (f &File) is_dll() bool {
	return f.characteristics & 0x2000 != 0
}

// is_executable reports whether a non-DLL image has IMAGE_FILE_EXECUTABLE_IMAGE set.
pub fn (f &File) is_executable() bool {
	return f.characteristics & 0x0002 != 0 && !f.is_dll()
}

// supports_aslr reports whether the image opted into address space layout
// randomization (DYNAMIC_BASE).
pub fn (f &File) supports_aslr() bool {
	return f.dll_characteristics & 0x0040 != 0
}

// supports_nx reports whether the image opted into data execution prevention
// (NX_COMPAT).
pub fn (f &File) supports_nx() bool {
	return f.dll_characteristics & 0x0100 != 0
}

// directory returns the data directory of `kind`, if the image has it.
pub fn (f &File) directory(kind DirectoryKind) ?DataDirectory {
	for d in f.directories {
		if d.kind != kind {
			continue
		}
		// The PE spec mandates a zero size for Global Ptr: it is address-only.
		if d.size > 0 || (kind == .global_ptr && d.address > 0) {
			return d
		}
	}
	return none
}

// section_for_rva returns the section that maps `rva`, if any.
// A zero virtual size uses the section's raw size for the lookup.
pub fn (f &File) section_for_rva(rva u32) ?Section {
	for s in f.sections {
		size := if s.virtual_size == 0 { s.raw_size } else { s.virtual_size }
		if u64(rva) >= u64(s.virtual_address) && u64(rva) < u64(s.virtual_address) + u64(size) {
			return s
		}
	}
	return none
}

// rva_to_offset converts a relative virtual address to a file offset.
// It returns an error for addresses without a corresponding byte in the input.
pub fn (f &File) rva_to_offset(rva u32) !u32 {
	mut offset := u64(rva)
	if s := f.section_for_rva(rva) {
		delta := rva - s.virtual_address
		if delta >= s.raw_size {
			return error('pe: rva ${rva} is not backed by file data')
		}
		offset = u64(s.raw_offset) + delta
	} else if rva >= f.size_of_headers {
		return error('pe: rva ${rva} is not inside any section')
	}
	if offset >= f.file_size || offset > max_u32 {
		return error('pe: rva ${rva} is not backed by file data')
	}
	return u32(offset)
}

// parse_file reads and parses the PE headers of `path`.
pub fn parse_file(path string) !&File {
	data := os.read_file(path)!
	return parse_bytes(data.bytes())
}

// parse_bytes parses the PE headers in `data`. Only the headers are decoded;
// section contents are left in `data` and addressed through rva_to_offset.
pub fn parse_bytes(data []u8) !&File {
	if data.len < 0x40 || data[0] != `M` || data[1] != `Z` {
		return error('pe: not a PE image (missing MZ header)')
	}
	pe_header_offset := int(read_u32(data, 0x3c)!)
	if pe_header_offset < 0 || pe_header_offset + 24 > data.len {
		return error('pe: invalid PE header offset')
	}
	if data[pe_header_offset] != `P` || data[pe_header_offset + 1] != `E`
		|| data[pe_header_offset + 2] != 0 || data[pe_header_offset + 3] != 0 {
		return error('pe: not a PE image (missing PE signature)')
	}
	machine := machine_from_value(read_u16(data, pe_header_offset + 4)!)
	sections_count := read_u16(data, pe_header_offset + 6)!
	timestamp := read_u32(data, pe_header_offset + 8)!
	characteristics := read_u16(data, pe_header_offset + 22)!
	optional_offset := pe_header_offset + 24
	optional_size := int(read_u16(data, pe_header_offset + 20)!)
	if optional_size < 2 || optional_offset + optional_size > data.len {
		return error('pe: invalid optional header size')
	}
	magic := read_u16(data, optional_offset)!
	is_64bit := match magic {
		0x10b { false }
		0x20b { true }
		else { return error('pe: unknown optional header magic 0x${magic:04x}') }
	}
	// The fields from the subsystem version onward share offsets in PE32 and PE32+;
	// only the image base (and the u32/u64 stack and heap sizes) differ before them.
	image_base := if is_64bit {
		read_u64(data, optional_offset + 24)!
	} else {
		u64(read_u32(data, optional_offset + 28)!)
	}
	entry_point := read_u32(data, optional_offset + 16)!
	section_alignment := read_u32(data, optional_offset + 32)!
	file_alignment := read_u32(data, optional_offset + 36)!
	size_of_image := read_u32(data, optional_offset + 56)!
	size_of_headers := read_u32(data, optional_offset + 60)!
	checksum := read_u32(data, optional_offset + 64)!
	subsystem := subsystem_from_value(read_u16(data, optional_offset + 68)!)
	dll_characteristics := read_u16(data, optional_offset + 70)!
	dirs_offset := if is_64bit { 112 } else { 96 }
	dirs_count_offset := if is_64bit { 108 } else { 92 }
	// Clamp in u32: `int` is platform-width, so 0xffffffff would be -1 on 32-bit
	// targets and bypass the clamp, panicking in the dynamic array below.
	mut dirs_count := read_u32(data, optional_offset + dirs_count_offset)!
	if dirs_count > 16 {
		dirs_count = 16
	}
	if dirs_offset + int(dirs_count) * 8 > optional_size {
		return error('pe: data directories exceed the optional header')
	}
	mut directories := []DataDirectory{cap: int(dirs_count)}
	for i in 0 .. int(dirs_count) {
		directories << DataDirectory{
			kind:    directory_kind_from_value(u32(i))
			address: read_u32(data, optional_offset + dirs_offset + i * 8)!
			size:    read_u32(data, optional_offset + dirs_offset + i * 8 + 4)!
		}
	}
	sections_offset := optional_offset + optional_size
	if sections_offset + int(sections_count) * 40 > data.len {
		return error('pe: section table exceeds the file')
	}
	mut sections := []Section{cap: sections_count}
	for i in 0 .. int(sections_count) {
		base := sections_offset + i * 40
		mut name := []u8{}
		for j in 0 .. 8 {
			c := data[base + j]
			if c == 0 {
				break
			}
			name << c
		}
		sections << Section{
			name:            name.bytestr()
			virtual_size:    read_u32(data, base + 8)!
			virtual_address: read_u32(data, base + 12)!
			raw_size:        read_u32(data, base + 16)!
			raw_offset:      read_u32(data, base + 20)!
			characteristics: read_u32(data, base + 36)!
		}
	}
	return &File{
		file_size:           u64(data.len)
		machine:             machine
		sections_count:      sections_count
		timestamp:           timestamp
		characteristics:     characteristics
		is_64bit:            is_64bit
		entry_point:         entry_point
		image_base:          image_base
		section_alignment:   section_alignment
		file_alignment:      file_alignment
		size_of_image:       size_of_image
		size_of_headers:     size_of_headers
		checksum:            checksum
		subsystem:           subsystem
		dll_characteristics: dll_characteristics
		directories:         directories
		sections:            sections
	}
}

fn read_u16(data []u8, pos int) !u16 {
	if pos < 0 || pos + 2 > data.len {
		return error('pe: unexpected end of data')
	}
	return u16(data[pos]) | u16(data[pos + 1]) << 8
}

fn read_u32(data []u8, pos int) !u32 {
	if pos < 0 || pos + 4 > data.len {
		return error('pe: unexpected end of data')
	}
	return u32(data[pos]) | u32(data[pos + 1]) << 8 | u32(data[pos + 2]) << 16 | u32(data[pos + 3]) << 24
}

fn read_u64(data []u8, pos int) !u64 {
	low := u64(read_u32(data, pos)!)
	high := u64(read_u32(data, pos + 4)!)
	return low | high << 32
}
