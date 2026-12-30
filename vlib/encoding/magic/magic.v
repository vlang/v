// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

// Module magic identifies common file formats from their leading bytes
// ("magic numbers"). It is meant for triage of untrusted input, so every check
// is bounds safe and short input is simply .unknown.
module magic

import os

// Kind names a detected file format.
pub enum Kind {
	unknown
	pe
	elf
	macho
	macho_fat
	java_class
	wasm
	dex
	sqlite
	zip
	gzip
	bzip2
	xz
	zstd
	seven_zip
	rar
	pdf
	png
	jpeg
	gif
	webp
	tar
	ole_cfb
	iso9660
	pem
}

// str returns a short display name ('PE', 'ELF', 'Mach-O', ...).
pub fn (k Kind) str() string {
	return match k {
		.unknown { 'unknown' }
		.pe { 'PE' }
		.elf { 'ELF' }
		.macho { 'Mach-O' }
		.macho_fat { 'Mach-O universal' }
		.java_class { 'Java class' }
		.wasm { 'WebAssembly' }
		.dex { 'DEX' }
		.sqlite { 'SQLite' }
		.zip { 'ZIP' }
		.gzip { 'gzip' }
		.bzip2 { 'bzip2' }
		.xz { 'xz' }
		.zstd { 'zstd' }
		.seven_zip { '7z' }
		.rar { 'RAR' }
		.pdf { 'PDF' }
		.png { 'PNG' }
		.jpeg { 'JPEG' }
		.gif { 'GIF' }
		.webp { 'WebP' }
		.tar { 'tar' }
		.ole_cfb { 'OLE/CFB' }
		.iso9660 { 'ISO 9660' }
		.pem { 'PEM' }
	}
}

// mime_type returns the registered media type of the format, or
// 'application/octet-stream' for .unknown.
pub fn (k Kind) mime_type() string {
	return match k {
		.unknown { 'application/octet-stream' }
		.pe { 'application/vnd.microsoft.portable-executable' }
		.elf { 'application/x-elf' }
		.macho, .macho_fat { 'application/x-mach-binary' }
		.java_class { 'application/java-vm' }
		.wasm { 'application/wasm' }
		.dex { 'application/vnd.android.dex' }
		.sqlite { 'application/vnd.sqlite3' }
		.zip { 'application/zip' }
		.gzip { 'application/gzip' }
		.bzip2 { 'application/x-bzip2' }
		.xz { 'application/x-xz' }
		.zstd { 'application/zstd' }
		.seven_zip { 'application/x-7z-compressed' }
		.rar { 'application/vnd.rar' }
		.pdf { 'application/pdf' }
		.png { 'image/png' }
		.jpeg { 'image/jpeg' }
		.gif { 'image/gif' }
		.webp { 'image/webp' }
		.tar { 'application/x-tar' }
		.ole_cfb { 'application/x-ole-storage' }
		.iso9660 { 'application/x-iso9660-image' }
		.pem { 'application/x-pem-file' }
	}
}

// detect identifies the format of `data` from its leading bytes. It returns
// .unknown when no signature matches, including for data that is too short.
pub fn detect(data []u8) Kind {
	// PE is checked before a bare MZ so a DOS stub without a PE header stays unknown.
	if has_at(data, pe_header_offset(data), 'PE\x00\x00'.bytes()) {
		return .pe
	}
	if has_at(data, 0, '\x7fELF'.bytes()) {
		return .elf
	}
	// Thin Mach-O headers exist in both byte orders: big-endian 32/64-bit and
	// the ordinary little-endian 32/64-bit images written by Apple toolchains.
	if has_at(data, 0, '\xfe\xed\xfa\xce'.bytes()) || has_at(data, 0, '\xfe\xed\xfa\xcf'.bytes())
		|| has_at(data, 0, '\xce\xfa\xed\xfe'.bytes())
		|| has_at(data, 0, '\xcf\xfa\xed\xfe'.bytes()) {
		return .macho
	}
	if has_at(data, 0, '\xca\xfe\xba\xbf'.bytes()) {
		return .macho_fat
	}
	if has_at(data, 0, '\xca\xfe\xba\xbe'.bytes()) {
		// The same magic is used by fat Mach-O headers (big-endian architecture
		// count first) and Java class files (big-endian version fields first).
		count := if data.len >= 8 {
			u32(data[4]) << 24 | u32(data[5]) << 16 | u32(data[6]) << 8 | u32(data[7])
		} else {
			u32(0)
		}
		return if count > 0 && count <= 16 { .macho_fat } else { .java_class }
	}
	if has_at(data, 0, '\x00asm'.bytes()) {
		return .wasm
	}
	if has_at(data, 0, 'dex\n'.bytes()) {
		return .dex
	}
	if has_at(data, 0, 'SQLite format 3\x00'.bytes()) {
		return .sqlite
	}
	if has_at(data, 0, 'PK'.bytes()) && data.len >= 4
		&& ((data[2] == 0x03 && data[3] == 0x04) || (data[2] == 0x05 && data[3] == 0x06)
			|| (data[2] == 0x07 && data[3] == 0x08)) {
		return .zip
	}
	if has_at(data, 0, '\x1f\x8b'.bytes()) {
		return .gzip
	}
	if has_at(data, 0, 'BZh'.bytes()) {
		return .bzip2
	}
	if has_at(data, 0, '\xfd7zXZ\x00'.bytes()) {
		return .xz
	}
	if has_at(data, 0, '\x28\xb5\x2f\xfd'.bytes()) {
		return .zstd
	}
	if has_at(data, 0, '7z\xbc\xaf\x27\x1c'.bytes()) {
		return .seven_zip
	}
	if has_at(data, 0, 'Rar!\x1a\x07'.bytes()) {
		return .rar
	}
	if has_at(data, 0, '%PDF-'.bytes()) {
		return .pdf
	}
	if has_at(data, 0, '\x89PNG\r\n\x1a\n'.bytes()) {
		return .png
	}
	if has_at(data, 0, '\xff\xd8\xff'.bytes()) {
		return .jpeg
	}
	if has_at(data, 0, 'GIF87a'.bytes()) || has_at(data, 0, 'GIF89a'.bytes()) {
		return .gif
	}
	if has_at(data, 0, 'RIFF'.bytes()) && has_at(data, 8, 'WEBP'.bytes()) {
		return .webp
	}
	if has_at(data, 0, '\xd0\xcf\x11\xe0\xa1\xb1\x1a\xe1'.bytes()) {
		return .ole_cfb
	}
	if has_at(data, 0x8001, 'CD001'.bytes()) {
		return .iso9660
	}
	if has_at(data, 257, 'ustar'.bytes()) {
		return .tar
	}
	if has_at(data, 0, '-----BEGIN '.bytes()) {
		return .pem
	}
	return .unknown
}

fn pe_header_offset(data []u8) int {
	if data.len < 64 || !has_at(data, 0, 'MZ'.bytes()) { return -1 }
	return int(u32(data[0x3c]) | u32(data[0x3d]) << 8 | u32(data[0x3e]) << 16 | u32(data[0x3f]) << 24)
}

// detect_file identifies a file from its prefix and, for MZ files, the PE signature.
pub fn detect_file(path string) !Kind {
	mut file := os.open(path)!
	defer { file.close() }
	// The last fixed signature is the ISO 9660 identifier at 0x8001.
	mut buf := []u8{len: 0x8001 + 5}
	n := file.read_bytes_into(0, mut buf) or {
		if err is os.Eof { return .unknown }
		return err
	}
	data := buf[..n]
	offset := pe_header_offset(data)
	if offset >= 0 && offset > n - 4 && n == buf.len {
		mut signature := []u8{len: 4}
		count := file.read_bytes_into(u64(offset), mut signature) or {
			if err is os.Eof { return detect(data) }
			return err
		}
		if count == 4 && signature == 'PE\x00\x00'.bytes() { return .pe }
	}
	return detect(data)
}

// has_at reports whether `needle` occurs in `data` at `offset`, without
// panicking on short input.
fn has_at(data []u8, offset int, needle []u8) bool {
	if offset < 0 || needle.len == 0 || offset > data.len - needle.len {
		return false
	}
	for i, c in needle {
		if data[offset + i] != c {
			return false
		}
	}
	return true
}
