// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module magic

import os

fn pe_image() []u8 {
	mut b := []u8{len: 0x80, init: 0}
	b[0] = `M`
	b[1] = `Z`
	b[0x3c] = 0x40 // e_lfanew
	b[0x40] = `P`
	b[0x41] = `E`
	return b
}

fn fixture_bytes(text string) []u8 {
	// The fixtures are string literals and both detect and has_at only read the view.
	return unsafe { text.str.vbytes(text.len) }
}

fn detect_fixture(signature string) Kind {
	return detect(fixture_bytes(signature))
}

fn test_detect_formats() {
	assert detect(pe_image()) == .pe
	assert detect_fixture('\x7fELF\x02\x01\x01') == .elf
	assert detect_fixture('\xfe\xed\xfa\xcf') == .macho
	assert detect_fixture('\xfe\xed\xfa\xce') == .macho
	// Little-endian 64-bit and 32-bit Mach-O images.
	assert detect_fixture('\xcf\xfa\xed\xfe') == .macho
	assert detect_fixture('\xce\xfa\xed\xfe') == .macho
	assert detect_fixture('\xca\xfe\xba\xbf\x00\x00\x00\x02') == .macho_fat
	assert detect_fixture('\xca\xfe\xba\xbf') == .macho_fat
	assert detect_fixture('\xca\xfe\xba\xbe\x00\x00\x00\x02') == .macho_fat
	assert detect_fixture('\xca\xfe\xba\xbe\x00\x00\x00\x34') == .java_class
	assert detect_fixture('\x00asm\x01\x00\x00\x00') == .wasm
	assert detect_fixture('dex\n035\x00') == .dex
	assert detect_fixture('SQLite format 3\x00') == .sqlite
	assert detect_fixture('PK\x03\x04\x14\x00') == .zip
	assert detect_fixture('PK\x05\x06\x00\x00') == .zip
	assert detect_fixture('\x1f\x8b\x08\x00') == .gzip
	assert detect_fixture('BZh9') == .bzip2
	assert detect_fixture('\xfd7zXZ\x00') == .xz
	assert detect_fixture('\x28\xb5\x2f\xfd') == .zstd
	assert detect_fixture('7z\xbc\xaf\x27\x1c') == .seven_zip
	assert detect_fixture('Rar!\x1a\x07\x00') == .rar
	assert detect_fixture('%PDF-1.7') == .pdf
	assert detect_fixture('\x89PNG\r\n\x1a\n') == .png
	assert detect_fixture('\xff\xd8\xff\xe0') == .jpeg
	assert detect_fixture('GIF89a') == .gif
	assert detect_fixture('GIF87a') == .gif
	assert detect_fixture('RIFF\x00\x00\x00\x00WEBPVP8 ') == .webp
	assert detect_fixture('\xd0\xcf\x11\xe0\xa1\xb1\x1a\xe1') == .ole_cfb
	assert detect_fixture('-----BEGIN CERTIFICATE-----') == .pem

	mut tar := []u8{len: 512, init: 0}
	for i, c in 'ustar' {
		tar[257 + i] = c
	}
	assert detect(tar) == .tar

	mut iso := []u8{len: 0x8006, init: 0}
	for i, c in 'CD001' {
		iso[0x8001 + i] = c
	}
	assert detect(iso) == .iso9660
}

fn test_unknown() {
	assert detect([]u8{}) == .unknown
	assert detect_fixture('hello world') == .unknown
	// A bare DOS stub without a PE header is not a PE image.
	mut dos := []u8{len: 64, init: 0}
	dos[0] = `M`
	dos[1] = `Z`
	assert detect(dos) == .unknown
	// A PE offset past the end of the data is not followed.
	mut bad_pe := pe_image()
	bad_pe[0x3c] = 0xff
	assert detect(bad_pe) == .unknown
	// Short input never indexes out of bounds.
	assert detect_fixture('MZ') == .unknown
	assert detect_fixture('\xca\xfe') == .unknown
}

fn test_names() {
	assert Kind.elf.str() == 'ELF'
	assert Kind.elf.mime_type() == 'application/x-elf'
	assert Kind.unknown.mime_type() == 'application/octet-stream'
	assert Kind.macho_fat.str() == 'Mach-O universal'
}

fn test_detect_file() {
	path := os.join_path(os.vtmp_dir(), 'magic_detect_${os.getpid()}.bin')
	os.write_file(path, '\x7fELF')!
	defer {
		os.rm(path) or {}
	}
	assert detect_file(path)! == .elf
}

fn test_large_signature_offset_is_out_of_range() {
	assert !has_at(fixture_bytes('abcd'), max_int - 1, fixture_bytes('xyz'))
}

fn test_detect_file_bounded_prefix_and_distant_pe() {
	path := os.join_path(os.vtmp_dir(), 'magic_prefix_${os.getpid()}.bin')
	os.write_file(path, '')!
	defer { os.rm(path) or {} }
	assert detect_file(path)! == .unknown
	mut image := []u8{len: 0x10004}
	copy(mut image[0x8001..], 'CD001'.bytes())
	os.write_file_array(path, image)!
	assert detect_file(path)! == .iso9660
	copy(mut image[..2], 'MZ'.bytes())
	image[0x3e] = 1
	copy(mut image[0x10000..], 'PE\x00\x00'.bytes())
	os.write_file_array(path, image)!
	assert detect_file(path)! == .pe
	os.write_file_array(path, image[..0x10000])!
	assert detect_file(path)! == .iso9660
}
