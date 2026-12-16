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

fn detect_fixture(signature string) Kind {
	// detect only reads the bytes while the signature is alive.
	data := unsafe { signature.str.vbytes(signature.len) }
	return detect(data)
}

fn test_detect_formats() {
	assert detect(pe_image()) == .pe
	assert detect_fixture('\x7fELF\x02\x01\x01') == .elf
	assert detect_fixture('\xfe\xed\xfa\xcf') == .macho
	assert detect_fixture('\xfe\xed\xfa\xce') == .macho
	// Little-endian 64-bit and 32-bit Mach-O images.
	assert detect_fixture('\xcf\xfa\xed\xfe') == .macho
	assert detect_fixture('\xce\xfa\xed\xfe') == .macho
	assert detect_fixture('\xca\xfe\xba\xbe\x00\x00\x00\x02') == .macho_fat
	assert detect_fixture('\xca\xfe\xba\xbe\x00\x00\x00\x34') == .java_class
	assert detect_fixture('\x00asm\x01\x00\x00\x00') == .wasm
	assert detect_fixture('dex\n035\x00') == .dex
	assert detect_fixture('SQLite format 3\x00') == .sqlite
	assert detect('PK\x03\x04\x14\x00'.bytes()) == .zip
	assert detect('PK\x05\x06\x00\x00'.bytes()) == .zip
	assert detect('\x1f\x8b\x08\x00'.bytes()) == .gzip
	assert detect('BZh9'.bytes()) == .bzip2
	assert detect('\xfd7zXZ\x00'.bytes()) == .xz
	assert detect('\x28\xb5\x2f\xfd'.bytes()) == .zstd
	assert detect('7z\xbc\xaf\x27\x1c'.bytes()) == .seven_zip
	assert detect('Rar!\x1a\x07\x00'.bytes()) == .rar
	assert detect('%PDF-1.7'.bytes()) == .pdf
	assert detect('\x89PNG\r\n\x1a\n'.bytes()) == .png
	assert detect('\xff\xd8\xff\xe0'.bytes()) == .jpeg
	assert detect('GIF89a'.bytes()) == .gif
	assert detect('GIF87a'.bytes()) == .gif
	assert detect('RIFF\x00\x00\x00\x00WEBPVP8 '.bytes()) == .webp
	assert detect('\xd0\xcf\x11\xe0\xa1\xb1\x1a\xe1'.bytes()) == .ole_cfb
	assert detect('-----BEGIN CERTIFICATE-----'.bytes()) == .pem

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
	assert detect('hello world'.bytes()) == .unknown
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
	assert detect('MZ'.bytes()) == .unknown
	assert detect('\xca\xfe'.bytes()) == .unknown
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
	assert !has_at('abcd'.bytes(), max_int - 1, 'xyz'.bytes())
}
