// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
import crypto.aes

fn test_aes() {
	key_text := '6368616e676520746869732070617373'
	input := '73c86d43a9d700a253a96c85b0f6b03ac9792e0e757f869cca306bd3cba1c62b'
	// The key schedule and comparisons read these literals.
	key := unsafe { key_text.str.vbytes(key_text.len) }
	plaintext := unsafe { input.str.vbytes(input.len) }
	mut ciphertext := input.bytes()
	block := aes.new_cipher(key)!

	block.encrypt(mut ciphertext, ciphertext.clone())
	expected_bytes := [u8(0x05), 0xd1, 0x73, 0x7f, 0xe0, 0xa7, 0xc1, 0x20, 0x88, 0xff, 0x4c, 0x94,
		0xd6, 0x2c, 0xcb, 0xd9, 0x35, 0x33, 0x61, 0x39, 0x36, 0x63, 0x38, 0x35, 0x62, 0x30, 0x66,
		0x36, 0x62, 0x30, 0x33, 0x61, 0x63, 0x39, 0x37, 0x39, 0x32, 0x65, 0x30, 0x65, 0x37, 0x35,
		0x37, 0x66, 0x38, 0x36, 0x39, 0x63, 0x63, 0x61, 0x33, 0x30, 0x36, 0x62, 0x64, 0x33, 0x63,
		0x62, 0x61, 0x31, 0x63, 0x36, 0x32, 0x62]!
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	assert ciphertext == expected

	block.decrypt(mut ciphertext, ciphertext.clone())

	assert ciphertext == plaintext
	println('test_aes ok')
}

fn test_new_cipher_invalid_key_returns_error() {
	// keys must be 16, 24 or 32 bytes; anything else should return an error
	// (instead of panicking, which is hard to handle by callers).
	key_0 := []u8{}
	key_1 := [1]u8{}
	key_8 := [8]u8{}
	key_15 := [15]u8{}
	key_17 := [17]u8{}
	key_33 := [33]u8{}
	// Preserve a separate zero-filled backing buffer for each tested key length.
	keys := [
		key_0,
		unsafe { (&key_1[0]).vbytes(key_1.len) },
		unsafe { (&key_8[0]).vbytes(key_8.len) },
		unsafe { (&key_15[0]).vbytes(key_15.len) },
		unsafe { (&key_17[0]).vbytes(key_17.len) },
		unsafe { (&key_33[0]).vbytes(key_33.len) },
	]!
	for bad_key in keys {
		bad_len := bad_key.len
		if _ := aes.new_cipher(bad_key) {
			assert false, 'expected an error for key size ${bad_len}'
		} else {
			assert err.msg().contains('invalid key size')
		}
	}
}

fn test_new_cipher_valid_key_sizes() {
	key_16 := [16]u8{}
	key_24 := [24]u8{}
	key_32 := [32]u8{}
	// Preserve a separate zero-filled backing buffer for each tested key length.
	keys := [
		unsafe { (&key_16[0]).vbytes(key_16.len) },
		unsafe { (&key_24[0]).vbytes(key_24.len) },
		unsafe { (&key_32[0]).vbytes(key_32.len) },
	]!
	for good_key in keys {
		good_len := good_key.len
		aes.new_cipher(good_key) or { assert false, 'unexpected error for key size ${good_len}' }
	}
}
