// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module aes

fn test_aes() {
	key_text := '6368616e676520746869732070617373'
	input := '73c86d43a9d700a253a96c85b0f6b03ac9792e0e757f869cca306bd3cba1c62b'
	// The key schedule and comparisons read these literals.
	key := unsafe { key_text.str.vbytes(key_text.len) }
	plaintext := unsafe { input.str.vbytes(input.len) }
	mut ciphertext := input.bytes()
	block := new_cipher(key)!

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
		if _ := new_cipher(bad_key) {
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
		new_cipher(good_key) or { assert false, 'unexpected error for key size ${good_len}' }
	}
}

struct BlockVector {
	key        []u8
	ciphertext [block_size]u8
}

fn test_sbox_roundtrip() {
	for i in 0 .. 256 {
		b := u8(i)
		assert inv_sub_byte(sub_byte(b)) == b
	}
}

fn test_aes_known_answer_vectors() {
	// Each key is an ascending byte sequence with its own exact length.
	key_16 := [16]u8{init: u8(index)}
	key_24 := [24]u8{init: u8(index)}
	key_32 := [32]u8{init: u8(index)}
	plaintext_bytes := [u8(0x00), 0x11, 0x22, 0x33, 0x44, 0x55, 0x66, 0x77, 0x88, 0x99, 0xaa, 0xbb,
		0xcc, 0xdd, 0xee, 0xff]!
	plaintext := unsafe { (&plaintext_bytes[0]).vbytes(plaintext_bytes.len) }
	test_cases := [
		BlockVector{
			key:        unsafe { (&key_16[0]).vbytes(key_16.len) }
			ciphertext: [u8(0x69), 0xc4, 0xe0, 0xd8, 0x6a, 0x7b, 0x04, 0x30, 0xd8, 0xcd, 0xb7,
				0x80, 0x70, 0xb4, 0xc5, 0x5a]!
		},
		BlockVector{
			key:        unsafe { (&key_24[0]).vbytes(key_24.len) }
			ciphertext: [u8(0xdd), 0xa9, 0x7c, 0xa4, 0x86, 0x4c, 0xdf, 0xe0, 0x6e, 0xaf, 0x70,
				0xa0, 0xec, 0x0d, 0x71, 0x91]!
		},
		BlockVector{
			key:        unsafe { (&key_32[0]).vbytes(key_32.len) }
			ciphertext: [u8(0x8e), 0xa2, 0xb7, 0xca, 0x51, 0x67, 0x45, 0xbf, 0xea, 0xfc, 0x49,
				0x90, 0x4b, 0x49, 0x60, 0x89]!
		},
	]!
	for tc in test_cases {
		expected_bytes := tc.ciphertext
		expected_ciphertext := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
		block := new_cipher(tc.key) or { panic(err) }
		mut ciphertext_bytes := [block_size]u8{}
		// Encrypt and decrypt write into these exact-sized buffers.
		mut ciphertext := unsafe { (&ciphertext_bytes[0]).vbytes(ciphertext_bytes.len) }
		block.encrypt(mut ciphertext, plaintext)
		assert ciphertext == expected_ciphertext
		mut decrypted_bytes := [block_size]u8{}
		mut decrypted := unsafe { (&decrypted_bytes[0]).vbytes(decrypted_bytes.len) }
		block.decrypt(mut decrypted, ciphertext)
		assert decrypted == plaintext
	}
}
