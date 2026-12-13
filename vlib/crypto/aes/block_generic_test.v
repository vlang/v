module aes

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
