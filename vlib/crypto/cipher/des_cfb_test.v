import crypto.des
import crypto.cipher

// The cipher constructors only read the key and IV fixtures.
const key_bytes = [u8(`1`), `2`, `3`, `4`, `5`, `6`, `7`, `8`, `9`, `0`, `1`, `2`, `3`, `4`, `5`,
	`6`, `7`, `8`, `9`, `0`, `1`, `2`, `3`, `4`]!
const key = unsafe { (&key_bytes[0]).vbytes(key_bytes.len) }
const iv_bytes = [u8(`a`), `b`, `c`, `d`, `e`, `g`, `f`, `h`]!
const iv = unsafe { (&iv_bytes[0]).vbytes(iv_bytes.len) }
const plaintext = '73c86d43a9d700a253a96c85b0f6b03ac9792e0e757f869cca306bd3cba1c62b'
const plaintext_len = 64

fn test_triple_des_cfb() {
	expected_bytes := [u8(0x00), 0xd9, 0x63, 0x61, 0x9a, 0x67, 0xc8, 0x4e, 0xf3, 0xe3, 0x00, 0xe3,
		0x5c, 0x4d, 0x03, 0xfe, 0xcb, 0xb3, 0xc4, 0xb1, 0xa2, 0xee, 0x1a, 0xbb, 0xff, 0x70, 0x6d,
		0xbe, 0x6d, 0xa9, 0x4a, 0xb5, 0x80, 0x33, 0x59, 0xd1, 0xa6, 0xac, 0x2b, 0x9c, 0xda, 0x70,
		0x3d, 0xbc, 0x32, 0x07, 0x1a, 0xbb, 0x2b, 0x16, 0x82, 0xfc, 0xcd, 0xc9, 0x29, 0x03, 0xb4,
		0xe0, 0x61, 0x87, 0x51, 0x2e, 0x6d, 0x46]!
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	encryption_block := des.new_triple_des_cipher(key)
	decryption_block := des.new_triple_des_cipher(key)
	check_des_cfb(encryption_block, decryption_block, expected)
	println('test_triple_des_cfb ok')
}

fn test_des_cfb() {
	expected_bytes := [u8(0x27), 0x43, 0xe2, 0x16, 0x4b, 0x86, 0x04, 0x56, 0x2f, 0x4a, 0xb7, 0x3d,
		0xd3, 0xd1, 0xbc, 0xcb, 0x1f, 0xc0, 0x8e, 0x77, 0xf3, 0x45, 0x60, 0xb9, 0x20, 0xec, 0x8c,
		0xce, 0x5c, 0x6a, 0x11, 0x0e, 0xa1, 0xfc, 0xdc, 0x2a, 0x7d, 0xdd, 0x81, 0x2e, 0x35, 0x38,
		0x74, 0x35, 0xde, 0x29, 0x85, 0xf6, 0xe6, 0x36, 0x89, 0x3d, 0xb2, 0x5a, 0x9d, 0x06, 0x83,
		0x74, 0x8e, 0xdc, 0x14, 0x5e, 0x1e, 0xf0]!
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	encryption_block := des.new_cipher(key[..8])
	decryption_block := des.new_cipher(key[..8])
	check_des_cfb(encryption_block, decryption_block, expected)
	println('test_des_cfb ok')
}

fn check_des_cfb(encryption_block cipher.Block, decryption_block cipher.Block, expected []u8) {
	mut input_bytes := [plaintext_len]u8{}
	mut ciphertext_bytes := [plaintext_len]u8{}
	mut decoded_bytes := [plaintext_len]u8{}
	// Each call receives separate, exact-sized input and output storage.
	mut input := unsafe { (&input_bytes[0]).vbytes(input_bytes.len) }
	mut ciphertext := unsafe { (&ciphertext_bytes[0]).vbytes(ciphertext_bytes.len) }
	mut decoded := unsafe { (&decoded_bytes[0]).vbytes(decoded_bytes.len) }
	assert plaintext.len == plaintext_len
	copy(mut input, plaintext)

	mut encrypter := cipher.new_cfb_encrypter(encryption_block, iv)
	encrypter.xor_key_stream(mut ciphertext, input)
	assert ciphertext == expected

	mut decrypter := cipher.new_cfb_decrypter(decryption_block, iv)
	decrypter.xor_key_stream(mut decoded, ciphertext)
	// Compare against the original literal, which the cipher never receives.
	expected_plaintext := unsafe { plaintext.str.vbytes(plaintext.len) }
	assert decoded == expected_plaintext
}
