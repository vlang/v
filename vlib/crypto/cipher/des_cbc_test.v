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

fn test_triple_des_cbc() {
	expected_bytes := [u8(0x59), 0xd6, 0x57, 0x00, 0x7d, 0xc9, 0x60, 0x62, 0xe8, 0xff, 0xfd, 0x57,
		0x4a, 0xfd, 0xa4, 0x80, 0xdd, 0xba, 0x21, 0xfa, 0x06, 0x33, 0x7a, 0xc5, 0x67, 0x6e, 0xb4,
		0xe4, 0x0d, 0xb2, 0x56, 0xf2, 0xab, 0x31, 0xed, 0x44, 0x2c, 0x0e, 0x4a, 0x82, 0xef, 0x59,
		0xb9, 0x62, 0x92, 0xd2, 0x49, 0x02, 0xc8, 0x6b, 0x20, 0xc5, 0x0b, 0xd8, 0x50, 0x6e, 0x38,
		0x77, 0x75, 0xca, 0x58, 0xf8, 0xc4, 0xfe]!
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	encryption_block := des.new_triple_des_cipher(key)
	decryption_block := des.new_triple_des_cipher(key)
	check_des_cbc(encryption_block, decryption_block, expected)
	println('test_triple_des_cbc ok')
}

fn test_des_cbc() {
	expected_bytes := [u8(0x19), 0x8f, 0x94, 0xca, 0x59, 0x89, 0x90, 0x0c, 0xe7, 0x3b, 0x26, 0xc3,
		0xce, 0x00, 0x05, 0xfa, 0x74, 0x7b, 0x74, 0xd8, 0x1e, 0x8c, 0xc5, 0xd5, 0x29, 0xf9, 0x6c,
		0x1a, 0x2e, 0x77, 0x48, 0xd3, 0x9f, 0x99, 0x00, 0xb9, 0x04, 0x9c, 0xbf, 0xda, 0x35, 0xef,
		0x72, 0x0d, 0x49, 0x5b, 0x13, 0x4f, 0x4f, 0x7d, 0xd2, 0xd7, 0xd3, 0xd9, 0x10, 0xaf, 0x48,
		0x8c, 0xdc, 0xcd, 0x27, 0xd9, 0xf0, 0x57]!
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	encryption_block := des.new_cipher(key[..8])
	decryption_block := des.new_cipher(key[..8])
	check_des_cbc(encryption_block, decryption_block, expected)
	println('test_des_cbc ok')
}

fn check_des_cbc(encryption_block cipher.Block, decryption_block cipher.Block, expected []u8) {
	mut input_bytes := [plaintext_len]u8{}
	mut ciphertext_bytes := [plaintext_len]u8{}
	mut decoded_bytes := [plaintext_len]u8{}
	// Each call receives separate, exact-sized input and output storage.
	mut input := unsafe { (&input_bytes[0]).vbytes(input_bytes.len) }
	mut ciphertext := unsafe { (&ciphertext_bytes[0]).vbytes(ciphertext_bytes.len) }
	mut decoded := unsafe { (&decoded_bytes[0]).vbytes(decoded_bytes.len) }
	assert plaintext.len == plaintext_len
	copy(mut input, plaintext)

	mut encrypter := cipher.new_cbc(encryption_block, iv)
	encrypter.encrypt_blocks(mut ciphertext, input)
	assert ciphertext == expected

	mut decrypter := cipher.new_cbc(decryption_block, iv)
	decrypter.decrypt_blocks(mut decoded, ciphertext)
	// Compare against the original literal, which the cipher never receives.
	expected_plaintext := unsafe { plaintext.str.vbytes(plaintext.len) }
	assert decoded == expected_plaintext
}
