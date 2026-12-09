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

fn test_triple_des_ofb() {
	expected_bytes := [u8(0x00), 0xd9, 0x63, 0x61, 0x9a, 0x67, 0xc8, 0x4e, 0x46, 0x74, 0x1a, 0x47,
		0xe9, 0x72, 0xe4, 0x07, 0x12, 0x18, 0x85, 0xaf, 0x78, 0xb8, 0xef, 0x64, 0xa9, 0xb8, 0x35,
		0x36, 0x6e, 0x53, 0x14, 0xb8, 0x03, 0x19, 0x40, 0xa9, 0xc3, 0x3a, 0x4c, 0x0e, 0x1c, 0xe3,
		0xb4, 0x17, 0xc9, 0xfd, 0x04, 0xc3, 0xf9, 0x9f, 0x31, 0x82, 0x1e, 0xbf, 0xc9, 0xf8, 0xcb,
		0x9e, 0x80, 0xcc, 0x50, 0xcf, 0xd9, 0x1e]!
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	encryption_block := des.new_triple_des_cipher(key)
	decryption_block := des.new_triple_des_cipher(key)
	check_des_ofb(encryption_block, decryption_block, expected)
	println('test_triple_des_ofb ok')
}

fn test_des_ofb() {
	expected_bytes := [u8(0x27), 0x43, 0xe2, 0x16, 0x4b, 0x86, 0x04, 0x56, 0xc1, 0x31, 0x3f, 0xb9,
		0xb1, 0x19, 0x6a, 0x70, 0xbb, 0x21, 0x7d, 0xfa, 0xd5, 0x7b, 0xe8, 0x1c, 0xb1, 0x0f, 0x36,
		0x8d, 0xd1, 0xee, 0x13, 0xb0, 0x6b, 0xb7, 0x76, 0xeb, 0x52, 0xe0, 0xb4, 0xf6, 0xb1, 0xaf,
		0x32, 0xf4, 0x4b, 0x8f, 0x09, 0x4c, 0xfd, 0x3c, 0x08, 0x92, 0x02, 0x1a, 0x2a, 0xa9, 0x3f,
		0x6a, 0x9e, 0x21, 0x39, 0xba, 0x26, 0xf3]!
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	encryption_block := des.new_cipher(key[..8])
	decryption_block := des.new_cipher(key[..8])
	check_des_ofb(encryption_block, decryption_block, expected)
	println('test_des_ofb ok')
}

fn check_des_ofb(encryption_block cipher.Block, decryption_block cipher.Block, expected []u8) {
	mut input_bytes := [plaintext_len]u8{}
	mut ciphertext_bytes := [plaintext_len]u8{}
	mut decoded_bytes := [plaintext_len]u8{}
	// Each call receives separate, exact-sized input and output storage.
	mut input := unsafe { (&input_bytes[0]).vbytes(input_bytes.len) }
	mut ciphertext := unsafe { (&ciphertext_bytes[0]).vbytes(ciphertext_bytes.len) }
	mut decoded := unsafe { (&decoded_bytes[0]).vbytes(decoded_bytes.len) }
	assert plaintext.len == plaintext_len
	copy(mut input, plaintext)

	mut encrypter := cipher.new_ofb(encryption_block, iv)
	encrypter.xor_key_stream(mut ciphertext, input)
	assert ciphertext == expected

	mut decrypter := cipher.new_ofb(decryption_block, iv)
	decrypter.xor_key_stream(mut decoded, ciphertext)
	// Compare against the original literal, which the cipher never receives.
	expected_plaintext := unsafe { plaintext.str.vbytes(plaintext.len) }
	assert decoded == expected_plaintext
}
