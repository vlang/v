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

fn test_triple_des_ctr() {
	expected_bytes := [u8(0x00), 0xd9, 0x63, 0x61, 0x9a, 0x67, 0xc8, 0x4e, 0x5a, 0xa6, 0x88, 0x17,
		0x4f, 0x25, 0x9f, 0x46, 0x15, 0x76, 0x8a, 0x51, 0x6e, 0xc3, 0xfd, 0x10, 0xc9, 0x88, 0x48,
		0xf8, 0x62, 0x61, 0x20, 0xdb, 0x27, 0xfd, 0x29, 0x32, 0x13, 0x0a, 0x4b, 0xa5, 0xe9, 0x0a,
		0xcd, 0x5c, 0x34, 0x75, 0x83, 0xbd, 0x47, 0x05, 0x77, 0x0d, 0x41, 0x46, 0x5b, 0x1b, 0xa1,
		0x1b, 0x4a, 0x52, 0x3f, 0x44, 0x9b, 0xeb]!
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	encryption_block := des.new_triple_des_cipher(key)
	decryption_block := des.new_triple_des_cipher(key)
	check_des_ctr(encryption_block, decryption_block, expected)
	println('test_triple_des_ctr ok')
}

fn test_des_ctr() {
	expected_bytes := [u8(0x27), 0x43, 0xe2, 0x16, 0x4b, 0x86, 0x04, 0x56, 0x5f, 0x34, 0xbb, 0x12,
		0x0e, 0xb5, 0xdc, 0xd0, 0xf9, 0xdb, 0x5f, 0x9a, 0x64, 0x98, 0xbd, 0xb6, 0x78, 0x49, 0x7c,
		0x68, 0xc3, 0xcd, 0xda, 0x70, 0x50, 0x0f, 0x40, 0x28, 0x15, 0x99, 0x03, 0xd7, 0x7d, 0x6b,
		0x2a, 0x7e, 0xe4, 0xeb, 0x71, 0x0c, 0x60, 0xe0, 0xf8, 0x16, 0xde, 0xab, 0x4d, 0x91, 0x92,
		0x87, 0xc6, 0xa0, 0xcd, 0x9d, 0x2c, 0xd3]!
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	encryption_block := des.new_cipher(key[..8])
	decryption_block := des.new_cipher(key[..8])
	check_des_ctr(encryption_block, decryption_block, expected)
	println('test_des_ctr ok')
}

fn check_des_ctr(encryption_block cipher.Block, decryption_block cipher.Block, expected []u8) {
	mut input_bytes := [plaintext_len]u8{}
	mut ciphertext_bytes := [plaintext_len]u8{}
	mut decoded_bytes := [plaintext_len]u8{}
	// Each call receives separate, exact-sized input and output storage.
	mut input := unsafe { (&input_bytes[0]).vbytes(input_bytes.len) }
	mut ciphertext := unsafe { (&ciphertext_bytes[0]).vbytes(ciphertext_bytes.len) }
	mut decoded := unsafe { (&decoded_bytes[0]).vbytes(decoded_bytes.len) }
	assert plaintext.len == plaintext_len
	copy(mut input, plaintext)

	mut encrypter := cipher.new_ctr(encryption_block, iv)
	encrypter.xor_key_stream(mut ciphertext, input)
	assert ciphertext == expected

	mut decrypter := cipher.new_ctr(decryption_block, iv)
	decrypter.xor_key_stream(mut decoded, ciphertext)
	// Compare against the original literal, which the cipher never receives.
	expected_plaintext := unsafe { plaintext.str.vbytes(plaintext.len) }
	assert decoded == expected_plaintext
}
