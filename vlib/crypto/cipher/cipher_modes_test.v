import crypto.aes
import crypto.cipher
import crypto.des

struct StreamCipher {
	cipher cipher.Stream
}

fn test_ctr_stream_cipher() ! {
	key := '123456789012345678901234'.bytes()
	iv := 'abcdegfh'.bytes()

	block := des.new_cipher(key[..8])
	c := cipher.new_ctr(block, iv)

	_ := StreamCipher{
		cipher: c
	}
}

fn test_ctr_byte_by_byte() {
	key_bytes := [16]u8{init: u8(index)}
	iv_bytes := [16]u8{init: u8(index)}
	input_bytes := [32]u8{init: u8(index)}
	mut output_bytes := [32]u8{}
	// The byte-at-a-time calls use separate fixed input and output buffers.
	key := unsafe { (&key_bytes[0]).vbytes(key_bytes.len) }
	iv := unsafe { (&iv_bytes[0]).vbytes(iv_bytes.len) }
	txt := unsafe { (&input_bytes[0]).vbytes(input_bytes.len) }
	mut out := unsafe { (&output_bytes[0]).vbytes(output_bytes.len) }

	mut ofb := cipher.new_ctr(aes.new_cipher(key) or { panic(err) }, iv)
	for i in 0 .. 32 {
		ofb.xor_key_stream(mut out[i..i + 1], txt[i..i + 1])
	}
	expected_bytes := [u8(10), 149, 9, 182, 69, 107, 246, 66, 249, 202, 158, 83, 202, 94, 228,
		85, 18, 114, 254, 135, 114, 13, 100, 129, 130, 195, 231, 20, 87, 185, 17, 195]!
	// The equality check only reads the expected bytes.
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	assert out == expected
}

fn test_ofb_stream_cipher() ! {
	key := '123456789012345678901234'.bytes()
	iv := 'abcdegfh'.bytes()

	block := des.new_cipher(key[..8])
	c := cipher.new_ofb(block, iv)

	_ := StreamCipher{
		cipher: c
	}
}

fn test_ofb_byte_by_byte() {
	key_bytes := [16]u8{init: u8(index)}
	iv_bytes := [16]u8{init: u8(index)}
	input_bytes := [32]u8{init: u8(index)}
	mut output_bytes := [32]u8{}
	// The byte-at-a-time calls use separate fixed input and output buffers.
	key := unsafe { (&key_bytes[0]).vbytes(key_bytes.len) }
	iv := unsafe { (&iv_bytes[0]).vbytes(iv_bytes.len) }
	txt := unsafe { (&input_bytes[0]).vbytes(input_bytes.len) }
	mut out := unsafe { (&output_bytes[0]).vbytes(output_bytes.len) }

	mut ofb := cipher.new_ofb(aes.new_cipher(key) or { panic(err) }, iv)
	for i in 0 .. 32 {
		ofb.xor_key_stream(mut out[i..i + 1], txt[i..i + 1])
	}
	expected_bytes := [u8(10), 149, 9, 182, 69, 107, 246, 66, 249, 202, 158, 83, 202, 94, 228,
		85, 190, 246, 12, 182, 85, 194, 184, 92, 243, 121, 164, 215, 69, 34, 168, 124]!
	// The equality check only reads the expected bytes.
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	assert out == expected
}

// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

const aes_key = '6368616e676520746869732070617373'.bytes()
const aes_iv = '1234567890123456'.bytes()
const aes_plaintext = '73c86d43a9d700a253a96c85b0f6b03ac9792e0e757f869cca306bd3cba1c62b'

fn test_aes_cbc_double() {
	orig1 := []u8{len: 64, init: index}
	orig2 := []u8{len: 16, init: index}
	key := []u8{len: 16}
	iv := []u8{len: 16}

	mut block := aes.new_cipher(key) or { panic(err) }
	mut en_cbc := cipher.new_cbc(block, iv)
	mut cip1 := []u8{len: orig1.len}
	mut cip2 := []u8{len: orig2.len}
	en_cbc.encrypt_blocks(mut cip1, orig1)
	en_cbc.encrypt_blocks(mut cip2, orig2)

	mut block2 := aes.new_cipher(key) or { panic(err) }
	mut dec_cbc := cipher.new_cbc(block2, iv)
	mut plain1 := []u8{len: orig1.len}
	mut plain2 := []u8{len: orig2.len}
	dec_cbc.decrypt_blocks(mut plain1, cip1)
	dec_cbc.decrypt_blocks(mut plain2, cip2)

	assert plain1 == orig1
	assert plain2 == orig2
}

fn test_aes_cbc() {
	mut src := aes_plaintext.bytes()

	aes_cbc_en(mut src, aes_key, aes_iv)
	assert src.hex() == '20f36e39e6b73a040d3d39445d0282369033693076d1129a68a3364c00a81c508ec06ab94ff5104c321939fbfb9313c549fd68df100a8a23e8006a863733a8fd'

	aes_cbc_de(mut src, aes_key, aes_iv)
	assert src.bytestr() == aes_plaintext
	println('test_aes_cbc ok')
}

fn aes_cbc_en(mut src []u8, key []u8, iv []u8) {
	block := aes.new_cipher(key) or { panic(err) }
	mut mode := cipher.new_cbc(block, iv)
	mode.encrypt_blocks(mut src, src.clone())
}

fn aes_cbc_de(mut src []u8, key []u8, iv []u8) {
	block := aes.new_cipher(key) or { panic(err) }
	mut mode := cipher.new_cbc(block, iv)
	mode.decrypt_blocks(mut src, src.clone())
}

fn test_aes_cfb() {
	mut src := aes_plaintext.bytes()

	aes_cfb_en(mut src, aes_key, aes_iv)
	assert src.hex() == '04380c1470ab2d8a0b3f9b4c1949b8ac57dfecca20ab539cd9862a262857ed3e4be1b1bb1d590f3c9eb760ef3d0c202b38e79ea53efbe4a3334f0a872e82f208'

	aes_cfb_de(mut src, aes_key, aes_iv)
	assert src.bytestr() == aes_plaintext
	println('test_aes_cfb ok')
}

fn aes_cfb_en(mut src []u8, key []u8, iv []u8) {
	block := aes.new_cipher(key) or { panic(err) }
	mut mode := cipher.new_cfb_encrypter(block, iv)
	mode.xor_key_stream(mut src, src.clone())
}

fn aes_cfb_de(mut src []u8, key []u8, iv []u8) {
	block := aes.new_cipher(key) or { panic(err) }
	mut mode := cipher.new_cfb_decrypter(block, iv)
	mode.xor_key_stream(mut src, src.clone())
}

fn test_aes_ctr() {
	mut src := aes_plaintext.bytes()

	aes_ctr_en(mut src, aes_key, aes_iv)
	assert src.hex() == '04380c1470ab2d8a0b3f9b4c1949b8ace811f22bc0a455a8946a3ea7a03e9f8440820f273ce749e955e4adb9e8f6ffde82bae507e0b6164b531d3eeb32f5beb5'

	aes_ctr_de(mut src, aes_key, aes_iv)
	assert src.bytestr() == aes_plaintext
	println('test_aes_ctr ok')
}

fn aes_ctr_en(mut src []u8, key []u8, iv []u8) {
	block := aes.new_cipher(key) or { panic(err) }
	mut mode := cipher.new_ctr(block, iv)
	mode.xor_key_stream(mut src, src.clone())
}

fn aes_ctr_de(mut src []u8, key []u8, iv []u8) {
	block := aes.new_cipher(key) or { panic(err) }
	mut mode := cipher.new_ctr(block, iv)
	mode.xor_key_stream(mut src, src.clone())
}

fn test_aes_ofb() {
	mut src := aes_plaintext.bytes()

	aes_ofb_en(mut src, aes_key, aes_iv)
	assert src.hex() == '04380c1470ab2d8a0b3f9b4c1949b8aca120db226fa0a848236f9904f786dfc39bc433b5d3870d1cfdef36debdee5e6f39b0e8e9462b0151d61e822944181b51'
	dump(src.hex())
	mut plaintext := src.clone()
	aes_ofb_de(mut plaintext, aes_key, aes_iv)
	assert plaintext.bytestr() == aes_plaintext
	dump(plaintext.bytestr())
	println('test_aes_ofb ok')
}

fn aes_ofb_en(mut src []u8, key []u8, iv []u8) {
	block := aes.new_cipher(key) or { panic(err) }
	mut mode := cipher.new_ofb(block, iv)
	mode.xor_key_stream(mut src, src.clone())
}

fn aes_ofb_de(mut src []u8, key []u8, iv []u8) {
	block := aes.new_cipher(key) or { panic(err) }
	mut mode := cipher.new_ofb(block, iv)
	mode.xor_key_stream(mut src, src.clone())
}

// The cipher constructors only read the key and IV fixtures.
const des_key_bytes = [u8(`1`), `2`, `3`, `4`, `5`, `6`, `7`, `8`, `9`, `0`, `1`, `2`, `3`, `4`,
	`5`, `6`, `7`, `8`, `9`, `0`, `1`, `2`, `3`, `4`]!
const des_key = unsafe { (&des_key_bytes[0]).vbytes(des_key_bytes.len) }
const des_iv_bytes = [u8(`a`), `b`, `c`, `d`, `e`, `g`, `f`, `h`]!
const des_iv = unsafe { (&des_iv_bytes[0]).vbytes(des_iv_bytes.len) }
const des_plaintext = '73c86d43a9d700a253a96c85b0f6b03ac9792e0e757f869cca306bd3cba1c62b'
const des_plaintext_len = 64

fn test_triple_des_cbc() {
	expected_bytes := [u8(0x59), 0xd6, 0x57, 0x00, 0x7d, 0xc9, 0x60, 0x62, 0xe8, 0xff, 0xfd, 0x57,
		0x4a, 0xfd, 0xa4, 0x80, 0xdd, 0xba, 0x21, 0xfa, 0x06, 0x33, 0x7a, 0xc5, 0x67, 0x6e, 0xb4,
		0xe4, 0x0d, 0xb2, 0x56, 0xf2, 0xab, 0x31, 0xed, 0x44, 0x2c, 0x0e, 0x4a, 0x82, 0xef, 0x59,
		0xb9, 0x62, 0x92, 0xd2, 0x49, 0x02, 0xc8, 0x6b, 0x20, 0xc5, 0x0b, 0xd8, 0x50, 0x6e, 0x38,
		0x77, 0x75, 0xca, 0x58, 0xf8, 0xc4, 0xfe]!
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	encryption_block := des.new_triple_des_cipher(des_key)
	decryption_block := des.new_triple_des_cipher(des_key)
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
	encryption_block := des.new_cipher(des_key[..8])
	decryption_block := des.new_cipher(des_key[..8])
	check_des_cbc(encryption_block, decryption_block, expected)
	println('test_des_cbc ok')
}

fn check_des_cbc(encryption_block cipher.Block, decryption_block cipher.Block, expected []u8) {
	mut input_bytes := [des_plaintext_len]u8{}
	mut ciphertext_bytes := [des_plaintext_len]u8{}
	mut decoded_bytes := [des_plaintext_len]u8{}
	// Each call receives separate, exact-sized input and output storage.
	mut input := unsafe { (&input_bytes[0]).vbytes(input_bytes.len) }
	mut ciphertext := unsafe { (&ciphertext_bytes[0]).vbytes(ciphertext_bytes.len) }
	mut decoded := unsafe { (&decoded_bytes[0]).vbytes(decoded_bytes.len) }
	assert des_plaintext.len == des_plaintext_len
	copy(mut input, des_plaintext)

	mut encrypter := cipher.new_cbc(encryption_block, des_iv)
	encrypter.encrypt_blocks(mut ciphertext, input)
	assert ciphertext == expected

	mut decrypter := cipher.new_cbc(decryption_block, des_iv)
	decrypter.decrypt_blocks(mut decoded, ciphertext)
	// Compare against the original literal, which the cipher never receives.
	expected_plaintext := unsafe { des_plaintext.str.vbytes(des_plaintext.len) }
	assert decoded == expected_plaintext
}

fn test_triple_des_cfb() {
	expected_bytes := [u8(0x00), 0xd9, 0x63, 0x61, 0x9a, 0x67, 0xc8, 0x4e, 0xf3, 0xe3, 0x00, 0xe3,
		0x5c, 0x4d, 0x03, 0xfe, 0xcb, 0xb3, 0xc4, 0xb1, 0xa2, 0xee, 0x1a, 0xbb, 0xff, 0x70, 0x6d,
		0xbe, 0x6d, 0xa9, 0x4a, 0xb5, 0x80, 0x33, 0x59, 0xd1, 0xa6, 0xac, 0x2b, 0x9c, 0xda, 0x70,
		0x3d, 0xbc, 0x32, 0x07, 0x1a, 0xbb, 0x2b, 0x16, 0x82, 0xfc, 0xcd, 0xc9, 0x29, 0x03, 0xb4,
		0xe0, 0x61, 0x87, 0x51, 0x2e, 0x6d, 0x46]!
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	encryption_block := des.new_triple_des_cipher(des_key)
	decryption_block := des.new_triple_des_cipher(des_key)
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
	encryption_block := des.new_cipher(des_key[..8])
	decryption_block := des.new_cipher(des_key[..8])
	check_des_cfb(encryption_block, decryption_block, expected)
	println('test_des_cfb ok')
}

fn check_des_cfb(encryption_block cipher.Block, decryption_block cipher.Block, expected []u8) {
	mut input_bytes := [des_plaintext_len]u8{}
	mut ciphertext_bytes := [des_plaintext_len]u8{}
	mut decoded_bytes := [des_plaintext_len]u8{}
	// Each call receives separate, exact-sized input and output storage.
	mut input := unsafe { (&input_bytes[0]).vbytes(input_bytes.len) }
	mut ciphertext := unsafe { (&ciphertext_bytes[0]).vbytes(ciphertext_bytes.len) }
	mut decoded := unsafe { (&decoded_bytes[0]).vbytes(decoded_bytes.len) }
	assert des_plaintext.len == des_plaintext_len
	copy(mut input, des_plaintext)

	mut encrypter := cipher.new_cfb_encrypter(encryption_block, des_iv)
	encrypter.xor_key_stream(mut ciphertext, input)
	assert ciphertext == expected

	mut decrypter := cipher.new_cfb_decrypter(decryption_block, des_iv)
	decrypter.xor_key_stream(mut decoded, ciphertext)
	// Compare against the original literal, which the cipher never receives.
	expected_plaintext := unsafe { des_plaintext.str.vbytes(des_plaintext.len) }
	assert decoded == expected_plaintext
}

fn test_triple_des_ctr() {
	expected_bytes := [u8(0x00), 0xd9, 0x63, 0x61, 0x9a, 0x67, 0xc8, 0x4e, 0x5a, 0xa6, 0x88, 0x17,
		0x4f, 0x25, 0x9f, 0x46, 0x15, 0x76, 0x8a, 0x51, 0x6e, 0xc3, 0xfd, 0x10, 0xc9, 0x88, 0x48,
		0xf8, 0x62, 0x61, 0x20, 0xdb, 0x27, 0xfd, 0x29, 0x32, 0x13, 0x0a, 0x4b, 0xa5, 0xe9, 0x0a,
		0xcd, 0x5c, 0x34, 0x75, 0x83, 0xbd, 0x47, 0x05, 0x77, 0x0d, 0x41, 0x46, 0x5b, 0x1b, 0xa1,
		0x1b, 0x4a, 0x52, 0x3f, 0x44, 0x9b, 0xeb]!
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	encryption_block := des.new_triple_des_cipher(des_key)
	decryption_block := des.new_triple_des_cipher(des_key)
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
	encryption_block := des.new_cipher(des_key[..8])
	decryption_block := des.new_cipher(des_key[..8])
	check_des_ctr(encryption_block, decryption_block, expected)
	println('test_des_ctr ok')
}

fn check_des_ctr(encryption_block cipher.Block, decryption_block cipher.Block, expected []u8) {
	mut input_bytes := [des_plaintext_len]u8{}
	mut ciphertext_bytes := [des_plaintext_len]u8{}
	mut decoded_bytes := [des_plaintext_len]u8{}
	// Each call receives separate, exact-sized input and output storage.
	mut input := unsafe { (&input_bytes[0]).vbytes(input_bytes.len) }
	mut ciphertext := unsafe { (&ciphertext_bytes[0]).vbytes(ciphertext_bytes.len) }
	mut decoded := unsafe { (&decoded_bytes[0]).vbytes(decoded_bytes.len) }
	assert des_plaintext.len == des_plaintext_len
	copy(mut input, des_plaintext)

	mut encrypter := cipher.new_ctr(encryption_block, des_iv)
	encrypter.xor_key_stream(mut ciphertext, input)
	assert ciphertext == expected

	mut decrypter := cipher.new_ctr(decryption_block, des_iv)
	decrypter.xor_key_stream(mut decoded, ciphertext)
	// Compare against the original literal, which the cipher never receives.
	expected_plaintext := unsafe { des_plaintext.str.vbytes(des_plaintext.len) }
	assert decoded == expected_plaintext
}

fn test_triple_des_ofb() {
	expected_bytes := [u8(0x00), 0xd9, 0x63, 0x61, 0x9a, 0x67, 0xc8, 0x4e, 0x46, 0x74, 0x1a, 0x47,
		0xe9, 0x72, 0xe4, 0x07, 0x12, 0x18, 0x85, 0xaf, 0x78, 0xb8, 0xef, 0x64, 0xa9, 0xb8, 0x35,
		0x36, 0x6e, 0x53, 0x14, 0xb8, 0x03, 0x19, 0x40, 0xa9, 0xc3, 0x3a, 0x4c, 0x0e, 0x1c, 0xe3,
		0xb4, 0x17, 0xc9, 0xfd, 0x04, 0xc3, 0xf9, 0x9f, 0x31, 0x82, 0x1e, 0xbf, 0xc9, 0xf8, 0xcb,
		0x9e, 0x80, 0xcc, 0x50, 0xcf, 0xd9, 0x1e]!
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	encryption_block := des.new_triple_des_cipher(des_key)
	decryption_block := des.new_triple_des_cipher(des_key)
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
	encryption_block := des.new_cipher(des_key[..8])
	decryption_block := des.new_cipher(des_key[..8])
	check_des_ofb(encryption_block, decryption_block, expected)
	println('test_des_ofb ok')
}

fn check_des_ofb(encryption_block cipher.Block, decryption_block cipher.Block, expected []u8) {
	mut input_bytes := [des_plaintext_len]u8{}
	mut ciphertext_bytes := [des_plaintext_len]u8{}
	mut decoded_bytes := [des_plaintext_len]u8{}
	// Each call receives separate, exact-sized input and output storage.
	mut input := unsafe { (&input_bytes[0]).vbytes(input_bytes.len) }
	mut ciphertext := unsafe { (&ciphertext_bytes[0]).vbytes(ciphertext_bytes.len) }
	mut decoded := unsafe { (&decoded_bytes[0]).vbytes(decoded_bytes.len) }
	assert des_plaintext.len == des_plaintext_len
	copy(mut input, des_plaintext)

	mut encrypter := cipher.new_ofb(encryption_block, des_iv)
	encrypter.xor_key_stream(mut ciphertext, input)
	assert ciphertext == expected

	mut decrypter := cipher.new_ofb(decryption_block, des_iv)
	decrypter.xor_key_stream(mut decoded, ciphertext)
	// Compare against the original literal, which the cipher never receives.
	expected_plaintext := unsafe { des_plaintext.str.vbytes(des_plaintext.len) }
	assert decoded == expected_plaintext
}

fn test_cfb_stream_cipher() ! {
	key := '123456789012345678901234'.bytes()
	iv := 'abcdegfh'.bytes()

	block := des.new_cipher(key[..8])
	c := cipher.new_cfb_encrypter(block, iv)

	_ := StreamCipher{
		cipher: c
	}
}
