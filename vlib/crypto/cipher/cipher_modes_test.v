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
