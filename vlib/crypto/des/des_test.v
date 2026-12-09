import crypto.cipher
import crypto.des

const key_text = '123456789012345678901234'
const plaintext = 'aaaaaaaa'
// DES reads the key during construction.
const key = unsafe { key_text.str.vbytes(key_text.len) }

fn test_triple_des() {
	expected := [u8(0x45), 0x90, 0x2c, 0xf0, 0x0a, 0xa1, 0xdf, 0x46]!
	check_round_trip(des.new_triple_des_cipher(key), des.new_triple_des_cipher(key), expected)
	println('test_triple_des ok')
}

fn test_des() {
	expected := [u8(0x72), 0xdc, 0xa1, 0x3c, 0x37, 0x22, 0x3c, 0xf0]!
	check_round_trip(des.new_cipher(key[..8]), des.new_cipher(key[..8]), expected)
	println('test_des ok')
}

fn check_round_trip(encrypter cipher.Block, decrypter cipher.Block, expected_bytes [8]u8) {
	mut input_bytes := [8]u8{}
	mut encrypted_bytes := [8]u8{}
	mut decoded_bytes := [8]u8{}
	// The cipher calls receive distinct buffers of one block each.
	mut input := unsafe { (&input_bytes[0]).vbytes(input_bytes.len) }
	mut encrypted := unsafe { (&encrypted_bytes[0]).vbytes(encrypted_bytes.len) }
	mut decoded := unsafe { (&decoded_bytes[0]).vbytes(decoded_bytes.len) }
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	copy(mut input, plaintext)

	encrypter.encrypt(mut encrypted, input)
	assert encrypted == expected

	decrypter.decrypt(mut decoded, encrypted)
	// The original literal is independent of all three cipher buffers.
	expected_plaintext := unsafe { plaintext.str.vbytes(plaintext.len) }
	assert decoded == expected_plaintext
}
