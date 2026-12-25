// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
import crypto.aes
import encoding.hex

struct KeyWrapVector {
	kek        string
	key_data   string
	ciphertext string
}

// The examples from RFC 3394, section 4, verbatim.
const rfc3394_vectors = [
	KeyWrapVector{
		kek:        '000102030405060708090A0B0C0D0E0F'
		key_data:   '00112233445566778899AABBCCDDEEFF'
		ciphertext: '1FA68B0A8112B447 AEF34BD8FB5A7B82 9D3E862371D2CFE5'
	},
	KeyWrapVector{
		kek:        '000102030405060708090A0B0C0D0E0F1011121314151617'
		key_data:   '00112233445566778899AABBCCDDEEFF'
		ciphertext: '96778B25AE6CA435 F92B5B97C050AED2 468AB8A17AD84E5D'
	},
	KeyWrapVector{
		kek:        '000102030405060708090A0B0C0D0E0F101112131415161718191A1B1C1D1E1F'
		key_data:   '00112233445566778899AABBCCDDEEFF'
		ciphertext: '64E8C3F9CE0F5BA2 63E9777905818A2A 93C8191E7D6E8AE7'
	},
	KeyWrapVector{
		kek:        '000102030405060708090A0B0C0D0E0F1011121314151617'
		key_data:   '00112233445566778899AABBCCDDEEFF0001020304050607'
		ciphertext: '031D33264E15D332 68F24EC260743EDC E1C6C7DDEE725A93 6BA814915C6762D2'
	},
	KeyWrapVector{
		kek:        '000102030405060708090A0B0C0D0E0F101112131415161718191A1B1C1D1E1F'
		key_data:   '00112233445566778899AABBCCDDEEFF0001020304050607'
		ciphertext: 'A8F9BC1612C68B3F F6E6F4FBE30E71E4 769C8B80A32CB895 8CD5D17D6B254DA1'
	},
	KeyWrapVector{
		kek:        '000102030405060708090A0B0C0D0E0F101112131415161718191A1B1C1D1E1F'
		key_data:   '00112233445566778899AABBCCDDEEFF000102030405060708090A0B0C0D0E0F'
		ciphertext: '28C9F404C4B810F4 CBCCB35CFB87F826 3F5786E2D80ED326 CBC7F0E71A99F43B FB988B9B7A02DD21'
	},
]!

fn bytes_from_hex(s string) []u8 {
	return hex.decode(s.replace(' ', '')) or { panic('invalid hex test vector: ${s}') }
}

fn test_rfc3394_section_4_vectors() {
	for i, vector in rfc3394_vectors {
		kek := bytes_from_hex(vector.kek)
		key_data := bytes_from_hex(vector.key_data)
		ciphertext := bytes_from_hex(vector.ciphertext)

		wrapped := aes.key_wrap(kek, key_data)!
		assert wrapped == ciphertext, 'wrap mismatch for RFC 3394 section 4.${i + 1}'

		unwrapped := aes.key_unwrap(kek, ciphertext)!
		assert unwrapped == key_data, 'unwrap mismatch for RFC 3394 section 4.${i + 1}'
	}
}

fn test_key_wrap_unwrap_round_trip() {
	keks := [
		bytes_from_hex('000102030405060708090A0B0C0D0E0F'),
		bytes_from_hex('000102030405060708090A0B0C0D0E0F1011121314151617'),
		bytes_from_hex('000102030405060708090A0B0C0D0E0F101112131415161718191A1B1C1D1E1F'),
	]!
	for size in [16, 24, 32, 40]! {
		plaintext := []u8{len: size, init: u8(index % 251)}
		for kek in keks {
			wrapped := aes.key_wrap(kek, plaintext)!
			assert wrapped.len == plaintext.len + 8
			unwrapped := aes.key_unwrap(kek, wrapped)!
			assert unwrapped == plaintext
		}
	}
}

fn test_key_unwrap_rejects_tampered_input() {
	kek := bytes_from_hex('000102030405060708090A0B0C0D0E0F')
	key_data := bytes_from_hex('00112233445566778899AABBCCDDEEFF')
	wrapped := aes.key_wrap(kek, key_data)!
	mut tampered := wrapped.clone()
	for i in 0 .. wrapped.len {
		tampered[i] ^= u8(0x01)
		if _ := aes.key_unwrap(kek, tampered) {
			assert false, 'expected unwrap to reject a flipped byte at position ${i}'
		}
		tampered[i] = wrapped[i]
	}
}

fn test_key_wrap_invalid_kek_length() {
	plaintext := []u8{len: 16}
	wrapped := []u8{len: 24}
	for bad_len in [0, 15, 17, 31, 33]! {
		kek := []u8{len: bad_len}
		if _ := aes.key_wrap(kek, plaintext) {
			assert false, 'expected an error for KEK length ${bad_len}'
		} else {
			assert err.msg().starts_with('aes: ')
		}
		if _ := aes.key_unwrap(kek, wrapped) {
			assert false, 'expected an error for KEK length ${bad_len}'
		} else {
			assert err.msg().starts_with('aes: ')
		}
	}
}

fn test_key_wrap_invalid_plaintext_length() {
	kek := []u8{len: 16}
	for bad_len in [0, 8, 15, 17, 20]! {
		if _ := aes.key_wrap(kek, []u8{len: bad_len}) {
			assert false, 'expected an error for plaintext length ${bad_len}'
		} else {
			assert err.msg().starts_with('aes: ')
		}
	}
}

fn test_key_unwrap_invalid_wrapped_length() {
	kek := []u8{len: 16}
	for bad_len in [0, 8, 16, 23, 25, 33]! {
		if _ := aes.key_unwrap(kek, []u8{len: bad_len}) {
			assert false, 'expected an error for wrapped length ${bad_len}'
		} else {
			// A length past 24 that is not a multiple of 8 would otherwise fail the integrity
			// check, with another message.
			assert err.msg().starts_with('aes: invalid wrapped length ${bad_len}')
		}
	}
}
