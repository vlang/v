// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module hpke

import crypto.aes
import x.crypto.chacha20
import x.crypto.chacha20poly1305

// aead_nonce_length is Nn, the nonce length shared by all supported AEADs.
const aead_nonce_length = 12

// aead_key_length returns Nk, the key length in bytes of the AEAD.
fn aead_key_length(aead_id AeadId) !int {
	if aead_id == .aes128_gcm {
		return 16
	}
	if aead_id == .chacha20poly1305 {
		return 32
	}
	return error('hpke: unsupported AEAD: ${aead_id}')
}

// aead_seal encrypts `plaintext` and authenticates it together with `aad`.
fn aead_seal(aead_id AeadId, key []u8, nonce []u8, aad []u8, plaintext []u8) ![]u8 {
	if aead_id == .aes128_gcm {
		gcm := aes.new_aes_gcm(key)!
		return gcm.encrypt(plaintext, nonce, aad)
	}
	if aead_id == .chacha20poly1305 {
		return chacha20poly1305.encrypt(plaintext, key, nonce, aad, chacha20.Options{})
	}
	return error('hpke: unsupported AEAD: ${aead_id}')
}

// aead_open verifies and decrypts `ciphertext`, which includes the trailing
// authentication tag, together with `aad`.
fn aead_open(aead_id AeadId, key []u8, nonce []u8, aad []u8, ciphertext []u8) ![]u8 {
	if aead_id == .aes128_gcm {
		gcm := aes.new_aes_gcm(key)!
		return gcm.decrypt(ciphertext, nonce, aad)
	}
	if aead_id == .chacha20poly1305 {
		return chacha20poly1305.decrypt(ciphertext, key, nonce, aad, chacha20.Options{})
	}
	return error('hpke: unsupported AEAD: ${aead_id}')
}
