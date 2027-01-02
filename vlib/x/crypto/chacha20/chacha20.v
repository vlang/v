// Copyright (c) 2024 blackshirt.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// The module moved to `crypto.chacha20`, which also does the work for this old path. `Cipher` is
// a type of its own, so that code that embeds it or uses it in a sum type keeps working.
// See README.md for how to switch.
@[deprecated: 'use crypto.chacha20 instead']
@[deprecated_after: '2027-06-30']
module chacha20

import crypto.chacha20 as current

// The size of ChaCha20 key, ie 256 bits size, in bytes
pub const key_size = 32
// The size of standard IETF ChaCha20 nonce, ie 96 bits size, in bytes
pub const nonce_size = 12
// The size of extended variant of standard ChaCha20 (XChaCha20) nonce, 192 bits
pub const x_nonce_size = 24
// The size of original ChaCha20 nonce, 64 bits
pub const orig_nonce_size = 8

// Options is `crypto.chacha20.Options`.
pub type Options = current.Options

// State is `crypto.chacha20.State`.
pub type State = current.State

// encrypt calls `crypto.chacha20.encrypt`.
pub fn encrypt(key []u8, nonce []u8, plaintext []u8, opt Options) ![]u8 {
	return current.encrypt(key, nonce, plaintext, opt)
}

// decrypt calls `crypto.chacha20.decrypt`.
pub fn decrypt(key []u8, nonce []u8, ciphertext []u8, opt Options) ![]u8 {
	return current.decrypt(key, nonce, ciphertext, opt)
}

// Cipher represents ChaCha20 stream cipher instances. It holds a `crypto.chacha20.Cipher`.
@[noinit]
pub struct Cipher {
mut:
	inner current.Cipher
}

// new_cipher creates a new ChaCha20 stream cipher, see `crypto.chacha20.new_cipher`.
pub fn new_cipher(key []u8, nonce []u8, opt Options) !&Cipher {
	mut inner := current.new_cipher(key, nonce, opt)!
	c := &Cipher{
		inner: inner.clone()
	}
	// `c` has its own copy of the key
	inner.wipe()
	$if !autofree {
		unsafe { free(inner) }
	}
	return c
}

// clone returns an independent copy of the cipher at its current stream position.
pub fn (c &Cipher) clone() Cipher {
	return Cipher{
		inner: c.inner.clone()
	}
}

// xor_key_stream xors `src` with the key stream into `dst`, see `crypto.chacha20`.
pub fn (mut c Cipher) xor_key_stream(mut dst []u8, src []u8) {
	c.inner.xor_key_stream(mut dst, src)
}

// encrypt encrypts `src` into `dst` without using the rest of the last key stream block, see
// `crypto.chacha20`.
pub fn (mut c Cipher) encrypt(mut dst []u8, src []u8) ! {
	c.inner.encrypt(mut dst, src)!
}

// wipe overwrites the key, the nonce and the buffered key stream with zeros, see `crypto.chacha20`.
pub fn (mut c Cipher) wipe() {
	c.inner.wipe()
}

// free wipes the Cipher `c`. Dont use cipher after .free call
@[unsafe]
pub fn (mut c Cipher) free() {
	c.inner.wipe()
}

// reset wipes the Cipher `c`, see `wipe`.
// This method will be deprecated.
@[deprecated: 'do not use .reset() at all, create a new Cipher instead']
@[deprecated_after: '2025-11-30']
@[unsafe]
pub fn (mut c Cipher) reset() {
	c.inner.wipe()
}

// set_counter sets Cipher's counter
pub fn (mut c Cipher) set_counter(ctr u64) {
	c.inner.set_counter(ctr)
}

// counter returns a current underlying counter value, as u64.
pub fn (c Cipher) counter() u64 {
	return c.inner.counter()
}

// rekey resets internal Cipher's state and reinitializes state with the provided key and nonce.
// After an error the cipher is wiped, see `wipe`.
pub fn (mut c Cipher) rekey(key []u8, nonce []u8) ! {
	c.inner.rekey(key, nonce)!
}
