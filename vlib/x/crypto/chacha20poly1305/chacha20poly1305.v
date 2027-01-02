// Copyright (c) 2024 blackshirt.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// ChaCha20-Poly1305 moved to `crypto.chacha20poly1305`. The names here that also exist there are
// kept for old code until 2027-06-30, and that module does the work for them. The PSIV variant
// (see psiv.v) has not moved and is not deprecated.
module chacha20poly1305

import crypto.chacha20
import crypto.chacha20poly1305 as current
import crypto.cipher

// key_size is the size of key (in bytes) which the AEADs of this module accept.
pub const key_size = 32

// orig_nonce_size is the size (in bytes) of nonce of the original (DJ Bernstein) variant
// which the Chacha20Poly1305 AEAD accepts.
pub const orig_nonce_size = 8
// nonce_size is the size of the standard nonce (in bytes) which the AEADs of this module accept.
pub const nonce_size = 12
// x_nonce_size is the size of the extended nonce (in bytes) which the Chacha20Poly1305 AEAD accepts.
pub const x_nonce_size = 24

// tag_size is the size of the message authenticated code (in bytes) that the AEADs produce.
pub const tag_size = 16

// encrypt calls `crypto.chacha20poly1305.encrypt`.
@[deprecated: 'use crypto.chacha20poly1305.encrypt instead']
@[deprecated_after: '2027-06-30']
pub fn encrypt(plaintext []u8, key []u8, nonce []u8, ad []u8, opt chacha20.Options) ![]u8 {
	return current.encrypt(plaintext, key, nonce, ad, opt)
}

// decrypt calls `crypto.chacha20poly1305.decrypt`.
@[deprecated: 'use crypto.chacha20poly1305.decrypt instead']
@[deprecated_after: '2027-06-30']
pub fn decrypt(ciphertext []u8, key []u8, nonce []u8, ad []u8, opt chacha20.Options) ![]u8 {
	return current.decrypt(ciphertext, key, nonce, ad, opt)
}

// Chacha20Poly1305 represents the ChaCha20-Poly1305 AEAD algorithm. It holds a
// `crypto.chacha20poly1305.Chacha20Poly1305`. Use that type instead: this one goes away with `new`.
// Every copy of a Chacha20Poly1305 value has its own copy of the key.
@[noinit]
pub struct Chacha20Poly1305 {
mut:
	inner current.Chacha20Poly1305
}

// new creates a new Chacha20Poly1305 AEAD instance, see `crypto.chacha20poly1305.new`.
// It copies the key, so the caller can wipe its own afterward. To wipe the copy, call `wipe`:
// `if mut c is chacha20poly1305.Chacha20Poly1305 { c.wipe() }`.
@[deprecated: 'use crypto.chacha20poly1305.new instead']
@[deprecated_after: '2027-06-30']
pub fn new(key []u8, nsize int, opt chacha20.Options) !&cipher.AEAD {
	mut aead := current.new(key, nsize, opt)!
	boxed := voidptr(aead)
	if mut aead is current.Chacha20Poly1305 {
		c := take(mut aead)
		$if !autofree {
			// `c` has its own copy of the key. Release the instance, then the interface value around it.
			unsafe {
				free(aead)
				free(boxed)
			}
		}
		return c
	}
	return error('chacha20poly1305: unexpected type')
}

// take returns a Chacha20Poly1305 that has the key of `inner`, and wipes `inner`.
fn take(mut inner current.Chacha20Poly1305) &Chacha20Poly1305 {
	c := &Chacha20Poly1305{
		inner: inner
	}
	inner.wipe()
	return c
}

// wipe overwrites the key in `c` with zeros. Afterward `encrypt` and `decrypt` return an error.
// It does not reach other copies of the value `c`, or what the compiler keeps on the stack.
pub fn (mut c Chacha20Poly1305) wipe() {
	c.inner.wipe()
}

// nonce_size returns the size of underlying nonce (in bytes) of AEAD algorithm.
pub fn (c &Chacha20Poly1305) nonce_size() int {
	return c.inner.nonce_size()
}

// overhead returns maximum difference between the lengths of a plaintext to be encrypted and
// ciphertext's output. In the context of Chacha20Poly1305, `.overhead() == .tag_size`.
pub fn (c &Chacha20Poly1305) overhead() int {
	return c.inner.overhead()
}

// encrypt encrypts plaintext, along with nonce and additional data and generates
// authenticated tag appended into ciphertext's output. It returns an error after `wipe`.
pub fn (c &Chacha20Poly1305) encrypt(plaintext []u8, nonce []u8, ad []u8) ![]u8 {
	return c.inner.encrypt(plaintext, nonce, ad)
}

// decrypt decrypts ciphertext along with provided nonce and additional data. It returns an error
// when the tag does not match, and after `wipe`.
pub fn (c &Chacha20Poly1305) decrypt(ciphertext []u8, nonce []u8, ad []u8) ![]u8 {
	return c.inner.decrypt(ciphertext, nonce, ad)
}
