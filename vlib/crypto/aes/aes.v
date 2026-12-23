// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
// Based off:   https://github.com/golang/go/blob/master/src/crypto/aes
// Last commit: https://github.com/golang/go/commit/691a2d457ab1bf03bd46d4b69e0f93b8993c0055
module aes

import crypto.cipher
import crypto.subtle

// The AES block size in bytes.
pub const block_size = 16

const used_after_free = 'crypto.aes: cipher used after wipe, or not made by new_cipher'

// AesCipher represents an AES encryption using a particular key.
// It follows the API of golang's `cipher.Block` and is designed to
// handle only one block of data at a time. In most cases, you
// probably want to encrypt and decrypt using [[AesCbc](#AesCbc)]
//
// Its round keys are equivalent to the key. Call `wipe` to wipe them when you are done with the
// key, for example with `if mut block is aes.AesCipher { unsafe { block.wipe() } }`.
@[noinit]
pub struct AesCipher {
	block_size int = block_size
mut:
	keys &RoundKeys = unsafe { nil }
}

// RoundKeys holds the round keys of a cipher. Every copy of an `AesCipher` points at the same
// `RoundKeys`, so after `wipe` through one of them, all of them panic when used.
@[heap]
struct RoundKeys {
mut:
	enc   []u32
	dec   []u32
	wiped bool
}

// wipe wipes the round keys of `c`, which are equivalent to the key, then releases them.
// After it, `encrypt` and `decrypt` panic, through `c` and through every copy of `c`, and a
// second call does nothing. With `-prealloc` the round keys are wiped but not released.
// The method is not called `free`, so that `-autofree` never calls it on a copy by itself.
@[unsafe]
pub fn (mut c AesCipher) wipe() {
	if c.keys == unsafe { nil } || c.keys.wiped {
		return
	}
	c.keys.wiped = true
	// unsafe: each array owns `len` words.
	unsafe {
		subtle.secure_zero_memory(c.keys.enc.data, c.keys.enc.len * int(sizeof(u32)))
		subtle.secure_zero_memory(c.keys.dec.data, c.keys.dec.len * int(sizeof(u32)))
	}
	$if !prealloc {
		unsafe {
			c.keys.enc.free()
			c.keys.dec.free()
		}
	}
	c.keys.enc = []u32{}
	c.keys.dec = []u32{}
}

// free wipes the round keys of `c` and releases them, as `wipe` does.
@[deprecated: 'use AesCipher.wipe() instead']
@[deprecated_after: '2027-06-30']
pub fn (mut c AesCipher) free() {
	unsafe { c.wipe() }
}

// round_keys returns the round keys of `c`, and panics after `wipe`.
@[inline]
fn (c &AesCipher) round_keys() &RoundKeys {
	if c.keys == unsafe { nil } || c.keys.wiped {
		panic(used_after_free)
	}
	return c.keys
}

// new_cipher creates and returns a new `AesCipher`.
// The key argument should be the AES key,
// either 16, 24, or 32 bytes to select
// AES-128, AES-192, or AES-256.
// It returns an error (instead of panicking) when the key size is invalid.
pub fn new_cipher(key []u8) !cipher.Block {
	k := key.len
	match k {
		16, 24, 32 {
			// break
		}
		else {
			return error('crypto.aes: invalid key size ${k} (must be 16, 24 or 32 bytes)')
		}
	}

	// for now use generic version
	return new_cipher_generic(key)
}

// block_size returns the block size of the checksum in bytes.
pub fn (c &AesCipher) block_size() int {
	return block_size
}

// encrypt encrypts the first block of data in `src` to `dst`.
// NOTE: `dst` and `src` are both mutable for performance reasons.
// NOTE: `dst` and `src` must both be pre-allocated to the correct length.
// NOTE: `dst` and `src` may be the same (overlapping entirely).
// It panics after `wipe`.
pub fn (c &AesCipher) encrypt(mut dst []u8, src []u8) {
	keys := c.round_keys()
	if src.len < block_size {
		panic('crypto.aes: input not full block')
	}
	if dst.len < block_size {
		panic('crypto.aes: output not full block')
	}
	// if subtle.inexact_overlap(dst[:block_size], src[:block_size]) {
	if subtle.inexact_overlap(dst[..block_size], src[..block_size]) {
		panic('crypto.aes: invalid buffer overlap')
	}
	// for now use generic version
	encrypt_block_generic(keys.enc, mut dst, src)
}

// decrypt decrypts the first block of data in `src` to `dst`.
// NOTE: `dst` and `src` are both mutable for performance reasons.
// NOTE: `dst` and `src` must both be pre-allocated to the correct length.
// NOTE: `dst` and `src` may be the same (overlapping entirely).
// It panics after `wipe`.
pub fn (c &AesCipher) decrypt(mut dst []u8, src []u8) {
	keys := c.round_keys()
	if src.len < block_size {
		panic('crypto.aes: input not full block')
	}
	if dst.len < block_size {
		panic('crypto.aes: output not full block')
	}
	if subtle.inexact_overlap(dst[..block_size], src[..block_size]) {
		panic('crypto.aes: invalid buffer overlap')
	}
	// for now use generic version
	decrypt_block_generic(keys.dec, mut dst, src)
}
