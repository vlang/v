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

const used_after_free = 'crypto.aes: cipher used after free, or not made by new_cipher'

// AesCipher represents an AES encryption using a particular key.
// It follows the API of golang's `cipher.Block` and is designed to
// handle only one block of data at a time. In most cases, you
// probably want to encrypt and decrypt using [[AesCbc](#AesCbc)]
//
// Its round keys are equivalent to the key. Call `free` to wipe them when you are done with the
// key, for example with `if mut block is aes.AesCipher { unsafe { block.free() } }`.
@[noinit]
pub struct AesCipher {
	block_size int = block_size
mut:
	enc []u32
	dec []u32
}

// free wipes the round keys of `c`, which are equivalent to the key, then releases them.
// Do not use `c` after calling free: `encrypt` and `decrypt` panic then. A copy of `c` made before
// does not panic: it still points at the round keys, which free wiped and released, so it reads
// released memory.
@[unsafe]
pub fn (mut c AesCipher) free() {
	// unsafe: each array owns `len` words.
	unsafe {
		subtle.secure_zero_memory(c.enc.data, c.enc.len * int(sizeof(u32)))
		subtle.secure_zero_memory(c.dec.data, c.dec.len * int(sizeof(u32)))
	}
	$if prealloc {
		// The memory is not released. Empty arrays make a later use panic.
		c.enc = []u32{}
		c.dec = []u32{}
		return
	}
	c.enc.free()
	c.dec.free()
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
// It panics after `free`.
pub fn (c &AesCipher) encrypt(mut dst []u8, src []u8) {
	if c.enc.len == 0 {
		panic(used_after_free)
	}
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
	encrypt_block_generic(c.enc, mut dst, src)
}

// decrypt decrypts the first block of data in `src` to `dst`.
// NOTE: `dst` and `src` are both mutable for performance reasons.
// NOTE: `dst` and `src` must both be pre-allocated to the correct length.
// NOTE: `dst` and `src` may be the same (overlapping entirely).
// It panics after `free`.
pub fn (c &AesCipher) decrypt(mut dst []u8, src []u8) {
	if c.dec.len == 0 {
		panic(used_after_free)
	}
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
	decrypt_block_generic(c.dec, mut dst, src)
}
