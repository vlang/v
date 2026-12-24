// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module aes

import crypto.cipher
import crypto.subtle

// The default initial value from RFC 3394, section 2.2.3.1.
const key_wrap_iv = [u8(0xa6), 0xa6, 0xa6, 0xa6, 0xa6, 0xa6, 0xa6, 0xa6]

fn check_key_wrap_kek(kek []u8) ! {
	match kek.len {
		16, 24, 32 {}
		else {
			return error('aes: invalid KEK length ${kek.len} (must be 16, 24 or 32 bytes)')
		}
	}
}

// wipe_key_wrap_cipher wipes the round keys of the KEK, then releases them and the cipher, as
// `AesGcm.wipe` does. `block` must not be used after it.
fn wipe_key_wrap_cipher(mut block cipher.Block) {
	// A copy of the interface value, not of the cipher: it points at the same `AesCipher`.
	b := block
	if b is AesCipher {
		mut c := b as &AesCipher
		keys := c.keys
		unsafe { c.wipe() }
		// The caller made the cipher and holds the only handle to it.
		$if !prealloc {
			unsafe {
				free(keys)
				free(c)
			}
		}
	}
}

// xor_key_wrap_counter XORs the 64-bit big-endian counter `t` into `a`.
fn xor_key_wrap_counter(mut a []u8, t u64) {
	for i in 0 .. 8 {
		a[i] ^= u8(t >> ((7 - i) * 8))
	}
}

// key_wrap wraps `plaintext` with the key-encryption key `kek` using AES Key Wrap (RFC 3394).
// `kek` must be 16, 24 or 32 bytes, and `plaintext` must be a multiple of 8 bytes with at
// least 16 bytes. The returned ciphertext is 8 bytes longer than `plaintext`.
pub fn key_wrap(kek []u8, plaintext []u8) ![]u8 {
	check_key_wrap_kek(kek)!
	if plaintext.len < 16 || plaintext.len % 8 != 0 {
		return error('aes: invalid plaintext length ${plaintext.len} (must be a multiple of 8 and at least 16 bytes)')
	}
	mut block := new_cipher(kek)!
	defer {
		wipe_key_wrap_cipher(mut block)
	}
	n := plaintext.len / 8
	mut a := key_wrap_iv.clone()
	mut r := plaintext.clone()
	mut input := []u8{len: block_size}
	mut b := []u8{len: block_size}
	for j in 0 .. 6 {
		for i in 0 .. n {
			copy(mut input[..8], a)
			copy(mut input[8..], r[i * 8..(i + 1) * 8])
			block.encrypt(mut b, input)
			a = b[..8].clone()
			xor_key_wrap_counter(mut a, u64(n * j + i + 1))
			copy(mut r[i * 8..(i + 1) * 8], b[8..])
		}
	}
	mut out := []u8{len: plaintext.len + 8}
	copy(mut out[..8], a)
	copy(mut out[8..], r)
	return out
}

// key_unwrap unwraps `wrapped` with the key-encryption key `kek` using AES Key Wrap (RFC 3394).
// `kek` must be 16, 24 or 32 bytes, and `wrapped` must be a multiple of 8 bytes with at
// least 24 bytes. An error is returned when the integrity check fails, e.g. for tampered input.
pub fn key_unwrap(kek []u8, wrapped []u8) ![]u8 {
	check_key_wrap_kek(kek)!
	if wrapped.len < 24 || wrapped.len % 8 != 0 {
		return error('aes: invalid wrapped length ${wrapped.len} (must be a multiple of 8 and at least 24 bytes)')
	}
	mut block := new_cipher(kek)!
	defer {
		wipe_key_wrap_cipher(mut block)
	}
	n := wrapped.len / 8 - 1
	mut a := wrapped[..8].clone()
	mut r := wrapped[8..].clone()
	mut input := []u8{len: block_size}
	mut b := []u8{len: block_size}
	defer {
		// After the last step, `b` holds the first 8 bytes of the key.
		subtle.secure_zero(mut b)
	}
	for j := 5; j >= 0; j-- {
		for i := n - 1; i >= 0; i-- {
			mut a_xor := a.clone()
			xor_key_wrap_counter(mut a_xor, u64(n * j + i + 1))
			copy(mut input[..8], a_xor)
			copy(mut input[8..], r[i * 8..(i + 1) * 8])
			block.decrypt(mut b, input)
			a = b[..8].clone()
			copy(mut r[i * 8..(i + 1) * 8], b[8..])
		}
	}
	if subtle.constant_time_compare(a, key_wrap_iv) != 1 {
		// `r` holds the unwrapped key, which is not returned.
		subtle.secure_zero(mut r)
		return error('aes: key unwrap failed: integrity check mismatch')
	}
	return r
}
