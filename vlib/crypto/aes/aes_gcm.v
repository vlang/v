// Copyright (c) 2026 blackshirt. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// AES-GCM (NIST SP 800-38D) built on top of the pure-V `crypto.aes` block
// cipher. Its build to support for QUIC protocol and another cases.
// QUIC (RFC 9001) mandates AES-128-GCM for Initial packets and allows
// AES-128-GCM / AES-256-GCM for 1-RTT packets. The GHASH multiplication uses
// the straightforward bit-by-bit algorithm, which is constant in structure and
// easy to audit (performance is adequate for handshakes and modest streams).
module aes

import crypto.cipher
import crypto.subtle

// gcm_tag_size is the size of the GCM authentication tag in bytes.
pub const gcm_tag_size = 16

// gcm_nonce_size is the size of the GCM nonce in bytes (only support 96-bit nonce variant).
pub const gcm_nonce_size = 12

const gcm_used_after_wipe = 'AES-GCM: used after wipe, or not made by new_aes_gcm'

// maximum plaintext length per invocation GCM: MUST be <= 2^36 - 32 octets.
const max_plaintext_size = u64(1) << 36 - 32

// maximum ciphertext length per invocation GCM: MUST be <= 2^36 - 16 octets.
const max_ciphertext_size = u64(1) << 36 - 16

// maximum length of additional authenticated data. Even technically its was not limited,
// we give it a limit to reduce the risk. Intended purposes of additional data was
// as an additional authenticated data included into output, not act as a primary input.
const max_aad_size = max_u32

// AesGcm is AES-GCM for one key. Every copy of an `AesGcm` value shares one state, so `wipe`
// through any of them stops them all.
@[heap; noinit]
pub struct AesGcm implements cipher.AEAD {
mut:
	state &GcmState = unsafe { nil }
}

// GcmState is the state that every copy of one `AesGcm` shares.
@[heap]
struct GcmState {
mut:
	// cipher is nil after `wipe`.
	cipher &AesCipher = unsafe { nil }
	h      [16]u8 // GHASH subkey H = E(K, 0^128)
	// wiped is set by `wipe`, after which `encrypt` and `decrypt` fail
	wiped bool
}

// new_aes_gcm builds AES-GCM state for a 16, 24 or 32-byte key.
pub fn new_aes_gcm(key []u8) !&AesGcm {
	if key.len != 16 && key.len != 24 && key.len != 32 {
		return error('AES-GCM key must be 16, 24 or 32 bytes, got ${key.len}')
	}
	mut s := &GcmState{
		cipher: new_cipher_generic(key)
	}
	// H is computed in place: a local array that is sliced here is copied to the heap,
	// where `wipe` does not wipe it.
	zero := [16]u8{}
	s.cipher.encrypt(mut s.h[..], zero[..])
	return &AesGcm{
		state: s
	}
}

// wipe wipes the round keys and the GHASH subkey of `g`, which are equivalent to the key, then
// releases the cipher. It acts for every copy of `g`: `encrypt` and `decrypt` return an error
// after it through any of them, and a second call through any of them does nothing. With
// `-prealloc` the cipher is wiped but not released. The state the copies share stays allocated,
// with nothing secret left in it; the caller still owns the `&AesGcm` itself.
@[unsafe]
pub fn (mut g AesGcm) wipe() {
	mut s := g.state
	if s == unsafe { nil } || s.wiped {
		return
	}
	s.wiped = true
	// unsafe: `s.h` is 16 bytes inside `s`.
	unsafe { subtle.secure_zero_memory(&s.h[0], s.h.len) }
	mut c := s.cipher
	s.cipher = unsafe { nil }
	keys := c.keys
	unsafe { c.wipe() }
	// `new_aes_gcm` made the cipher, and only this state points at it.
	$if !prealloc {
		unsafe {
			free(keys)
			free(c)
		}
	}
}

// live_state returns the state of `g`, or an error after `wipe` or for an `AesGcm` that
// `new_aes_gcm` did not make.
fn (g &AesGcm) live_state() !&GcmState {
	s := g.state
	if s == unsafe { nil } || s.wiped {
		return error(gcm_used_after_wipe)
	}
	return s
}

// nonce_size returns the size of nonce (in bytes).
pub fn (g &AesGcm) nonce_size() int {
	return gcm_nonce_size
}

// overhead returns the maximum difference between the lengths of a plaintext and its ciphertext.
pub fn (g &AesGcm) overhead() int {
	return gcm_tag_size
}

// encrypt encrypts `plaintext` with the given 12-byte `nonce` and additional
// authenticated data `ad`, returning ciphertext with the 16-byte tag appended.
// It returns an error after `wipe`.
@[direct_array_access]
pub fn (g &AesGcm) encrypt(plaintext []u8, nonce []u8, ad []u8) ![]u8 {
	st := g.live_state()!
	// In V language, unlike C and Go, int is always a 32 bit integer, so technically safe
	// to assume if the arrays length not would exceed 32-bit integer (its maybe changed on the future).
	// For safety purposes, we check agains the limit.
	if u64(plaintext.len) > max_plaintext_size {
		return error('AES-GCM encrypt: plaintext size exceed the limit')
	}
	if u64(ad.len) > max_aad_size {
		return error('AES-GCM encrypt: additional data size exceed the limit')
	}
	if nonce.len != gcm_nonce_size {
		return error('AES-GCM nonce must be ${gcm_nonce_size} bytes')
	}
	j0 := j0_from_nonce(nonce)
	mut ctr := j0
	inc32(mut ctr)

	// The output buffer owns both the ciphertext and the appended tag, so the
	// counter-mode pass writes straight into it (no throwaway ciphertext).
	mut out := []u8{len: plaintext.len + gcm_tag_size}
	st.gctr(mut out[..plaintext.len], ctr, plaintext)

	mut s := [16]u8{}
	st.ghash_update(mut s, ad)
	st.ghash_update(mut s, out[..plaintext.len])
	st.ghash_block(mut s, len_block(ad.len, plaintext.len))

	// ks = E(K, J0) gives H back with the public tag, and slicing puts it on the heap: wipe it.
	mut ks := [16]u8{}
	st.cipher.encrypt(mut ks[..], j0[..])
	for i in 0 .. block_size {
		out[plaintext.len + i] = s[i] ^ ks[i]
	}
	unsafe { subtle.secure_zero_memory(&ks[0], ks.len) }
	return out
}

// decrypt verifies and decrypts `ciphertext` (which must include the trailing
// 16-byte tag) using `nonce` and additional authenticated data `ad`.
// It returns an error after `wipe`.
@[direct_array_access]
pub fn (g &AesGcm) decrypt(ciphertext []u8, nonce []u8, ad []u8) ![]u8 {
	st := g.live_state()!
	// Check the array size for safety
	if u64(ciphertext.len) > max_ciphertext_size {
		return error('AES-GCM decrypt: ciphertext size exceed the limit')
	}
	if u64(ad.len) > max_aad_size {
		return error('AES-GCM decrypt: additional data size exceed the limit')
	}
	if nonce.len != gcm_nonce_size {
		return error('AES-GCM nonce must be ${gcm_nonce_size} bytes')
	}
	if ciphertext.len < gcm_tag_size {
		return error('AES-GCM ciphertext shorter than tag')
	}
	ct := ciphertext[..ciphertext.len - gcm_tag_size]
	tag := ciphertext[ciphertext.len - gcm_tag_size..]
	j0 := j0_from_nonce(nonce)

	mut s := [16]u8{}
	st.ghash_update(mut s, ad)
	st.ghash_update(mut s, ct)
	st.ghash_block(mut s, len_block(ad.len, ct.len))

	// ks = E(K, J0) and the expected tag give H back with public data. Slicing puts ks on the heap,
	// and a fixed array passed as a slice would be copied there, so `expected` is an array: wipe
	// both before either return.
	mut expected := []u8{len: block_size}
	mut ks := [16]u8{}
	st.cipher.encrypt(mut ks[..], j0[..])
	for i in 0 .. block_size {
		expected[i] = s[i] ^ ks[i]
	}
	// constant_time_compare returns 1 when the tags match and 0 when they differ.
	// unsafe: a view of `expected`, not a copy, so that the wipe below reaches every byte.
	tag_ok := subtle.constant_time_compare(unsafe { expected[..] }, tag)
	unsafe { subtle.secure_zero_memory(&ks[0], ks.len) }
	subtle.secure_zero(mut expected)
	if tag_ok == 0 {
		return error('AES-GCM authentication failed')
	}
	mut ctr := j0
	inc32(mut ctr)
	mut out := []u8{len: ct.len}
	st.gctr(mut out, ctr, ct)
	return out
}

// ghash_update feeds `data` into the running GHASH value `acc`, zero-padding the
// final partial block as GCM requires.
@[direct_array_access]
fn (s &GcmState) ghash_update(mut acc [16]u8, data []u8) {
	mut off := 0
	for off < data.len {
		mut blk := [16]u8{}
		n := if data.len - off < block_size { data.len - off } else { block_size }
		for j in 0 .. n {
			blk[j] = data[off + j]
		}
		s.ghash_block(mut acc, blk)
		off += block_size
	}
}

// ghash_block absorbs one full 16-byte block into the running GHASH value.
@[direct_array_access]
fn (s &GcmState) ghash_block(mut acc [16]u8, block [16]u8) {
	for j in 0 .. block_size {
		acc[j] ^= block[j]
	}
	acc = gf_mult(acc, s.h)
}

// gctr applies the GCM counter mode to `input` starting from counter block
// `icb`, writing the keystream-XORed output into `out`.
@[direct_array_access]
fn (s &GcmState) gctr(mut out []u8, icb [16]u8, input []u8) {
	if input.len == 0 {
		return
	}
	mut ctr := icb
	mut ks := [16]u8{}
	mut off := 0
	for off < input.len {
		s.cipher.encrypt(mut ks[..], ctr[..])
		n := if input.len - off < block_size { input.len - off } else { block_size }
		for j in 0 .. n {
			out[off + j] = input[off + j] ^ ks[j]
		}
		inc32(mut ctr)
		off += block_size
	}
	// The keystream gives the input back from the output, and slicing puts it on the heap.
	unsafe { subtle.secure_zero_memory(&ks[0], ks.len) }
}

// Helpers

// gf_mult multiplies two 16-byte blocks in GF(2^128) using the reduction
// polynomial from NIST SP 800-38D (the bit-reflected x^128 + x^7 + x^2 + x + 1).
@[direct_array_access]
fn gf_mult(x [16]u8, y [16]u8) [16]u8 {
	mut z := [16]u8{}
	mut v := y

	// Process all 128 bits
	for i in 0 .. 128 {
		// Extract bit i from x (MSB first, left to right)
		// byte index: i >> 3 or (i / 8)
		// bit position: 7 - (i & 7) (7, 6, 5, ..., 0)
		bit := (x[i >> 3] >> (7 - u8(i & 7))) & 1

		// Create constant-time mask
		// If bit = 1: mask = 0xFF (all 1s)
		// If bit = 0: mask = 0x00 (all 0s)
		// This is constant-time: -(i8(bit)) produces correct result
		mask := u8(-(i8(bit)))

		// Conditional XOR: z ^= v * bit (constant-time)
		// Instead of: if bit == 1 { z[j] ^= v[j] }
		// We do:      z[j] ^= (v[j] & mask)
		for j in 0 .. block_size {
			z[j] ^= (v[j] & mask)
		}

		// Right shift v by 1 bit (always performed)
		// This is constant-time - no branches
		lsb := v[15] & 1 // Save LSB before shift

		for j := 15; j > 0; j-- {
			v[j] = (v[j] >> 1) | ((v[j - 1] & 1) << 7)
		}
		v[0] >>= 1

		// Polynomial reduction (constant-time)
		// If lsb = 1: v[0] ^= 0xe1
		// If lsb = 0: v[0] unchanged
		// Polynomial: x^128 + x^7 + x^2 + x + 1 = 0xe1 in lowest bits
		//
		// Instead of: if lsb == 1 { v[0] ^= 0xe1 }
		// We do:      v[0] ^= (0xe1 & mask_for_lsb)
		red_mask := u8(-(i8(lsb)))
		v[0] ^= (0xe1 & red_mask)
	}
	return z
}

// inc32 increments the last 32 bits of the 16-byte counter block in place.
@[direct_array_access]
fn inc32(mut ctr [16]u8) {
	mut c := (u32(ctr[12]) << 24) | (u32(ctr[13]) << 16) | (u32(ctr[14]) << 8) | u32(ctr[15])
	// detect for wrapping u32 counter
	if (c + 1) == 0 {
		panic('AES-GCM: inc32 overflow the counter')
	}
	c += 1
	ctr[12] = u8(c >> 24)
	ctr[13] = u8(c >> 16)
	ctr[14] = u8(c >> 8)
	ctr[15] = u8(c)
}

// len_block returns the GHASH length block: the bit lengths of the AAD and the
// ciphertext, each encoded as a big-endian 64-bit integer.
fn len_block(ad_len int, ct_len int) [16]u8 {
	a := u64(ad_len) * 8
	c := u64(ct_len) * 8
	mut b := [16]u8{}
	for i in 0 .. 8 {
		b[7 - i] = u8(a >> (8 * u32(i)))
		b[15 - i] = u8(c >> (8 * u32(i)))
	}
	return b
}

// j0 derives the pre-counter block for a 96-bit nonce: nonce || 0^31 || 1.
@[direct_array_access]
fn j0_from_nonce(nonce []u8) [16]u8 {
	mut j := [16]u8{}
	for i in 0 .. 12 {
		j[i] = nonce[i]
	}
	j[15] = 1
	return j
}
