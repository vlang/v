// vtest build: !sanitized_job?
// vtest vflags: -gc none -d track_heap
// Looks for copies of AES keys that the cipher, AES-GCM and key wrapping leave in heap memory,
// live or released. See crypto/subtle/testdata/key_scan.c for how the search works.
module aes

import crypto.subtle

#flag @VEXEROOT/vlib/crypto/subtle/testdata/key_scan.o
#include "@VEXEROOT/vlib/builtin/track_heap_decls.h"

@[c_extern]
fn C.key_scan_reset()

@[c_extern]
fn C.key_scan_add(pattern voidptr, size i32)

@[c_extern]
fn C.key_scan_begin()

@[c_extern]
fn C.key_scan_end() u64

@[c_extern]
fn C.key_scan_is_live(pointer voidptr) int

// part_size is how many bytes of a secret have to be in one place to count as a copy of it.
const part_size = 12

// add_pattern registers the first and the last part of `secret`.
fn add_pattern(secret []u8) {
	assert secret.len >= part_size
	C.key_scan_add(secret.data, part_size)
	last := secret[secret.len - part_size..].clone()
	C.key_scan_add(last.data, part_size)
}

// round_key_bytes returns the bytes of the encryption and decryption round keys for `key`.
fn round_key_bytes(key []u8) ([]u8, []u8) {
	block := new_cipher(key) or { panic(err) }
	c := block as &AesCipher
	enc := unsafe { (&u8(c.keys.enc.data)).vbytes(c.keys.enc.len * 4).clone() }
	dec := unsafe { (&u8(c.keys.dec.data)).vbytes(c.keys.dec.len * 4).clone() }
	return enc, dec
}

fn add_round_key_patterns(key []u8) {
	enc, dec := round_key_bytes(key)
	add_pattern(enc)
	add_pattern(dec)
}

// skip_prealloc reports whether to skip: with `-prealloc` the allocation hooks see the arena's
// blocks, not the cipher's memory, so the controls fail and a search that finds nothing proves
// nothing. aes_free_test.v checks the wipe under `-prealloc`.
fn skip_prealloc() bool {
	$if prealloc {
		eprintln('skipping: the heap search cannot see into -prealloc arenas')
		return true
	}
	return false
}

fn test_key_scan_sees_the_round_keys() {
	if skip_prealloc() {
		return
	}
	key := []u8{len: 32, init: u8(index * 7 + 1)}
	C.key_scan_reset()
	add_round_key_patterns(key)
	C.key_scan_begin()
	mut block := new_cipher(key) or { panic(err) }
	assert C.key_scan_end() == 0b1111, 'the round keys are not where this test looks'
	if mut block is AesCipher {
		unsafe { block.wipe() }
	}
}

fn test_cipher_wipe_leaves_no_key() {
	if skip_prealloc() {
		return
	}
	for n in [16, 24, 32] {
		key := []u8{len: n, init: u8(index * 7 + 1)}
		C.key_scan_reset()
		add_round_key_patterns(key)
		C.key_scan_begin()
		mut block := new_cipher(key) or { panic(err) }
		if mut block is AesCipher {
			unsafe { block.wipe() }
		}
		found := C.key_scan_end()
		assert found == 0, '${n} byte key: found ${found:b}'
	}
}

fn test_gcm_wipe_leaves_no_key() {
	if skip_prealloc() {
		return
	}
	for n in [16, 24, 32] {
		key := []u8{len: n, init: u8(index * 7 + 1)}
		mut h := [16]u8{}
		zero := [16]u8{}
		mut reference := new_cipher(key) or { panic(err) }
		reference.encrypt(mut h[..], zero[..])
		C.key_scan_reset()
		add_round_key_patterns(key)
		C.key_scan_add(&h[0], 16)
		C.key_scan_begin()
		mut g := new_aes_gcm(key) or { panic(err) }
		nonce := []u8{len: gcm_nonce_size, init: u8(index)}
		ciphertext := g.encrypt('message'.bytes(), nonce, []u8{}) or { panic(err) }
		assert g.decrypt(ciphertext, nonce, []u8{}) or { panic(err) } == 'message'.bytes()
		unsafe { g.wipe() }
		found := C.key_scan_end()
		assert found == 0, '${n} byte key: found ${found:b}'
		if mut reference is AesCipher {
			unsafe { reference.wipe() }
		}
	}
}

fn xor_blocks(a []u8, b []u8) []u8 {
	return []u8{len: a.len, init: a[index] ^ b[index]}
}

// GCM's working values give the key back with public data: E(K, J0) beside the public tag yields
// H, and so do the GHASH value S and the correct tag of a rejected message. The last keystream
// block, which counter mode leaves in its buffer, gives the plaintext back from the ciphertext.
fn test_gcm_leaves_no_working_value() {
	if skip_prealloc() {
		return
	}
	for n in [16, 24, 32] {
		key := []u8{len: n, init: u8(index * 7 + 1)}
		nonce := []u8{len: gcm_nonce_size, init: u8(index)}
		plaintext := 'a message of some length, 40 bytes long'.bytes()
		mut j0 := []u8{len: block_size}
		copy(mut j0, nonce)
		j0[15] = 1
		// 40 bytes take the counters 2, 3 and 4
		mut ctr_last := j0.clone()
		ctr_last[15] = 4
		mut reference := new_cipher(key) or { panic(err) }
		mut ekj0 := []u8{len: block_size}
		reference.encrypt(mut ekj0, j0)
		mut ks_last := []u8{len: block_size}
		reference.encrypt(mut ks_last, ctr_last)
		mut ref_gcm := new_aes_gcm(key) or { panic(err) }
		good := ref_gcm.encrypt(plaintext, nonce, []u8{}) or { panic(err) }
		mut changed := plaintext.clone()
		changed[0] ^= 0x55
		forged_full := ref_gcm.encrypt(changed, nonce, []u8{}) or { panic(err) }
		forged_tag := forged_full[forged_full.len - gcm_tag_size..].clone()
		good_tag := good[good.len - gcm_tag_size..].clone()
		// the message as sent, with its first byte changed: its correct tag is `forged_tag`
		mut tampered := good.clone()
		tampered[0] ^= 0x55
		C.key_scan_reset()
		add_pattern(ekj0)
		add_pattern(forged_tag)
		add_pattern(xor_blocks(good_tag, ekj0))
		add_pattern(xor_blocks(forged_tag, ekj0))
		add_pattern(ks_last)
		C.key_scan_begin()
		mut g := new_aes_gcm(key) or { panic(err) }
		ciphertext := g.encrypt(plaintext, nonce, []u8{}) or { panic(err) }
		assert ciphertext == good
		assert g.decrypt(ciphertext, nonce, []u8{}) or { panic(err) } == plaintext
		if _ := g.decrypt(tampered, nonce, []u8{}) {
			assert false, 'a changed message must not decrypt'
		}
		unsafe { g.wipe() }
		found := C.key_scan_end()
		assert found == 0, '${n} byte key: found ${found:b}'
		unsafe {
			ref_gcm.wipe()
		}
		if mut reference is AesCipher {
			unsafe { reference.wipe() }
		}
	}
}

// wrap_with_iv is RFC 3394's wrapping with the initial value `iv`, for the test of a failed unwrap.
fn wrap_with_iv(kek []u8, plaintext []u8, iv []u8) []u8 {
	mut block := new_cipher(kek) or { panic(err) }
	n := plaintext.len / 8
	mut a := iv.clone()
	mut r := plaintext.clone()
	mut b := []u8{len: block_size}
	for j in 0 .. 6 {
		for i in 0 .. n {
			mut input := a.clone()
			input << r[i * 8..(i + 1) * 8]
			block.encrypt(mut b, input)
			a = b[..8].clone()
			xor_key_wrap_counter(mut a, u64(n * j + i + 1))
			copy(mut r[i * 8..(i + 1) * 8], b[8..])
		}
	}
	if mut block is AesCipher {
		unsafe { block.wipe() }
	}
	mut out := a.clone()
	out << r
	return out
}

fn test_key_wrap_leaves_no_key() {
	if skip_prealloc() {
		return
	}
	for n in [16, 24, 32] {
		kek := []u8{len: n, init: u8(index * 7 + 1)}
		secret := []u8{len: 32, init: u8(index * 3 + 2)}
		C.key_scan_reset()
		add_round_key_patterns(kek)
		add_pattern(secret)
		// `key_unwrap`'s last block holds the first 8 bytes of the key, too few for `add_pattern`.
		C.key_scan_add(secret.data, 8)
		C.key_scan_begin()
		wrapped := key_wrap(kek, secret) or { panic(err) }
		found := C.key_scan_end()
		assert found == 0, 'wrap, ${n} byte KEK: found ${found:b}'

		C.key_scan_begin()
		mut unwrapped := key_unwrap(kek, wrapped) or { panic(err) }
		assert unwrapped == secret
		// The result is the caller's. Wipe it, so that only copies made elsewhere are found.
		subtle.secure_zero(mut unwrapped)
		found_unwrap := C.key_scan_end()
		assert found_unwrap == 0, 'unwrap, ${n} byte KEK: found ${found_unwrap:b}'

		// A key wrapped with another initial value, such as the one of RFC 5649, fails the
		// integrity check after it has been decrypted in memory.
		other := wrap_with_iv(kek, secret, [u8(0xa6), 0x59, 0x59, 0xa6, 0, 0, 0, 32])
		C.key_scan_begin()
		if _ := key_unwrap(kek, other) {
			assert false, 'a key wrapped with another initial value must not unwrap'
		}
		found_failed := C.key_scan_end()
		assert found_failed == 0, 'failed unwrap, ${n} byte KEK: found ${found_failed:b}'
	}
}

fn test_gcm_wipe_releases_the_cipher() {
	if skip_prealloc() {
		return
	}
	C.key_scan_reset()
	C.key_scan_begin()
	mut g := new_aes_gcm([]u8{len: 16, init: u8(index + 1)}) or { panic(err) }
	c := g.state.cipher
	cipher, keys := voidptr(c), voidptr(c.keys)
	assert C.key_scan_is_live(cipher) == 1, 'the cipher is not where this test looks'
	assert C.key_scan_is_live(keys) == 1, 'the round keys are not where this test looks'
	unsafe { g.wipe() }
	assert C.key_scan_is_live(cipher) == 0, 'wipe did not release the cipher'
	assert C.key_scan_is_live(keys) == 0, 'wipe did not release the round keys'
	C.key_scan_end()
}

fn test_cipher_wipe_releases_the_round_keys() {
	if skip_prealloc() {
		return
	}
	C.key_scan_reset()
	C.key_scan_begin()
	mut block := new_cipher([]u8{len: 16, init: u8(index + 1)}) or { panic(err) }
	c := block as &AesCipher
	enc, dec := c.keys.enc.data, c.keys.dec.data
	assert C.key_scan_is_live(enc) == 1 && C.key_scan_is_live(dec) == 1, 'the round keys are not where this test looks'
	if mut block is AesCipher {
		unsafe { block.wipe() }
	}
	assert C.key_scan_is_live(enc) == 0, 'wipe did not release the encryption round keys'
	assert C.key_scan_is_live(dec) == 0, 'wipe did not release the decryption round keys'
	C.key_scan_end()
}

// key_wrap and key_unwrap make a cipher of their own for the KEK and hold its only handle: the
// helper they wipe it with must release the cipher and its round keys too, as AES-GCM does.
fn test_key_wrap_cipher_wipe_releases_the_cipher() {
	if skip_prealloc() {
		return
	}
	C.key_scan_reset()
	C.key_scan_begin()
	mut block := new_cipher([]u8{len: 16, init: u8(index + 1)}) or { panic(err) }
	c := block as &AesCipher
	cipher, keys := voidptr(c), voidptr(c.keys)
	assert C.key_scan_is_live(cipher) == 1, 'the cipher is not where this test looks'
	assert C.key_scan_is_live(keys) == 1, 'the round keys are not where this test looks'
	wipe_key_wrap_cipher(mut block)
	assert C.key_scan_is_live(cipher) == 0, 'the key wrap helper did not release the cipher'
	assert C.key_scan_is_live(keys) == 0, 'the key wrap helper did not release the round keys'
	C.key_scan_end()
}

// gcm_h returns the GHASH subkey H = E(K, 0^128) for `key`, computed with a cipher of its own.
fn gcm_h(key []u8) [16]u8 {
	mut h := [16]u8{}
	zero := [16]u8{}
	mut reference := new_cipher(key) or { panic(err) }
	reference.encrypt(mut h[..], zero[..])
	if mut reference is AesCipher {
		unsafe { reference.wipe() }
	}
	return h
}

// GcmHolder keeps a value copy of an AesGcm in heap memory.
struct GcmHolder {
mut:
	g AesGcm
}

// A value copy of an AesGcm (`*g`, or a field that holds one) must behave like the original
// after `wipe` through either of them: encrypt and decrypt return the error, a second wipe through
// the other one does nothing, and nothing points at memory that `wipe` released.
fn test_gcm_copy_after_wipe() {
	for n in [16, 24, 32] {
		key := []u8{len: n, init: u8(index * 7 + 1)}
		nonce := []u8{len: gcm_nonce_size}
		for wiped_first in ['original', 'copy'] {
			mut g := new_aes_gcm(key) or { panic(err) }
			mut holder := &GcmHolder{
				g: *g
			}
			if wiped_first == 'original' {
				unsafe { g.wipe() }
			} else {
				unsafe { holder.g.wipe() }
			}
			// Another cipher, whose round keys start with 0x5a5a5a5a, takes any memory that
			// the wipe released and something still points at.
			other := new_aes_gcm([]u8{len: 16, init: 0x5a}) or { panic(err) }
			assert !'${g}'.contains('1515870810'), '${n} ${wiped_first}: the wiped AesGcm shows another cipher'
			assert !'${holder.g}'.contains('1515870810'), '${n} ${wiped_first}: the copy shows another cipher'
			for which, h in [g, &holder.g] {
				if _ := h.encrypt([u8(1)], nonce, []u8{}) {
					assert false, '${n} ${wiped_first}: encrypt through handle ${which} did not fail'
				}
				if _ := h.decrypt([]u8{len: 20}, nonce, []u8{}) {
					assert false, '${n} ${wiped_first}: decrypt through handle ${which} did not fail'
				}
			}
			unsafe {
				g.wipe()
				holder.g.wipe()
			}
			assert other.encrypt([u8(1)], nonce, []u8{}) or { panic(err) }.len == 17
		}
	}
}

// After `wipe` through the original, a copy of an AesGcm in heap memory must not keep H.
fn test_gcm_copy_keeps_no_h() {
	if skip_prealloc() {
		return
	}
	for n in [16, 24, 32] {
		key := []u8{len: n, init: u8(index * 7 + 1)}
		h := gcm_h(key)
		C.key_scan_reset()
		C.key_scan_add(&h[0], 16)
		C.key_scan_begin()
		mut g := new_aes_gcm(key) or { panic(err) }
		holder := &GcmHolder{
			g: *g
		}
		unsafe { g.wipe() }
		found := C.key_scan_end()
		assert found == 0, '${n} byte key: H stays in the copy at ${voidptr(holder)}'
	}
}

fn test_gcm_wipe_twice_is_safe() {
	mut g := new_aes_gcm([]u8{len: 16, init: u8(index + 1)}) or { panic(err) }
	unsafe {
		g.wipe()
		g.wipe()
	}
	if _ := g.encrypt([u8(1)], []u8{len: gcm_nonce_size}, []u8{}) {
		assert false, 'encrypt must fail after wipe'
	}
}
