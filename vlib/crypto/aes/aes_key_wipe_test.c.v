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
	enc := unsafe { (&u8(c.enc.data)).vbytes(c.enc.len * 4).clone() }
	dec := unsafe { (&u8(c.dec.data)).vbytes(c.dec.len * 4).clone() }
	return enc, dec
}

fn add_round_key_patterns(key []u8) {
	enc, dec := round_key_bytes(key)
	add_pattern(enc)
	add_pattern(dec)
}

fn test_key_scan_sees_the_round_keys() {
	key := []u8{len: 32, init: u8(index * 7 + 1)}
	C.key_scan_reset()
	add_round_key_patterns(key)
	C.key_scan_begin()
	mut block := new_cipher(key) or { panic(err) }
	assert C.key_scan_end() == 0b1111, 'the round keys are not where this test looks'
	if mut block is AesCipher {
		unsafe { block.free() }
	}
}

fn test_cipher_free_leaves_no_key() {
	for n in [16, 24, 32] {
		key := []u8{len: n, init: u8(index * 7 + 1)}
		C.key_scan_reset()
		add_round_key_patterns(key)
		C.key_scan_begin()
		mut block := new_cipher(key) or { panic(err) }
		if mut block is AesCipher {
			unsafe { block.free() }
		}
		found := C.key_scan_end()
		assert found == 0, '${n} byte key: found ${found:b}'
	}
}

fn test_gcm_free_leaves_no_key() {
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
		unsafe { g.free() }
		found := C.key_scan_end()
		assert found == 0, '${n} byte key: found ${found:b}'
		if mut reference is AesCipher {
			unsafe { reference.free() }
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
		unsafe { block.free() }
	}
	mut out := a.clone()
	out << r
	return out
}

fn test_key_wrap_leaves_no_key() {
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

fn test_gcm_free_releases_the_cipher() {
	C.key_scan_reset()
	C.key_scan_begin()
	mut g := new_aes_gcm([]u8{len: 16, init: u8(index + 1)}) or { panic(err) }
	cipher := voidptr(g.block as &AesCipher)
	assert C.key_scan_is_live(cipher) == 1, 'the cipher is not where this test looks'
	unsafe { g.free() }
	assert C.key_scan_is_live(cipher) == 0, 'free did not release the cipher'
	C.key_scan_end()
}

fn test_gcm_free_twice_is_safe() {
	mut g := new_aes_gcm([]u8{len: 16, init: u8(index + 1)}) or { panic(err) }
	unsafe {
		g.free()
		g.free()
	}
	if _ := g.encrypt([u8(1)], []u8{len: gcm_nonce_size}, []u8{}) {
		assert false, 'encrypt must fail after free'
	}
}
