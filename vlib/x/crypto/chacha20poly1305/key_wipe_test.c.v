// vtest build: !sanitized_job?
// vtest vflags: -gc none -d track_heap
// Looks for copies of keys that the one-shot functions leave in heap memory, live or released.
// See crypto/subtle/testdata/key_scan.c for how the search works.
module chacha20poly1305

import x.crypto.chacha20

#flag @VEXEROOT/vlib/crypto/subtle/testdata/key_scan.o
#include "@VEXEROOT/vlib/builtin/track_heap_decls.h"

@[c_extern]
fn C.key_scan_reset()

@[c_extern]
fn C.key_scan_add(pattern voidptr, size i32)

@[c_extern]
fn C.key_scan_begin()

@[c_extern]
fn C.key_scan_live_count() i32

@[c_extern]
fn C.key_scan_end() u64

// part_size is how many bytes of a secret have to be in one place to count as a copy of it.
const part_size = 12

// add_pattern registers the first and the last part of `secret`.
fn add_pattern(secret []u8) {
	assert secret.len >= part_size
	C.key_scan_add(secret.data, part_size)
	last := secret[secret.len - part_size..].clone()
	C.key_scan_add(last.data, part_size)
}

// skip_prealloc reports whether to skip: with `-prealloc` the allocation hooks see the arena's
// blocks, not the memory of the cipher, so a search that finds nothing proves nothing.
fn skip_prealloc() bool {
	$if prealloc {
		eprintln('skipping: the heap search cannot see into -prealloc arenas')
		return true
	}
	return false
}

// add_aead_patterns registers the key and the one-time Poly1305 key, which is the start of the
// first key stream block.
fn add_aead_patterns(key []u8, nonce []u8) ! {
	add_pattern(key)
	add_pattern(chacha20.encrypt(key, nonce, []u8{len: 32})!)
}

fn test_key_scan_sees_the_key() ! {
	if skip_prealloc() {
		return
	}
	key := []u8{len: key_size, init: u8(index * 7 + 1)}
	C.key_scan_reset()
	add_pattern(key)
	C.key_scan_begin()
	c := new(key, nonce_size)!
	assert C.key_scan_end() == 0b11, 'the key is not where this test looks'
	assert c.nonce_size() == nonce_size
}

// Each call below gets its own copies of the arguments, made before the search begins, since with
// `-autofree` a call takes over its arguments.
fn test_one_shot_functions_leave_no_key() ! {
	if skip_prealloc() {
		return
	}
	key := []u8{len: key_size, init: u8(index * 7 + 1)}
	msg := []u8{len: 150, init: u8(index)}
	for size in [orig_nonce_size, nonce_size, x_nonce_size] {
		nonce := []u8{len: size, init: u8(index + 100)}
		C.key_scan_reset()
		add_aead_patterns(key, nonce)!
		msg_a := msg.clone()
		key_a := key.clone()
		nonce_a := nonce.clone()
		C.key_scan_begin()
		ciphertext := encrypt(msg_a, key_a, nonce_a, [])!
		found := C.key_scan_end()
		assert found == 0, 'encrypt, nonce size ${size}: found ${found:b}'
		mut forged := ciphertext.clone()
		forged[forged.len - 1] ^= 1
		msg_b := ciphertext.clone()
		key_b := key.clone()
		nonce_b := nonce.clone()
		C.key_scan_begin()
		assert decrypt(msg_b, key_b, nonce_b, [])! == msg
		found_decrypt := C.key_scan_end()
		assert found_decrypt == 0, 'decrypt, nonce size ${size}: found ${found_decrypt:b}'
		msg_d := forged.clone()
		key_d := key.clone()
		nonce_d := nonce.clone()
		// the tag that a forger needs, and the message that is not authenticated
		C.key_scan_add(&ciphertext[ciphertext.len - part_size], part_size)
		C.key_scan_add(&msg[0], part_size)
		C.key_scan_begin()
		if _ := decrypt(msg_d, key_d, nonce_d, []) {
			assert false, 'a forged tag must not decrypt'
		}
		found_forged := C.key_scan_end()
		assert found_forged == 0, 'forged, nonce size ${size}: found ${found_forged:b}'
	}
}

fn test_psiv_one_shot_functions_leave_no_key() ! {
	if skip_prealloc() {
		return
	}
	key := []u8{len: key_size, init: u8(index * 7 + 1)}
	nonce := []u8{len: nonce_size, init: u8(index + 100)}
	msg := []u8{len: 150, init: u8(index)}
	C.key_scan_reset()
	// The derived keys keep bytes 12 to 32 of the key together.
	add_pattern(key[12..].clone())
	msg_a := msg.clone()
	key_a := key.clone()
	nonce_a := nonce.clone()
	C.key_scan_begin()
	ciphertext := psiv_encrypt(msg_a, key_a, nonce_a, [])!
	found := C.key_scan_end()
	assert found == 0, 'psiv_encrypt: found ${found:b}'
	mut forged := ciphertext.clone()
	forged[forged.len - 1] ^= 1
	msg_b := ciphertext.clone()
	key_b := key.clone()
	nonce_b := nonce.clone()
	C.key_scan_begin()
	assert psiv_decrypt(msg_b, key_b, nonce_b, [])! == msg
	found_decrypt := C.key_scan_end()
	assert found_decrypt == 0, 'psiv_decrypt: found ${found_decrypt:b}'
	msg_d := forged.clone()
	key_d := key.clone()
	nonce_d := nonce.clone()
	// The tag is part of what the key stream is made from, so a forged one opens to other bytes,
	// for which another tag is expected. Neither may stay behind.
	tag := forged[forged.len - tag_size..].clone()
	mut c := new_psiv(key)!
	mut opened := []u8{len: msg.len}
	psiv_encrypt_internal(mut opened, forged[..msg.len], c.enc_key, tag, nonce)!
	mut po := c.new_mac([])!
	mut expected := []u8{len: tag_size}
	psiv_gen_tag(mut expected, mut po, opened, 0, c.mac_key, nonce)
	C.key_scan_add(opened.data, part_size)
	C.key_scan_add(expected.data, part_size)
	C.key_scan_begin()
	if _ := psiv_decrypt(msg_d, key_d, nonce_d, []) {
		assert false, 'a forged tag must not decrypt'
	}
	found_forged := C.key_scan_end()
	assert found_forged == 0, 'psiv forged: found ${found_forged:b}'
}

// The first 8 bytes of a PSIV tag are the block counter, so a forged tag can make it overflow.
fn test_psiv_counter_overflow_leaves_no_plaintext_and_no_key() ! {
	if skip_prealloc() {
		return
	}
	key := []u8{len: key_size, init: u8(index * 7 + 1)}
	nonce := []u8{len: nonce_size, init: u8(index + 100)}
	tag := []u8{len: tag_size, init: 0xff}
	mut c := new_psiv(key)!
	// decrypting zeros gives the key stream; the one block is written before the error
	mut opened := []u8{len: 64}
	if _ := psiv_encrypt_internal(mut opened, []u8{len: 64}, c.enc_key, tag, nonce) {
		assert false, 'the counter must overflow'
	}
	assert opened != []u8{len: 64}
	mut forged := []u8{len: 64}
	forged << tag
	C.key_scan_reset()
	add_pattern(opened)
	// the half of the one-time key that Poly1305 stores as it is
	C.key_scan_add(&c.poly1305_key[16], part_size)
	C.key_scan_begin()
	if _ := c.decrypt(forged, nonce, []) {
		assert false, 'a forged tag must not decrypt'
	} else {
		assert err.msg() == 'counter overflowing'
	}
	found := C.key_scan_end()
	assert found == 0, 'psiv overflow: found ${found:b}'
	unsafe { c.free() }
}

// skip_block_count reports whether to skip a count of live blocks. With `-autofree` the compiler
// decides what is released, and it keeps some temporaries.
fn skip_block_count() bool {
	$if autofree {
		return true
	}
	return skip_prealloc()
}

// The limits below are what each call left on 2026-12-28, its result and error included, so a release
// that is dropped goes over the limit.
fn test_functions_release_their_memory() ! {
	if skip_block_count() {
		return
	}
	key := []u8{len: key_size, init: u8(index + 1)}
	msg := []u8{len: 150}
	ad := []u8{len: 5}
	for size in [orig_nonce_size, nonce_size, x_nonce_size] {
		nonce := []u8{len: size}
		C.key_scan_reset()
		C.key_scan_begin()
		mut sealed := encrypt(msg, key, nonce, ad)!
		a := C.key_scan_live_count()
		C.key_scan_begin()
		opened := decrypt(sealed, key, nonce, ad)!
		b := C.key_scan_live_count()
		sealed[0] ^= 1
		C.key_scan_begin()
		decrypt(sealed, key, nonce, ad) or {}
		c := C.key_scan_live_count()
		C.key_scan_end()
		assert opened == msg
		limit := if size == x_nonce_size { 3 } else { 1 }
		assert a >= 0 && a <= limit, 'encrypt, nonce size ${size}: ${a} blocks left'
		assert b >= 0 && b <= limit, 'decrypt, nonce size ${size}: ${b} blocks left'
		assert c >= 0 && c <= limit, 'forged, nonce size ${size}: ${c} blocks left'
	}
	nonce := []u8{len: nonce_size}
	C.key_scan_begin()
	mut sealed := psiv_encrypt(msg, key, nonce, ad)!
	a := C.key_scan_live_count()
	C.key_scan_begin()
	opened := psiv_decrypt(sealed, key, nonce, ad)!
	b := C.key_scan_live_count()
	sealed[0] ^= 1
	C.key_scan_begin()
	psiv_decrypt(sealed, key, nonce, ad) or {}
	c := C.key_scan_live_count()
	overflow := []u8{len: 64 + tag_size, init: 0xff}
	C.key_scan_begin()
	psiv_decrypt(overflow, key, nonce, ad) or {}
	d := C.key_scan_live_count()
	C.key_scan_end()
	assert opened == msg
	assert a >= 0 && a <= 6, 'psiv_encrypt: ${a} blocks left'
	assert b >= 0 && b <= 7, 'psiv_decrypt: ${b} blocks left'
	assert c >= 0 && c <= 6, 'psiv forged: ${c} blocks left'
	assert d >= 0 && d <= 3, 'psiv overflow: ${d} blocks left'
}
