// vtest build: !sanitized_job?
// vtest vflags: -gc none -d track_heap
// Looks for copies of keys and key stream that this module leaves in heap memory, live or released.
// See crypto/subtle/testdata/key_scan.c for how the search works.
module chacha20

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

// skip_prealloc reports whether to skip: with `-prealloc` the allocation hooks see the arena's
// blocks, not the memory of the cipher, so a search that finds nothing proves nothing.
fn skip_prealloc() bool {
	$if prealloc {
		eprintln('skipping: the heap search cannot see into -prealloc arenas')
		return true
	}
	return false
}

// add_patterns registers parts of the values that `key` and `nonce` lead to: the key in the byte
// form and in the word form of the state, the first key stream block, and for a 24-byte nonce
// the derived key in both forms, which hold the same bytes on a little-endian machine.
fn add_patterns(key []u8, nonce []u8) ! {
	C.key_scan_add(&key[0], 12)
	C.key_scan_add(&key[20], 12)
	block := encrypt(key, nonce, []u8{len: block_size})!
	C.key_scan_add(&block[0], 12)
	C.key_scan_add(&block[52], 12)
	if nonce.len == x_nonce_size {
		derived := hchacha20(key, nonce[..16])!
		C.key_scan_add(&derived[0], 12)
		C.key_scan_add(&derived[20], 12)
	}
}

fn test_key_scan_sees_the_key() ! {
	if skip_prealloc() {
		return
	}
	key := []u8{len: key_size, init: u8(index * 7 + 1)}
	nonce := []u8{len: x_nonce_size, init: u8(index + 100)}
	C.key_scan_reset()
	add_patterns(key, nonce)!
	C.key_scan_begin()
	copy_of_key := key.clone()
	derived := hchacha20(key, nonce[..16])!
	block := encrypt(key, nonce, []u8{len: block_size})!
	assert C.key_scan_end() == 0b111111, 'the values are not where this test looks'
	assert copy_of_key.len + derived.len + block.len == 128
}

fn test_one_shot_functions_and_ciphers_leave_no_key() ! {
	if skip_prealloc() {
		return
	}
	key := []u8{len: key_size, init: u8(index * 7 + 1)}
	msg := []u8{len: 150, init: u8(index)}
	for size in [orig_nonce_size, nonce_size, x_nonce_size] {
		nonce := []u8{len: size, init: u8(index + 100)}
		C.key_scan_reset()
		add_patterns(key, nonce)!
		msg_a := msg.clone()
		key_a := key.clone()
		nonce_a := nonce.clone()
		C.key_scan_begin()
		ciphertext := encrypt(key_a, nonce_a, msg_a)!
		found := C.key_scan_end()
		assert found == 0, 'encrypt, nonce size ${size}: found ${found:b}'
		key_b := key.clone()
		nonce_b := nonce.clone()
		C.key_scan_begin()
		opened := decrypt(key_b, nonce_b, ciphertext)!
		found_decrypt := C.key_scan_end()
		assert found_decrypt == 0, 'decrypt, nonce size ${size}: found ${found_decrypt:b}'
		assert opened == msg

		key_c := key.clone()
		nonce_c := nonce.clone()
		mut dst := []u8{len: msg.len}
		C.key_scan_begin()
		mut c := new_cipher(key_c, nonce_c)!
		// the calls stop inside a block, at its end, and after two whole blocks
		c.xor_key_stream(mut dst[..10], msg[..10])
		c.xor_key_stream(mut dst[10..64], msg[10..64])
		c.xor_key_stream(mut dst[64..], msg[64..])
		c.wipe()
		found_cipher := C.key_scan_end()
		assert found_cipher == 0, 'Cipher, nonce size ${size}: found ${found_cipher:b}'
	}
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
fn test_one_shot_functions_release_their_memory() ! {
	if skip_block_count() {
		return
	}
	key := []u8{len: key_size, init: u8(index + 1)}
	msg := []u8{len: 150}
	for size in [orig_nonce_size, nonce_size, x_nonce_size] {
		nonce := []u8{len: size}
		C.key_scan_reset()
		C.key_scan_begin()
		ciphertext := encrypt(key, nonce, msg)!
		live := C.key_scan_live_count()
		C.key_scan_end()
		assert ciphertext.len == msg.len
		limit := if size == x_nonce_size { 4 } else { 2 }
		assert live >= 0 && live <= limit, 'nonce size ${size}: ${live} blocks left'
	}
}
