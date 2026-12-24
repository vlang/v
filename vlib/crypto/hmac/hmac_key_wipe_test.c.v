// vtest build: !sanitized_job?
// vtest vflags: -gc none -d track_heap
// Looks for copies of the key that HMAC leaves in heap memory, live or released.
// See crypto/subtle/testdata/key_scan.c for how the search works.
// hmac_key_wipe_modes_test.v runs it with `-autofree` and `-ownership` too. For `-ownership`, a
// function that takes an array gets a clone of it here when the array is used again.
import crypto.hmac
import crypto.sha1
import crypto.sha256
import crypto.sha512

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

// part_size is how many bytes of a secret have to be in one place to count as a copy of it.
const part_size = 12

// add_pattern registers the first and the last part of `secret`, so that a wipe that covers only one
// end of it is noticed.
fn add_pattern(secret []u8) {
	assert secret.len >= part_size
	C.key_scan_add(secret.data, part_size)
	last := secret[secret.len - part_size..].clone()
	C.key_scan_add(last.data, part_size)
}

fn xored(b []u8, with u8) []u8 {
	mut out := b.clone()
	for i in 0 .. out.len {
		out[i] ^= with
	}
	return out
}

// add_key_patterns registers the key that HMAC works with, and that key with both pads.
fn add_key_patterns(key []u8) {
	add_pattern(key.clone())
	add_pattern(xored(key.clone(), 0x36))
	add_pattern(xored(key.clone(), 0x5c))
}

// skip_prealloc reports whether to skip: with `-prealloc` the allocation hooks see the arena's
// blocks, not the digests' memory, so the controls fail and a search that finds nothing proves
// nothing. The sha*_free_test.v files check the wipe under `-prealloc`.
fn skip_prealloc() bool {
	$if prealloc {
		eprintln('skipping: the heap search cannot see into -prealloc arenas')
		return true
	}
	return false
}

fn test_key_scan_sees_what_is_left() {
	if skip_prealloc() {
		return
	}
	secret := []u8{len: 32, init: u8(index * 7 + 1)}
	C.key_scan_reset()
	add_pattern(secret.clone())
	C.key_scan_begin()
	clean := []u8{len: 32}
	assert C.key_scan_end() == 0
	C.key_scan_begin()
	live := secret.clone()
	assert C.key_scan_end() == 3
	C.key_scan_begin()
	released := secret.clone()
	unsafe { released.free() }
	assert C.key_scan_end() == 3
	C.key_scan_begin()
	mut half_wiped := secret.clone()
	for i in 0 .. half_wiped.len / 2 {
		half_wiped[i] = 0
	}
	assert C.key_scan_end() == 2
	C.key_scan_begin()
	mut wiped := secret.clone()
	for i in 0 .. wiped.len {
		wiped[i] = 0
	}
	unsafe { wiped.free() }
	assert C.key_scan_end() == 0
	assert clean.len == live.len
}

fn check_new(name string, key_len int, hash_func fn ([]u8) []u8, block_size int) {
	key := []u8{len: key_len, init: u8(index * 7 + 1)}
	before := key.clone()
	message := []u8{len: 300, init: u8(index * 3)}
	C.key_scan_reset()
	if key_len > block_size {
		add_key_patterns(hash_func(key.clone()))
		// The last partial block of the original key can survive SHA padding.
		tail := key_len % block_size
		if tail >= part_size {
			add_pattern(key[key_len - tail..])
		}
	} else {
		add_key_patterns(key.clone())
	}
	C.key_scan_begin()
	// unsafe: a view, because a clone made here would be found.
	mac := hmac.new(unsafe { key[..] }, message, hash_func, block_size)
	found := C.key_scan_end()
	// The hash of a long key is left in the array that `hash_func` returned, see the doc comment of
	// `hmac.new`. That array is not wiped, because it can belong to somebody else.
	expected := if key_len > block_size { u64(0b11) } else { u64(0) }
	assert found == expected, '${name}, ${key_len} byte key: found ${found:b}'
	assert key == before
	assert mac.len > 0
}

fn test_new_leaves_no_key() {
	if skip_prealloc() {
		return
	}
	// A custom block size can also put the padded key in the digest's last partial block.
	check_new('sha1', 16, sha1.sum, 16)
	check_new('sha256', 16, sha256.sum256, 16)
	check_new('sha512', 16, sha512.sum512, 16)
	for n in [16, 63, 64, 65, 84, 200] {
		check_new('sha1', n, sha1.sum, sha1.block_size)
		check_new('sha224', n, sha256.sum224, sha256.block_size)
		check_new('sha256', n, sha256.sum256, sha256.block_size)
	}
	for n in [16, 127, 128, 129, 148, 300] {
		check_new('sha384', n, sha512.sum384, sha512.block_size)
		check_new('sha512', n, sha512.sum512, sha512.block_size)
		check_new('sha512_224', n, sha512.sum512_224, sha512.block_size)
		check_new('sha512_256', n, sha512.sum512_256, sha512.block_size)
	}
}

// state_bytes returns the memory of the hash state of `d`, which is an array in its first field.
fn state_bytes[D](d D) []u8 {
	words := unsafe { &array(voidptr(d)) }
	return unsafe { (&u8(words.data)).vbytes(words.len * words.element_size).clone() }
}

fn check_hmac[D](name string, h fn () D, hash_func fn ([]u8) []u8, key_len int) {
	key := []u8{len: key_len, init: u8(index * 7 + 1)}
	before := key.clone()
	message := []u8{len: 300, init: u8(index * 3)}
	block_size := h().block_size()
	short_key := if key_len > block_size { hash_func(key.clone()) } else { key }
	mut pad := []u8{len: block_size}
	copy(mut pad, short_key)
	// the states after the padded keys are as good as the key
	mut inner := h()
	inner.write(xored(pad, 0x36)) or { panic(err) }
	mut outer := h()
	outer.write(xored(pad, 0x5c)) or { panic(err) }
	mut out := []u8{len: h().size()}

	C.key_scan_reset()
	add_key_patterns(short_key)
	tail := key_len % block_size
	if key_len > block_size && tail >= part_size {
		add_pattern(key[key_len - tail..])
	}
	C.key_scan_begin()
	mut mac := hmac.new_hmac(h, key)
	mac.write(message) or { panic(err) }
	mac.sum_into(mut out)
	mac.write(message) or { panic(err) }
	found_before_free := C.key_scan_end()
	assert found_before_free == 0, '${name}, ${key_len} byte key: found ${found_before_free:b}'
	assert out == hmac.new(key, message, hash_func, block_size)
	assert key == before

	C.key_scan_reset()
	add_pattern(state_bytes(inner))
	add_pattern(state_bytes(outer))
	C.key_scan_begin()
	mut keyed := hmac.new_hmac(h, key)
	keyed.write(message) or { panic(err) }
	keyed.sum_into(mut out)
	assert C.key_scan_end() == 0b1111, '${name}: the keyed states are not where this test looks'
	C.key_scan_begin()
	mut freed := hmac.new_hmac(h, key)
	freed.write(message) or { panic(err) }
	freed.sum_into(mut out)
	unsafe { freed.wipe() }
	// a second call must do nothing
	unsafe { freed.wipe() }
	found := C.key_scan_end()
	assert found == 0, '${name}, ${key_len} byte key, after wipe: found ${found:b}'
	assert key == before
}

fn test_hmac_leaves_no_key() {
	if skip_prealloc() {
		return
	}
	for n in [16, 63, 64, 65, 100, 200] {
		check_hmac('sha1', sha1.new, sha1.sum, n)
		check_hmac('sha224', sha256.new224, sha256.sum224, n)
		check_hmac('sha256', sha256.new, sha256.sum256, n)
	}
	for n in [16, 127, 128, 129, 200, 300] {
		check_hmac('sha384', sha512.new384, sha512.sum384, n)
		check_hmac('sha512', sha512.new, sha512.sum512, n)
	}
}

// check_digest_free writes `written` bytes of a secret in two parts, so that the second part can fill
// the block: the secret then stays in the buffer of the digest, although no byte is waiting in it.
fn check_digest_free[D](name string, h fn () D, written int) {
	secret := []u8{len: written, init: u8(index * 7 + 1)}
	mut same := h()
	same.write(secret) or { panic(err) }
	C.key_scan_reset()
	add_pattern(secret)
	add_pattern(state_bytes(same))
	C.key_scan_begin()
	mut kept := h()
	kept.write(secret[..20]) or { panic(err) }
	kept.write(secret[20..]) or { panic(err) }
	assert C.key_scan_end() == 0b1111, '${name}: the secret is not where this test looks'
	C.key_scan_begin()
	mut freed := h()
	freed.write(secret[..20]) or { panic(err) }
	freed.write(secret[20..]) or { panic(err) }
	unsafe { freed.free() }
	found := C.key_scan_end()
	assert found == 0, '${name}, ${written} bytes, after free: found ${found:b}'
}

// The search looks at memory right before it is released, so a wipe that comes after that is noticed.
fn test_digest_free_leaves_no_secret() {
	if skip_prealloc() {
		return
	}
	for n in [40, 64] {
		check_digest_free('sha1', sha1.new, n)
		check_digest_free('sha224', sha256.new224, n)
		check_digest_free('sha256', sha256.new, n)
	}
	for n in [40, 128] {
		check_digest_free('sha384', sha512.new384, n)
		check_digest_free('sha512', sha512.new, n)
	}
}
