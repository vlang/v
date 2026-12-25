// vtest build: !sanitized_job?
// vtest vflags: -gc none -d track_heap
// Looks for copies of the secrets of Ed25519 that signing and key creation leave in heap memory,
// live or released. See crypto/subtle/testdata/key_scan.c for how the search works.
import crypto.ed25519
import crypto.ed25519.internal.edwards25519
import crypto.sha512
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
fn C.key_scan_keep_released()

@[c_extern]
fn C.key_scan_end() u64

// part_size is how many bytes of a secret have to be in one place to count as a copy of it.
const part_size = 12

// add_pattern registers the first and the last part of `secret`, so that a wipe that covers only one
// end of it is noticed.
fn add_pattern(secret []u8) {
	assert secret.len >= part_size
	C.key_scan_add(secret.data, part_size)
	C.key_scan_add(unsafe { &u8(secret.data) + secret.len - part_size }, part_size)
}

// skip_prealloc reports whether to skip: with `-prealloc` the allocation hooks see the arena's
// blocks, not the memory of each allocation, so a search that finds nothing proves nothing.
fn skip_prealloc() bool {
	$if prealloc {
		eprintln('skipping: the heap search cannot see into -prealloc arenas')
		return true
	}
	return false
}

// Secrets holds what signing with `seed` computes on the way, worked out here before the search.
struct Secrets {
	seed       []u8
	seed_hash  []u8 // SHA-512 of the seed: the scalar bytes, then the prefix
	clamped    []u8 // the scalar bytes after clamping, before the reduction
	scalar     []u8 // the clamped and reduced secret scalar
	msg_digest []u8 // SHA-512 of the prefix and the message
	nonce      []u8 // the reduced nonce r
}

fn secrets_of(seed []u8, message []u8) Secrets {
	h := sha512.sum512(seed)
	mut s := edwards25519.new_scalar()
	s.set_bytes_with_clamping(h[..32]) or { panic(err) }
	mut clamped := h[..32].clone()
	clamped[0] &= 248
	clamped[31] &= 63
	clamped[31] |= 64
	mut digest_input := h[32..].clone()
	digest_input << message
	msg_digest := sha512.sum512(digest_input)
	mut r := edwards25519.new_scalar()
	r.set_uniform_bytes(msg_digest) or { panic(err) }
	return Secrets{
		seed:       seed.clone()
		seed_hash:  h
		clamped:    clamped
		scalar:     s.bytes()
		msg_digest: msg_digest
		nonce:      r.bytes()
	}
}

fn test_key_scan_sees_what_is_left() {
	if skip_prealloc() {
		return
	}
	secret := []u8{len: 32, init: u8(index * 7 + 1)}
	C.key_scan_reset()
	// unsafe: views here and below, so that `-ownership` does not move the buffers into the calls.
	add_pattern(unsafe { secret[..] })
	C.key_scan_begin()
	live := secret.clone()
	assert C.key_scan_end() == 0b11
	C.key_scan_begin()
	mut wiped := secret.clone()
	subtle.secure_zero(mut wiped)
	unsafe { wiped.free() }
	assert C.key_scan_end() == 0
	assert live.len == 32
}

fn test_sign_leaves_no_secret() {
	if skip_prealloc() {
		return
	}
	seed := []u8{len: ed25519.seed_size, init: u8(index * 5 + 3)}
	priv := ed25519.new_key_from_seed(unsafe { seed[..] })
	pub_key := priv.public_key()
	before := priv.clone()
	for message in ['', 'abc',
		'a longer message that spans more than one block of SHA-512, '.repeat(4)] {
		sec := secrets_of(unsafe { seed[..] }, message.bytes())
		C.key_scan_reset()
		add_pattern(sec.seed) // bits 0, 1
		add_pattern(sec.seed_hash[..32]) // bits 2, 3
		add_pattern(sec.seed_hash[32..]) // bits 4, 5
		add_pattern(sec.scalar) // bits 6, 7
		add_pattern(sec.msg_digest) // bits 8, 9
		add_pattern(sec.nonce) // bits 10, 11
		add_pattern(sec.clamped) // bits 12, 13
		C.key_scan_begin()
		sig := ed25519.sign(unsafe { priv[..] }, message.bytes()) or { panic(err) }
		found := C.key_scan_end()
		assert found == 0, '${message.len} byte message: found ${found:b}'
		assert priv == before
		assert ed25519.verify(unsafe { pub_key[..] }, message.bytes(), sig) or { false }
	}
}

fn test_new_key_from_seed_leaves_no_secret() {
	if skip_prealloc() {
		return
	}
	seed := []u8{len: ed25519.seed_size, init: u8(index * 11 + 7)}
	before := seed.clone()
	sec := secrets_of(unsafe { seed[..] }, []u8{})
	C.key_scan_reset()
	// The returned private key holds the seed, so it is wiped before the final search.
	add_pattern(seed.clone()) // bits 0, 1
	add_pattern(sec.seed_hash[..32]) // bits 2, 3
	add_pattern(sec.seed_hash[32..]) // bits 4, 5
	add_pattern(sec.scalar) // bits 6, 7
	add_pattern(sec.clamped) // bits 8, 9
	C.key_scan_begin()
	mut priv := ed25519.new_key_from_seed(unsafe { seed[..] })
	mut same := priv.len == ed25519.private_key_size
	for i in 0 .. seed.len {
		same = same && priv[i] == seed[i]
	}
	for i in 0 .. priv.len {
		priv[i] = 0
	}
	found := C.key_scan_end()
	assert found == 0, 'found ${found:b}'
	assert seed == before
	assert same
}

fn test_key_scan_keeps_released_blocks() {
	if skip_prealloc() {
		return
	}
	mut secret := [32]u8{}
	for i in 0 .. 32 {
		secret[i] = u8(i * 13 + 5)
	}
	// A block released unwiped before its pattern is known is found only from the kept copies. Other
	// blocks are released before and after it, so a helper that keeps or searches only one fails.
	C.key_scan_reset()
	C.key_scan_keep_released()
	C.key_scan_begin()
	mut first := []u8{len: 48, init: 1}
	unsafe { first.free() }
	mut released := []u8{len: 32}
	for i in 0 .. 32 {
		released[i] = secret[i]
	}
	unsafe { released.free() }
	mut last := []u8{len: 40, init: 2}
	unsafe { last.free() }
	C.key_scan_add(&secret[0], part_size)
	C.key_scan_add(&secret[32 - part_size], part_size)
	assert C.key_scan_end() == 3
	// Without the setting, the same release is searched before the pattern exists.
	C.key_scan_reset()
	C.key_scan_begin()
	mut lost := []u8{len: 32}
	for i in 0 .. 32 {
		lost[i] = secret[i]
	}
	unsafe { lost.free() }
	C.key_scan_add(&secret[0], part_size)
	C.key_scan_add(&secret[32 - part_size], part_size)
	assert C.key_scan_end() == 0
}

fn test_generate_key_leaves_no_seed() {
	if skip_prealloc() {
		return
	}
	C.key_scan_reset()
	// The seed is registered after the call, so released blocks are kept for the final search.
	C.key_scan_keep_released()
	C.key_scan_begin()
	_, mut priv := ed25519.generate_key() or { panic(err) }
	// The seed is known only now. Register it from the stack, which is not searched, then wipe
	// the private key, which holds it legitimately: any other copy is one left behind.
	mut seed := [32]u8{}
	for i in 0 .. 32 {
		seed[i] = priv[i]
	}
	C.key_scan_add(&seed[0], part_size)
	C.key_scan_add(&seed[32 - part_size], part_size)
	subtle.secure_zero(mut priv)
	found := C.key_scan_end()
	assert found == 0, 'found ${found:b}'
}
