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

// add_bytes registers the first and the last part of the `n` bytes at `p`, which must stay live and
// unreleased until the search ends.
fn add_bytes(p &u8, n int) {
	assert n >= part_size
	C.key_scan_add(p, part_size)
	C.key_scan_add(unsafe { p + n - part_size }, part_size)
}

// Secrets holds what signing with `seed` computes on the way, worked out here before the search. It is
// kept in fixed arrays that are never released (V may put a `Secrets` on the heap when the address of a
// field is taken), and every other copy made while working it out is wiped before it is released, so
// that the code under test cannot be handed memory that still holds one.
struct Secrets {
mut:
	seed       [32]u8
	seed_hash  [64]u8 // SHA-512 of the seed: the scalar bytes, then the prefix
	clamped    [32]u8 // the scalar bytes after clamping, before the reduction
	scalar     [32]u8 // the clamped and reduced secret scalar
	msg_digest [64]u8 // SHA-512 of the prefix and the message
	nonce      [32]u8 // the reduced nonce r
}

// take copies `src` into the `n` bytes at `dst` and then wipes and releases `src`. Slicing a fixed
// array would copy it to the heap, so the destination is written through a pointer.
fn take(dst &u8, n int, mut src []u8) {
	for i in 0 .. n {
		unsafe {
			dst[i] = src[i]
		}
	}
	subtle.secure_zero(mut src)
	unsafe { src.free() }
}

// heap_copy returns a heap copy of the `n` bytes at `src`, for a call that takes a slice. The caller
// wipes and releases it.
fn heap_copy(src &u8, n int) []u8 {
	mut out := []u8{len: n}
	for i in 0 .. n {
		out[i] = unsafe { src[i] }
	}
	return out
}

fn secrets_of(seed []u8, message []u8) Secrets {
	mut sec := Secrets{}
	for i in 0 .. 32 {
		sec.seed[i] = seed[i]
	}
	mut h := sha512.sum512(seed)
	take(unsafe { &sec.seed_hash[0] }, 64, mut h)
	for i in 0 .. 32 {
		sec.clamped[i] = sec.seed_hash[i]
	}
	sec.clamped[0] &= 248
	sec.clamped[31] &= 63
	sec.clamped[31] |= 64
	mut s := edwards25519.new_scalar()
	mut low := heap_copy(unsafe { &sec.seed_hash[0] }, 32)
	s.set_bytes_with_clamping(unsafe { low[..] }) or { panic(err) }
	subtle.secure_zero(mut low)
	unsafe { low.free() }
	mut s_bytes := s.bytes()
	take(unsafe { &sec.scalar[0] }, 32, mut s_bytes)
	s.wipe()
	mut digest_input := []u8{len: 32 + message.len}
	for i in 0 .. 32 {
		digest_input[i] = sec.seed_hash[32 + i]
	}
	for i, b in message {
		digest_input[32 + i] = b
	}
	mut msg_digest := sha512.sum512(digest_input)
	subtle.secure_zero(mut digest_input)
	unsafe { digest_input.free() }
	mut wide := heap_copy(unsafe { &msg_digest[0] }, 64)
	take(unsafe { &sec.msg_digest[0] }, 64, mut msg_digest)
	mut r := edwards25519.new_scalar()
	r.set_uniform_bytes(unsafe { wide[..] }) or { panic(err) }
	subtle.secure_zero(mut wide)
	unsafe { wide.free() }
	mut r_bytes := r.bytes()
	take(unsafe { &sec.nonce[0] }, 32, mut r_bytes)
	r.wipe()
	return sec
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
		mut sec := secrets_of(unsafe { seed[..] }, message.bytes())
		C.key_scan_reset()
		add_bytes(unsafe { &sec.seed[0] }, 32) // bits 0, 1
		add_bytes(unsafe { &sec.seed_hash[0] }, 32) // bits 2, 3
		add_bytes(unsafe { &sec.seed_hash[32] }, 32) // bits 4, 5
		add_bytes(unsafe { &sec.scalar[0] }, 32) // bits 6, 7
		add_bytes(unsafe { &sec.msg_digest[0] }, 64) // bits 8, 9
		add_bytes(unsafe { &sec.nonce[0] }, 32) // bits 10, 11
		add_bytes(unsafe { &sec.clamped[0] }, 32) // bits 12, 13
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
	mut sec := secrets_of(unsafe { seed[..] }, []u8{})
	C.key_scan_reset()
	// The returned private key holds the seed, so it is wiped before the final search.
	add_bytes(unsafe { &sec.seed[0] }, 32) // bits 0, 1
	add_bytes(unsafe { &sec.seed_hash[0] }, 32) // bits 2, 3
	add_bytes(unsafe { &sec.seed_hash[32] }, 32) // bits 4, 5
	add_bytes(unsafe { &sec.scalar[0] }, 32) // bits 6, 7
	add_bytes(unsafe { &sec.clamped[0] }, 32) // bits 8, 9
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
	// Released blocks too large to keep make the search report that it cannot tell.
	C.key_scan_reset()
	C.key_scan_keep_released()
	C.key_scan_begin()
	mut huge := []u8{len: 2 * 1024 * 1024}
	unsafe { huge.free() }
	assert C.key_scan_end() == ~u64(0)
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
