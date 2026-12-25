// HMAC: Keyed-Hashing for Message Authentication  implemented in v
// implementation based on https://tools.ietf.org/html/rfc2104
module hmac

import crypto.sha1
import crypto.sha256
import crypto.sha512
import crypto.subtle

// new returns a HMAC byte array, depending on the hash algorithm used.
// It wipes the copies of the key that it makes. `key` is not changed. It cannot wipe what
// `hash_func` leaves in memory: the hash of a `key` that is longer than `blocksize`, and the copies
// of the padded key that some hash functions make. `new_hmac` leaves neither in heap memory.
// `hash_func` gets memory that is wiped before `new` returns, so it must copy what it keeps.
pub fn new(key []u8, data []u8, hash_func fn ([]u8) []u8, blocksize int) []u8 {
	// The key, padded with zeros to the block size (RFC 2104).
	mut pad := []u8{len: blocksize}
	defer {
		subtle.secure_zero(mut pad)
	}
	if key.len <= blocksize {
		copy(mut pad, key)
	} else {
		// The array that `hash_func` returns is not wiped. It can belong to somebody else: a part of
		// `key`, or a result that `hash_func` keeps and returns again.
		copy(mut pad, hash_func(key))
	}
	// The whole capacity is reserved first, because an array that grows leaves its old memory,
	// with the key in it, behind.
	mut inner := []u8{len: blocksize, cap: blocksize + data.len, init: pad[index] ^ 0x36}
	defer {
		subtle.secure_zero(mut inner[..blocksize])
	}
	inner << data
	// unsafe: a view, so that `inner` can still be wiped when `-ownership` is used.
	inner_hash := hash_func(unsafe { inner[..] })
	mut outer := []u8{len: blocksize, cap: blocksize + inner_hash.len, init: pad[index] ^ 0x5c}
	defer {
		subtle.secure_zero(mut outer[..blocksize])
	}
	outer << inner_hash
	// unsafe: views, for the same reason.
	digest := hash_func(unsafe { outer[..] })
	if subtle.any_overlap(digest, unsafe { outer[..] }) {
		// `hash_func` returned a part of its input, where the padded key is wiped below.
		return digest.clone()
	}
	return digest
}

// equal compares 2 MACs for equality, without leaking timing info.
// Note: if the lengths of the 2 MACs are different, probably a completely different
// hash function was used to generate them => no useful timing information.
pub fn equal(mac1 []u8, mac2 []u8) bool {
	return subtle.constant_time_compare(mac1, mac2) == 1
}

// Hmac computes HMAC for one key and many messages. The key is processed once,
// in `new_hmac`, and after that `write`, `sum_into` and `reset` do not allocate.
// Each `sum_into` completes one message, and the next `write` starts a new one.
// `D` is the digest type of a `crypto.sha1`, `crypto.sha256` or `crypto.sha512`
// digest, for example `&sha256.Digest`. Use `hmac.new` for other hash functions.
//
// The keyed states are equivalent to the key, so treat an `Hmac` as a secret, and call `wipe` to
// wipe it when you are done with the key. Every copy of an `Hmac` value shares one state, so
// `wipe` through any of them stops them all.
//
// Example:
// ```v
// import crypto.hmac
// import crypto.sha256
//
// mut mac := hmac.new_hmac(sha256.new, 'key'.bytes())
// mut out := []u8{len: mac.size()}
// for message in ['one', 'two'] {
// 	mac.write(message.bytes())!
// 	mac.sum_into(mut out)
// 	assert out == hmac.new('key'.bytes(), message.bytes(), sha256.sum256, sha256.block_size)
// }
// ```
pub struct Hmac[D] {
mut:
	state &HmacState[D] = unsafe { nil }
}

// HmacState is the state that every copy of one `Hmac` shares.
@[heap]
struct HmacState[D] {
mut:
	// inner and outer are the states after absorbing `key ^ ipad` and `key ^ opad`
	inner D
	outer D
	// work holds the message written since the last `sum_into` or `reset`
	work D
	// wiped is set by `wipe`, which also sets the digests to nil
	wiped bool
}

const used_after_wipe = 'hmac: used after wipe, or not made by new_hmac'

// new_hmac returns an `Hmac` for `key`, using the digests returned by `h`, for
// example `sha256.new`, `sha256.new224`, `sha512.new384` or `sha1.new`. It is
// ready for `write`. `h` has to return a new digest on each call.
@[direct_array_access]
pub fn new_hmac[D](h fn () D, key []u8) &Hmac[D] {
	$if D !is &sha1.Digest && D !is &sha256.Digest && D !is &sha512.Digest {
		$compile_error('hmac.new_hmac: only crypto.sha1, crypto.sha256 and crypto.sha512 digests are supported, use hmac.new for other hash functions')
	}
	mut m := &HmacState[D]{
		inner: h()
		outer: h()
		work:  h()
	}
	// The key, padded with zeros to the block size (RFC 2104). Keys longer
	// than the block size are hashed first.
	block_size := m.work.block_size()
	mut pad := []u8{len: block_size}
	defer {
		subtle.secure_zero(mut pad)
	}
	if key.len > block_size {
		// A separate digest, because its state is a secret that its `free` can wipe.
		mut key_digest := h()
		key_digest.write(key) or { panic(err) }
		key_digest.checksum_into(mut pad)
		unsafe { key_digest.free() }
	} else {
		copy(mut pad, key)
	}
	for i in 0 .. block_size {
		pad[i] ^= 0x36
	}
	m.inner.write(pad) or { panic(err) }
	for i in 0 .. block_size {
		pad[i] ^= 0x36 ^ 0x5c
	}
	m.outer.write(pad) or { panic(err) }
	m.work.copy_from(m.inner)
	return &Hmac[D]{
		state: m
	}
}

// wipe wipes the keyed states, which are equivalent to the key, then releases the digests that hold
// them. It acts for every copy of `m`: after it, `write`, `sum_into`, `reset` and `size` panic
// through any copy, and a second `wipe` through any copy does nothing. It does nothing for an
// `Hmac` that was not made by `new_hmac`. The small state that the copies share stays allocated,
// with nothing secret left in it. A garbage collector does not call `wipe`, so call it when you
// are done with the key. It is not called `free`, so that `-autofree` never calls it by itself.
@[unsafe]
pub fn (mut m Hmac[D]) wipe() {
	mut s := m.state
	if s == unsafe { nil } || s.wiped {
		return
	}
	s.wiped = true
	unsafe {
		s.inner.free()
		s.outer.free()
		s.work.free()
		s.inner = nil
		s.outer = nil
		s.work = nil
	}
}

// live_state returns the state of `m`, and panics after `wipe` or for an `Hmac` that `new_hmac`
// did not make.
@[inline]
fn (m &Hmac[D]) live_state() &HmacState[D] {
	s := m.state
	if s == unsafe { nil } || s.wiped {
		panic(used_after_wipe)
	}
	return s
}

// reset discards the message written so far, for example after an error, and
// starts a new one. The key is kept. `sum_into` already does this, so it is
// not needed between messages. It panics after `wipe`.
pub fn (mut m Hmac[D]) reset() {
	mut s := m.live_state()
	s.work.copy_from(s.inner)
}

// write adds `data` to the message. It never returns an error, and it panics after `wipe`.
pub fn (mut m Hmac[D]) write(data []u8) !int {
	mut s := m.live_state()
	return s.work.write(data)
}

// sum_into writes the HMAC of the message written since the last `sum_into` or
// `reset` into the first `size()` bytes of `out`, without allocating, and starts
// a new message. It panics if `out` is shorter than `size()`, and after `wipe`.
pub fn (mut m Hmac[D]) sum_into(mut out []u8) {
	mut s := m.live_state()
	n := s.work.size()
	if out.len < n {
		panic('hmac: sum_into: `out` must be at least ${n} bytes long')
	}
	// HMAC = H((key ^ opad) || H((key ^ ipad) || message))
	s.work.checksum_into(mut out)
	s.work.copy_from(s.outer)
	s.work.write(out[..n]) or { panic(err) }
	s.work.checksum_into(mut out)
	// start the next message
	s.work.copy_from(s.inner)
}

// size returns the size of the HMAC in bytes, which is the size of the digest. It panics after
// `wipe`.
pub fn (m &Hmac[D]) size() int {
	return m.live_state().work.size()
}
