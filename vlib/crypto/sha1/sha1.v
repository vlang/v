// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
// Package sha1 implements the SHA-1 hash algorithm as defined in RFC 3174.
// SHA-1 is cryptographically broken and should not be used for secure
// applications.
// Based off:   https://github.com/golang/go/blob/master/src/crypto/sha1
// Last commit: https://github.com/golang/go/commit/3ce865d7a0b88714cc433454ae2370a105210c01
module sha1

import crypto.subtle

// The size of a SHA-1 checksum in bytes.
pub const size = 20
// The blocksize of SHA-1 in bytes.
pub const block_size = 64

const chunk = 64
const init0 = u32(0x67452301)
const init1 = u32(0xEFCDAB89)
const init2 = u32(0x98BADCFE)
const init3 = u32(0x10325476)
const init4 = u32(0xC3D2E1F0)

// digest represents the partial evaluation of a checksum.
struct Digest {
mut:
	h   []u32
	x   []u8
	nx  int
	len u64
}

// free wipes the state of the Digest `d`, then releases the resources taken by it.
// The state can hold a secret that was written to `d`. Do not use `d` after calling free.
@[unsafe]
pub fn (mut d Digest) free() {
	subtle.secure_zero(mut d.x)
	// unsafe: `d.h` owns `d.h.len` words.
	unsafe { subtle.secure_zero_memory(d.h.data, d.h.len * int(sizeof(u32))) }
	$if prealloc {
		return
	}
	d.x.free()
	d.h.free()
}

fn (mut d Digest) init() {
	d.x = []u8{len: chunk}
	d.h = []u32{len: (5)}
	d.reset()
}

// reset the state of the Digest `d`
pub fn (mut d Digest) reset() {
	d.h[0] = u32(init0)
	d.h[1] = u32(init1)
	d.h[2] = u32(init2)
	d.h[3] = u32(init3)
	d.h[4] = u32(init4)
	d.nx = 0
	d.len = 0
}

fn (d &Digest) clone() &Digest {
	return &Digest{
		...d
		h: d.h.clone()
		x: d.x.clone()
	}
}

// copy_from overwrites the state of `d` with the state of `src`, without allocating.
// Afterwards `d` continues from the data that was written to `src` so far.
pub fn (mut d Digest) copy_from(src &Digest) {
	copy(mut d.h, src.h)
	copy(mut d.x, src.x[..src.nx])
	d.nx = src.nx
	d.len = src.len
}

// new returns a new Digest (implementing hash.Hash) computing the SHA1 checksum.
pub fn new() &Digest {
	mut d := &Digest{}
	d.init()
	return d
}

// write writes the contents of `p_` to the internal hash representation.
@[manualfree]
pub fn (mut d Digest) write(p_ []u8) !int {
	unsafe {
		nn := p_.len
		// off is the start of the part of `p_` that is not processed yet. Reslicing an array
		// variable instead would copy the input with `-autofree` and `-ownership`.
		mut off := 0
		d.len += u64(nn)
		if d.nx > 0 {
			off = copy(mut d.x[d.nx..], p_)
			d.nx += off
			if d.nx == chunk {
				block(mut d, d.x)
				d.nx = 0
			}
		}
		if nn - off >= chunk {
			n := (nn - off) & ~(chunk - 1)
			block(mut d, p_[off..off + n])
			off += n
		}
		if off < nn {
			d.nx = copy(mut d.x, p_[off..])
		}

		return nn
	}
}

// sum returns a copy of the generated sum of the bytes in `b_in`.
pub fn (d &Digest) sum(b_in []u8) []u8 {
	// Make a copy of d so that caller can keep writing and summing.
	mut d0 := d.clone()
	hash := d0.checksum_and_free()
	mut b_out := b_in.clone()
	b_out << hash
	return b_out
}

// checksum_and_free returns the checksum and wipes the temporary digest, whose last block
// can still contain input bytes after padding.
fn (mut d Digest) checksum_and_free() []u8 {
	mut digest := []u8{len: d.size()}
	d.checksum_into(mut digest)
	// unsafe: only called on a fresh digest or a private clone, and digest has its own storage.
	unsafe { d.free() }
	return digest
}

// checksum_into finalizes `d` and writes its checksum into the first `size`
// bytes of `out`, without allocating. It panics if `out` is shorter than `size`.
// Like `sum`, it consumes the state of `d`: call `reset()` or `copy_from()`
// before writing to `d` again.
@[direct_array_access]
pub fn (mut d Digest) checksum_into(mut out []u8) {
	if out.len < size {
		panic('sha1: checksum_into: `out` must be at least ${size} bytes long')
	}
	d.pad()
	for i in 0 .. size {
		out[i] = u8(d.h[i >> 2] >> (24 - 8 * (i & 3)))
	}
}

// pad writes the final padding and the message length to `d`, so that `d.h`
// holds the final hash value.
@[direct_array_access]
fn (mut d Digest) pad() {
	mut len := d.len
	// Padding.  Add a 1 bit and 0 bits until 56 bytes mod 64.
	// `tmp` is on the stack, so finalizing a digest does not allocate.
	mut tmp := [chunk]u8{}
	tmp[0] = 0x80
	// Reduce before narrowing so cumulative lengths fit on 32-bit targets.
	remainder := int(len % u64(chunk))
	n := if remainder < 56 { 56 - remainder } else { chunk + 56 - remainder }
	// vbytes wraps `tmp` without copying it; slicing a fixed array would allocate.
	d.write(unsafe { (&tmp[0]).vbytes(n) }) or { panic(err) }
	// Length in bits.
	len <<= 3
	for i in 0 .. 8 {
		tmp[i] = u8(len >> (56 - 8 * i))
	}
	d.write(unsafe { (&tmp[0]).vbytes(8) }) or { panic(err) }
}

// sum returns the SHA-1 checksum of the bytes passed in `data`.
pub fn sum(data []u8) []u8 {
	mut d := new()
	d.write(data) or { panic(err) }
	return d.checksum_and_free()
}

fn block(mut dig Digest, p []u8) {
	// For now just use block_generic until we have specific
	// architecture optimized versions
	block_generic(mut dig, p)
}

// size returns the size of the checksum in bytes.
pub fn (d &Digest) size() int {
	return size
}

// block_size returns the block size of the checksum in bytes.
pub fn (d &Digest) block_size() int {
	return block_size
}

// hexhash returns a hexadecimal SHA1 hash sum `string` of `s`.
pub fn hexhash(s string) string {
	return sum(s.bytes()).hex()
}
