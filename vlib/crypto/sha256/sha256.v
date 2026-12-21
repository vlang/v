// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
// Package sha256 implements the SHA224 and SHA256 hash algorithms as defined
// in FIPS 180-4.
// Based off:   https://github.com/golang/go/tree/master/src/crypto/sha256
// Last commit: https://github.com/golang/go/commit/3ce865d7a0b88714cc433454ae2370a105210c01
module sha256

import crypto.subtle

// The size of a SHA256 checksum in bytes.
pub const size = 32
// The size of a SHA224 checksum in bytes.
pub const size224 = 28
// The blocksize of SHA256 and SHA224 in bytes.
pub const block_size = 64

const chunk = 64
const init0 = u32(0x6A09E667)
const init1 = u32(0xBB67AE85)
const init2 = u32(0x3C6EF372)
const init3 = u32(0xA54FF53A)
const init4 = u32(0x510E527F)
const init5 = u32(0x9B05688C)
const init6 = u32(0x1F83D9AB)
const init7 = u32(0x5BE0CD19)
const init0_224 = u32(0xC1059ED8)
const init1_224 = u32(0x367CD507)
const init2_224 = u32(0x3070DD17)
const init3_224 = u32(0xF70E5939)
const init4_224 = u32(0xFFC00B31)
const init5_224 = u32(0x68581511)
const init6_224 = u32(0x64F98FA7)
const init7_224 = u32(0xBEFA4FA4)

// Digest holds a streaming SHA-256 or SHA-224 computation.
// Use new() or new224() to initialize its buffers.
@[noinit]
pub struct Digest {
mut:
	h     []u32
	x     []u8
	nx    int
	len   u64
	is224 bool // mark if this digest is SHA-224
}

// free wipes the state of the Digest `d`, then releases the resources taken by it.
// The state can hold a secret that was written to `d`. Dont use `d` after calling free.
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
	d.h = []u32{len: (8)}
	d.x = []u8{len: chunk}
	d.reset()
}

// reset the state of the Digest `d`
pub fn (mut d Digest) reset() {
	if !d.is224 {
		d.h[0] = u32(init0)
		d.h[1] = u32(init1)
		d.h[2] = u32(init2)
		d.h[3] = u32(init3)
		d.h[4] = u32(init4)
		d.h[5] = u32(init5)
		d.h[6] = u32(init6)
		d.h[7] = u32(init7)
	} else {
		d.h[0] = u32(init0_224)
		d.h[1] = u32(init1_224)
		d.h[2] = u32(init2_224)
		d.h[3] = u32(init3_224)
		d.h[4] = u32(init4_224)
		d.h[5] = u32(init5_224)
		d.h[6] = u32(init6_224)
		d.h[7] = u32(init7_224)
	}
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
// Afterwards `d` computes the same kind of checksum (SHA256 or SHA224) as `src`,
// and continues from the data that was written to `src` so far.
pub fn (mut d Digest) copy_from(src &Digest) {
	copy(mut d.h, src.h)
	copy(mut d.x, src.x[..src.nx])
	d.nx = src.nx
	d.len = src.len
	d.is224 = src.is224
}

// new returns a new Digest (implementing hash.Hash) computing the SHA256 checksum.
pub fn new() &Digest {
	mut d := &Digest{}
	d.init()
	return d
}

// new224 returns a new Digest (implementing hash.Hash) computing the SHA224 checksum.
pub fn new224() &Digest {
	mut d := &Digest{}
	d.is224 = true
	d.init()
	return d
}

// write writes the contents of `p_` to the internal hash representation.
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

// sum returns the SHA256 or SHA224 checksum of digest with the data.
pub fn (d &Digest) sum(b_in []u8) []u8 {
	// Make a copy of d so that caller can keep writing and summing.
	mut d0 := d.clone()
	hash := d0.checksum()
	mut b_out := b_in.clone()
	if d0.is224 {
		for b in hash[..size224] {
			b_out << b
		}
	} else {
		for b in hash {
			b_out << b
		}
	}
	return b_out
}

// checksum returns the current byte checksum of the Digest,
// it is an internal method and is not recommended because its results are not idempotent.
fn (mut d Digest) checksum() []u8 {
	mut digest := []u8{len: size}
	d.checksum_into(mut digest)
	return digest
}

// checksum_into finalizes `d` and writes its checksum into the first `d.size()`
// bytes of `out`, without allocating. It panics if `out` is shorter than `d.size()`.
// Like `sum256`, it consumes the state of `d`: call `reset()` or `copy_from()`
// before writing to `d` again.
@[direct_array_access]
pub fn (mut d Digest) checksum_into(mut out []u8) {
	n := d.size()
	if out.len < n {
		panic('sha256: checksum_into: `out` must be at least ${n} bytes long')
	}
	d.pad()
	for i in 0 .. n {
		out[i] = u8(d.h[i >> 2] >> (24 - 8 * (i & 3)))
	}
}

// pad writes the final padding and the message length to `d`, so that `d.h`
// holds the final hash value.
@[direct_array_access]
fn (mut d Digest) pad() {
	mut len := d.len
	// Padding. Add a 1 bit and 0 bits until 56 bytes mod 64.
	// `tmp` is on the stack, so finalizing a digest does not allocate.
	mut tmp := [chunk]u8{}
	tmp[0] = 0x80
	// Reduce before narrowing so cumulative lengths fit on 32-bit targets.
	remainder := int(len % u64(chunk))
	n := if remainder < 56 { 56 - remainder } else { chunk + 56 - remainder }
	// vbytes wraps `tmp` without copying it; slicing a fixed array would allocate.
	d.write(unsafe { (&tmp[0]).vbytes(n) }) or { panic(err) }
	// Length in bits.
	len <<= u64(3)
	for i in 0 .. 8 {
		tmp[i] = u8(len >> (56 - 8 * i))
	}
	d.write(unsafe { (&tmp[0]).vbytes(8) }) or { panic(err) }
	if d.nx != 0 {
		panic('d.nx != 0')
	}
}

// sum returns the SHA256 checksum of the bytes in `data`.
// Example: assert sha256.sum('V'.bytes()).len > 0 == true
pub fn sum(data []u8) []u8 {
	return sum256(data)
}

// sum256 returns the SHA256 checksum of the data.
pub fn sum256(data []u8) []u8 {
	mut d := new()
	d.write(data) or { panic(err) }
	return d.checksum()
}

// sum224 returns the SHA224 checksum of the data.
pub fn sum224(data []u8) []u8 {
	mut d := new224()
	d.write(data) or { panic(err) }
	checksum := d.checksum()
	mut result := []u8{len: size224}
	copy(mut result, checksum[..size224])
	return result
}

fn block(mut dig Digest, p []u8) {
	// For now just use block_generic until we have specific
	// architecture optimized versions
	block_generic(mut dig, p)
}

// size returns the size of the checksum in bytes.
pub fn (d &Digest) size() int {
	if !d.is224 {
		return size
	}
	return size224
}

// block_size returns the block size of the checksum in bytes.
pub fn (d &Digest) block_size() int {
	return block_size
}

// hexhash returns a hexadecimal SHA256 hash sum `string` of `s`.
// Example: assert sha256.hexhash('V') == 'de5a6f78116eca62d7fc5ce159d23ae6b889b365a1739ad2cf36f925a140d0cc'
pub fn hexhash(s string) string {
	return sum256(s.bytes()).hex()
}

// hexhash_224 returns a hexadecimal SHA224 hash sum `string` of `s`.
pub fn hexhash_224(s string) string {
	return sum224(s.bytes()).hex()
}
