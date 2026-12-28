// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module sys

import math.bits
import rand.buffer
import rand.seed

// Implementation note:
// ====================
// C.rand returns a pseudorandom integer from 0 (inclusive) to C.RAND_MAX (exclusive)
// C.rand() is okay to use within its defined range.
// (See: https://web.archive.org/web/20180801210127/http://eternallyconfuzzled.com/arts/jsw_art_rand.aspx)
// The problem is, this value varies with the libc implementation. On windows,
// for example, RAND_MAX is usually a measly 32767, whereas on (newer) linux it's generally
// 2147483647. The repetition period also varies wildly. In order to provide more entropy
// without altering the underlying algorithm too much, this implementation simply
// requests for more random bits until the necessary width for the integers is achieved.

pub const seed_len = 1

const rand_limit = u64(C.RAND_MAX)
const rand_bitsize = bits.len_64(rand_limit)
const rand_bytesize = rand_bitsize / 8
const u16_iter_count = calculate_iterations_for(16)
const u32_iter_count = calculate_iterations_for(32)
const u64_iter_count = calculate_iterations_for(64)

fn calculate_iterations_for(bits_ int) int {
	base := bits_ / rand_bitsize
	extra := if bits_ % rand_bitsize == 0 { 0 } else { 1 }
	return base + extra
}

// SysRNG uses the system PRNG on native targets and WyRand for JavaScript draws.
pub struct SysRNG {
	buffer.PRNGBuffer
mut:
	seed u32 = seed.time_seed_32()
}

// seed resets the system generator and discards previously buffered bytes.
pub fn (mut r SysRNG) seed(seed_data []u32) {
	if seed_data.len != 1 {
		eprintln('SysRNG needs one 32-bit unsigned integer as the seed.')
		exit(1)
	}
	r.seed = seed_data[0]
	r.buffer = 0
	r.bytes_left = 0
	$if @BACKEND == 'js' || @BACKEND == 'ts' {
		js_seed(r, r.seed)
	} $else {
		C.srand(r.seed)
	}
}

// default_rand returns a draw from libc's rand() on native targets or WyRand on JavaScript.
// Use this method to compare native results with other programs that call libc.
@[inline]
pub fn (r SysRNG) default_rand() int {
	$if @BACKEND == 'js' || @BACKEND == 'ts' {
		return js_default_rand(r)
	} $else {
		return C.rand()
	}
}

// u8 returns a uniformly distributed pseudorandom 8-bit unsigned positive `u8`.
@[inline]
pub fn (mut r SysRNG) u8() u8 {
	if r.bytes_left >= 1 {
		r.bytes_left -= 1
		value := u8(r.buffer)
		r.buffer >>= 8
		return value
	}
	r.buffer = u64(r.default_rand())
	r.bytes_left = rand_bytesize - 1
	value := u8(r.buffer)
	r.buffer >>= 8
	return value
}

// u16 returns a uniformly distributed pseudorandom 16-bit unsigned positive `u16`.
@[inline]
pub fn (mut r SysRNG) u16() u16 {
	if r.bytes_left >= 2 {
		r.bytes_left -= 2
		value := u16(r.buffer)
		r.buffer >>= 16
		return value
	}
	mut result := u16(C.rand())
	for i in 1 .. u16_iter_count {
		result = result ^ (u16(C.rand()) << (rand_bitsize * i))
	}
	return result
}

// u32 returns a uniformly distributed pseudorandom 32-bit unsigned positive `u32`.
@[inline]
pub fn (r SysRNG) u32() u32 {
	mut result := u32(C.rand())
	for i in 1 .. u32_iter_count {
		result = result ^ (u32(C.rand()) << (rand_bitsize * i))
	}
	return result
}

// u64 returns a uniformly distributed pseudorandom 64-bit unsigned positive `u64`.
@[inline]
pub fn (r SysRNG) u64() u64 {
	mut result := u64(C.rand())
	for i in 1 .. u64_iter_count {
		result = result ^ (u64(C.rand()) << (rand_bitsize * i))
	}
	return result
}

// block_size returns the number of bits that the RNG can produce in a single iteration.
@[inline]
pub fn (r SysRNG) block_size() int {
	return rand_bitsize
}

// free should be called when the generator is no longer needed.
@[unsafe]
pub fn (mut rng SysRNG) free() {
}
