// Copyright (c) 2023 Kim Shrier. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// Package scrypt implements the key derivation functions as
// described in https://datatracker.ietf.org/doc/html/rfc7914
module scrypt

import crypto.pbkdf2
import crypto.sha256
import encoding.binary

pub const max_buffer_length = ((u64(1) << 32) - 1) * 32
pub const max_blocksize_parallal_product = u64(1 << 30)

// PBKDF2 rounds its output allocation up to a full SHA-256 block using int arithmetic.
const max_array_buffer_length = u64(0x7fffffff) - 31

// salsa20_8_xor applies the salsa20/8 core transformation to the XOR of the 16
// words in `state` and the 16 words at `input[input_start]`. The result replaces
// `state` and is stored at `out[out_start]`.
@[direct_array_access; ignore_overflow]
fn salsa20_8_xor(mut state [16]u32, input []u32, input_start int, mut out []u32, out_start int) {
	w0 := state[0] ^ input[input_start]
	w1 := state[1] ^ input[input_start + 1]
	w2 := state[2] ^ input[input_start + 2]
	w3 := state[3] ^ input[input_start + 3]
	w4 := state[4] ^ input[input_start + 4]
	w5 := state[5] ^ input[input_start + 5]
	w6 := state[6] ^ input[input_start + 6]
	w7 := state[7] ^ input[input_start + 7]
	w8 := state[8] ^ input[input_start + 8]
	w9 := state[9] ^ input[input_start + 9]
	w10 := state[10] ^ input[input_start + 10]
	w11 := state[11] ^ input[input_start + 11]
	w12 := state[12] ^ input[input_start + 12]
	w13 := state[13] ^ input[input_start + 13]
	w14 := state[14] ^ input[input_start + 14]
	w15 := state[15] ^ input[input_start + 15]

	mut x0, mut x1, mut x2, mut x3 := w0, w1, w2, w3
	mut x4, mut x5, mut x6, mut x7 := w4, w5, w6, w7
	mut x8, mut x9, mut x10, mut x11 := w8, w9, w10, w11
	mut x12, mut x13, mut x14, mut x15 := w12, w13, w14, w15
	mut u := u32(0)

	// The rotations are spelled out, since builds without optimizations call
	// bits.rotate_left_32, 128 times for each block.
	for _ in 0 .. 4 {
		// processing columns
		u = x0 + x12
		x4 ^= (u << 7) | (u >> 25)
		u = x4 + x0
		x8 ^= (u << 9) | (u >> 23)
		u = x8 + x4
		x12 ^= (u << 13) | (u >> 19)
		u = x12 + x8
		x0 ^= (u << 18) | (u >> 14)

		u = x5 + x1
		x9 ^= (u << 7) | (u >> 25)
		u = x9 + x5
		x13 ^= (u << 9) | (u >> 23)
		u = x13 + x9
		x1 ^= (u << 13) | (u >> 19)
		u = x1 + x13
		x5 ^= (u << 18) | (u >> 14)

		u = x10 + x6
		x14 ^= (u << 7) | (u >> 25)
		u = x14 + x10
		x2 ^= (u << 9) | (u >> 23)
		u = x2 + x14
		x6 ^= (u << 13) | (u >> 19)
		u = x6 + x2
		x10 ^= (u << 18) | (u >> 14)

		u = x15 + x11
		x3 ^= (u << 7) | (u >> 25)
		u = x3 + x15
		x7 ^= (u << 9) | (u >> 23)
		u = x7 + x3
		x11 ^= (u << 13) | (u >> 19)
		u = x11 + x7
		x15 ^= (u << 18) | (u >> 14)

		// processing rows
		u = x0 + x3
		x1 ^= (u << 7) | (u >> 25)
		u = x1 + x0
		x2 ^= (u << 9) | (u >> 23)
		u = x2 + x1
		x3 ^= (u << 13) | (u >> 19)
		u = x3 + x2
		x0 ^= (u << 18) | (u >> 14)

		u = x5 + x4
		x6 ^= (u << 7) | (u >> 25)
		u = x6 + x5
		x7 ^= (u << 9) | (u >> 23)
		u = x7 + x6
		x4 ^= (u << 13) | (u >> 19)
		u = x4 + x7
		x5 ^= (u << 18) | (u >> 14)

		u = x10 + x9
		x11 ^= (u << 7) | (u >> 25)
		u = x11 + x10
		x8 ^= (u << 9) | (u >> 23)
		u = x8 + x11
		x9 ^= (u << 13) | (u >> 19)
		u = x9 + x8
		x10 ^= (u << 18) | (u >> 14)

		u = x15 + x14
		x12 ^= (u << 7) | (u >> 25)
		u = x12 + x15
		x13 ^= (u << 9) | (u >> 23)
		u = x13 + x12
		x14 ^= (u << 13) | (u >> 19)
		u = x14 + x13
		x15 ^= (u << 18) | (u >> 14)
	}

	x0 += w0
	x1 += w1
	x2 += w2
	x3 += w3
	x4 += w4
	x5 += w5
	x6 += w6
	x7 += w7
	x8 += w8
	x9 += w9
	x10 += w10
	x11 += w11
	x12 += w12
	x13 += w13
	x14 += w14
	x15 += w15

	state[0] = x0
	state[1] = x1
	state[2] = x2
	state[3] = x3
	state[4] = x4
	state[5] = x5
	state[6] = x6
	state[7] = x7
	state[8] = x8
	state[9] = x9
	state[10] = x10
	state[11] = x11
	state[12] = x12
	state[13] = x13
	state[14] = x14
	state[15] = x15

	out[out_start] = x0
	out[out_start + 1] = x1
	out[out_start + 2] = x2
	out[out_start + 3] = x3
	out[out_start + 4] = x4
	out[out_start + 5] = x5
	out[out_start + 6] = x6
	out[out_start + 7] = x7
	out[out_start + 8] = x8
	out[out_start + 9] = x9
	out[out_start + 10] = x10
	out[out_start + 11] = x11
	out[out_start + 12] = x12
	out[out_start + 13] = x13
	out[out_start + 14] = x14
	out[out_start + 15] = x15
}

// block_mix performs the block_mix operation using salsa20_8.
//
// The `block` input and the `out` output must be 32 * r words in length, and
// must not overlap. r is a positive integer value > 0.
@[direct_array_access]
fn block_mix(block []u32, mut out []u32, r int) {
	mut state := [16]u32{}
	last := (2 * r - 1) * 16
	for i in 0 .. 16 {
		state[i] = block[last + i]
	}
	// The results of the even input blocks come first in the output.
	for i in 0 .. r {
		salsa20_8_xor(mut state, block, i * 32, mut out, i * 16)
		salsa20_8_xor(mut state, block, i * 32 + 16, mut out, (i + r) * 16)
	}
}

// blkxor XORs the words of `src` from `src_start` on into all the words of `dest`.
@[direct_array_access]
fn blkxor(mut dest []u32, src []u32, src_start int) {
	for i in 0 .. dest.len {
		dest[i] ^= src[src_start + i]
	}
}

// smix performs the smix operation on the 128 * r bytes of `block`, in place.
//
// `v` holds 32 * r * n words; `x` and `y` hold 32 * r words each.
@[direct_array_access]
fn smix(mut block []u8, r int, n u64, mut v []u32, mut x []u32, mut y []u32) {
	words := 32 * r
	for i in 0 .. words {
		x[i] = binary.little_endian_u32_at(block, i * 4)
	}

	// `x` and `y` take turns in holding the current block: each block_mix reads one
	// of them, and writes the other one.
	for i in 0 .. int(n) {
		start := i * words
		if i & 1 == 0 {
			// Both blocks have the same size, and `v` has room for n of them.
			unsafe { vmemcpy(&v[start], &x[0], words * 4) }
			block_mix(x, mut y, r)
		} else {
			unsafe { vmemcpy(&v[start], &y[0], words * 4) }
			block_mix(y, mut x, r)
		}
	}

	last := words - 16
	for i in 0 .. int(n) {
		if (u64(i) + n) & 1 == 0 {
			j := int((u64(x[last]) | u64(x[last + 1]) << 32) & (n - 1))
			blkxor(mut x, v, j * words)
			block_mix(x, mut y, r)
		} else {
			j := int((u64(y[last]) | u64(y[last + 1]) << 32) & (n - 1))
			blkxor(mut y, v, j * words)
			block_mix(y, mut x, r)
		}
	}

	// Both loops ran n steps, so the result is always in `x`.
	for i in 0 .. words {
		binary.little_endian_put_u32_at(mut block, x[i], i * 4)
	}
}

struct OutputBufferLengthError {
	Error
	length u64
	limit  u64 = max_buffer_length
}

fn (err OutputBufferLengthError) msg() string {
	return 'the output buffer length, ${err.length}, is greater than ${err.limit}'
}

struct BlocksizeParallelProductError {
	Error
	blocksize u32
	parallel  u32
	product   u64
}

fn (err BlocksizeParallelProductError) msg() string {
	return 'the product of blocksize ${err.blocksize} * parallel ${err.parallel} = ${err.product}, is greater than ${max_blocksize_parallal_product}'
}

struct CpuMemoryCostError {
	Error
	cost u64
}

fn (err CpuMemoryCostError) msg() string {
	return 'the CPU/memory cost ${err.cost} must be greater than 0 and also a power of 2'
}

// scrypt performs password based key derivation using the scrypt algorithm.
//
// The input parameters are:
//
// - `password` - a slice of bytes which is the password being used to
//   derive the key. Don't leak this value to anybody.
// - `salt` - a slice of bytes used to make it harder to crack the key.
// - `n` - CPU/Memory cost parameter, must be larger than 0, a power of 2,
//   and less than 2^(128 * r / 8).
// - `r` - block size parameter.
// - `p` - parallelization parameter, a positive integer less than or
//   equal to ((2^32-1) * hLen) / MFLen where hLen is 32 and
//   MFlen is 128 * r.
// - `dk_len` - intended output length in octets of the derived key;
//   a positive integer less than or equal to (2^32 - 1) * hLen
//   where hLen is 32.
//
// The output and working buffers must also fit V array lengths (signed 32-bit int),
// including PBKDF2 SHA-256 block rounding. Zero r, p or dk_len returns an error.
//
// Reasonable values for n, r, and p are n = 1024, r = 8, p = 16.
pub fn scrypt(password []u8, salt []u8, n u64, r u32, p u32, dk_len u64) ![]u8 {
	if dk_len > max_array_buffer_length {
		return OutputBufferLengthError{
			length: dk_len
			limit:  max_array_buffer_length
		}
	}
	if r == 0 || p == 0 || dk_len == 0 {
		return error('scrypt: r, p and dk_len must be positive')
	}

	if u64(r) * u64(p) >= max_blocksize_parallal_product {
		return BlocksizeParallelProductError{
			blocksize: r
			parallel:  p
			product:   u64(r) * u64(p)
		}
	}

	// the following is a sneaky way to determine if a number is a
	// power of 2.  Also, a value of 0 is not allowed.
	if (n & (n - 1)) != 0 || n == 0 {
		return CpuMemoryCostError{
			cost: n
		}
	}

	// the buffer lengths are computed in u64: `128 * r * p` used to be computed
	// in u32 and wrap (r = 2^20, p = 512 gave 2^36 wrapped to 0).
	block_len := u64(128) * u64(r)
	buf_len := block_len * u64(p)
	if buf_len > max_array_buffer_length {
		return OutputBufferLengthError{
			length: buf_len
			limit:  max_array_buffer_length
		}
	}
	// `128 * r * n` is not covered by the guards above, since n is only required
	// to be a power of two. It can overflow u64 too (r = 2^20, n = 2^40 gives
	// 2^67), which wrapped to 0 and panicked later in smix, so n is bounded
	// before the product is formed.
	max_n := max_array_buffer_length / block_len
	if n > max_n {
		return OutputBufferLengthError{
			length: block_len * (max_n + 1)
			limit:  max_array_buffer_length
		}
	}
	work_len := block_len * n
	scratch_len := u64(256) * u64(r)
	if scratch_len > max_array_buffer_length {
		return OutputBufferLengthError{
			length: scratch_len
			limit:  max_array_buffer_length
		}
	}

	mut b := pbkdf2.key(password, salt, 1, int(buf_len), sha256.new())!

	words := int(block_len / 4)
	mut x := []u32{len: words}
	mut y := []u32{len: words}
	mut v := []u32{len: int(work_len / 4)}

	for i in u32(0) .. p {
		smix(mut b[int(u64(i) * block_len)..int(u64(i + 1) * block_len)], int(r), n, mut v, mut
			x, mut y)
	}

	return pbkdf2.key(password, b, 1, int(dk_len), sha256.new())
}
