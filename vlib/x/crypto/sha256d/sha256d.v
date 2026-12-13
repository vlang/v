// Copyright (c) 2026 metif12. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
// sha256d implements SHA-256d (double SHA-256) with a low-level state API.
//
// The normal entry points are sum256 and sum256d. The state API
// (initial_state, compress, midstate, sum_from_midstate) is for workloads
// that hash many messages sharing a whole-block prefix, such as
// proof-of-work loops or protocol header validation.
module sha256d

pub const block_size = 64
pub const digest_size = 32

const sha256_k = [u32(0x428a2f98), 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1,
	0x923f82a4, 0xab1c5ed5, 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe,
	0x9bdc06a7, 0xc19bf174, 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa,
	0x5cb0a9dc, 0x76f988da, 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147,
	0x06ca6351, 0x14292967, 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb,
	0x81c2c92e, 0x92722c85, 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624,
	0xf40e3585, 0x106aa070, 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a,
	0x5b9cca4f, 0x682e6ff3, 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb,
	0xbef9a3f7, 0xc67178f2]!

// initial_state returns the SHA-256 initial hash value.
@[inline]
pub fn initial_state() [8]u32 {
	return [u32(0x6a09e667), 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab,
		0x5be0cd19]!
}

@[inline]
fn rotr32(x u32, n u32) u32 {
	s := n & 31
	return (x >> s) | (x << ((32 - s) & 31))
}

// compress applies one 64-byte block to the hash state.
pub fn compress(mut state [8]u32, block []u8) {
	assert block.len == block_size
	mut w := [64]u32{}
	for i in 0 .. 16 {
		j := i * 4
		w[i] = (u32(block[j]) << 24) | (u32(block[j + 1]) << 16) | (u32(block[j + 2]) << 8) | u32(block[j + 3])
	}
	for i := 16; i < 64; i++ {
		s0 := rotr32(w[i - 15], 7) ^ rotr32(w[i - 15], 18) ^ (w[i - 15] >> 3)
		s1 := rotr32(w[i - 2], 17) ^ rotr32(w[i - 2], 19) ^ (w[i - 2] >> 10)
		w[i] = w[i - 16] + s0 + w[i - 7] + s1
	}
	mut a := state[0]
	mut b := state[1]
	mut c := state[2]
	mut d := state[3]
	mut e := state[4]
	mut f := state[5]
	mut g := state[6]
	mut h := state[7]
	for i in 0 .. 64 {
		s1 := rotr32(e, 6) ^ rotr32(e, 11) ^ rotr32(e, 25)
		ch := (e & f) ^ (~e & g)
		t1 := h + s1 + ch + sha256_k[i] + w[i]
		s0 := rotr32(a, 2) ^ rotr32(a, 13) ^ rotr32(a, 22)
		maj := (a & b) ^ (a & c) ^ (b & c)
		t2 := s0 + maj
		h = g
		g = f
		f = e
		e = d + t1
		d = c
		c = b
		b = a
		a = t1 + t2
	}
	state[0] += a
	state[1] += b
	state[2] += c
	state[3] += d
	state[4] += e
	state[5] += f
	state[6] += g
	state[7] += h
}

// state_to_bytes serialises a state in big-endian digest order.
pub fn state_to_bytes(state [8]u32) [32]u8 {
	mut out := [32]u8{}
	for i in 0 .. 8 {
		out[i * 4] = u8(state[i] >> 24)
		out[i * 4 + 1] = u8(state[i] >> 16)
		out[i * 4 + 2] = u8(state[i] >> 8)
		out[i * 4 + 3] = u8(state[i])
	}
	return out
}

// state_from_bytes parses a 32-byte digest into state words.
pub fn state_from_bytes(digest []u8) [8]u32 {
	assert digest.len == digest_size
	mut out := [8]u32{}
	for i in 0 .. 8 {
		j := i * 4
		out[i] = (u32(digest[j]) << 24) | (u32(digest[j + 1]) << 16) | (u32(digest[j + 2]) << 8) | u32(digest[j + 3])
	}
	return out
}

// sum256_state returns the SHA-256 state of data.
pub fn sum256_state(data []u8) [8]u32 {
	mut state := initial_state()
	mut msg := data.clone()
	bitlen := u64(data.len) * 8
	msg << u8(0x80)
	for msg.len % block_size != 56 {
		msg << u8(0)
	}
	for i := 7; i >= 0; i-- {
		msg << u8(bitlen >> u64(i * 8))
	}
	for off := 0; off < msg.len; off += block_size {
		compress(mut state, msg[off..off + block_size])
	}
	return state
}

// sum256 returns the SHA-256 digest of data.
pub fn sum256(data []u8) []u8 {
	return state_to_bytes(sum256_state(data))[..].clone()
}

// sum256d_state returns the SHA-256d state of data.
pub fn sum256d_state(data []u8) [8]u32 {
	first := sum256_state(data)
	return sum256_state(state_to_bytes(first)[..])
}

// sum256d returns the double SHA-256 digest of data.
pub fn sum256d(data []u8) []u8 {
	return state_to_bytes(sum256d_state(data))[..].clone()
}

// midstate compresses a prefix made of whole 64-byte blocks and returns the
// resulting state. Finish the message with sum_from_midstate.
pub fn midstate(prefix []u8) [8]u32 {
	assert prefix.len % block_size == 0
	mut state := initial_state()
	for off := 0; off < prefix.len; off += block_size {
		compress(mut state, prefix[off..off + block_size])
	}
	return state
}

// sum_from_midstate finishes a message whose whole-block prefix was already
// compressed. prefix_len is the length of that prefix and rest is everything
// after it. The result is the final SHA-256 state.
pub fn sum_from_midstate(mid [8]u32, prefix_len u64, rest []u8) [8]u32 {
	mut state := [8]u32{}
	for i in 0 .. 8 {
		state[i] = mid[i]
	}
	mut i := 0
	for i + block_size <= rest.len {
		compress(mut state, rest[i..i + block_size])
		i += block_size
	}
	mut block := [block_size]u8{}
	used := rest.len - i
	for j in 0 .. used {
		block[j] = rest[i + j]
	}
	block[used] = u8(0x80)
	if used >= 56 {
		compress(mut state, block[..])
		block = [block_size]u8{}
	}
	bitlen := (prefix_len + u64(rest.len)) * 8
	for j in 0 .. 8 {
		block[block_size - 1 - j] = u8(bitlen >> u64(j * 8))
	}
	compress(mut state, block[..])
	return state
}

// sumd_from_midstate is the double-hash variant of sum_from_midstate.
pub fn sumd_from_midstate(mid [8]u32, prefix_len u64, rest []u8) [8]u32 {
	first := sum_from_midstate(mid, prefix_len, rest)
	return sum256_state(state_to_bytes(first)[..])
}
