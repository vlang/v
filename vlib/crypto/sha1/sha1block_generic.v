// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
// This is the generic version with no architecture optimizations.
// In its own file so that an architecture
// optimized version can be substituted
module sha1

const _k0 = u32(0x5A827999)
const _k1 = u32(0x6ED9EBA1)
const _k2 = u32(0x8F1BBCDC)
const _k3 = u32(0xCA62C1D6)

@[direct_array_access; ignore_overflow]
fn block_generic(mut dig Digest, p_ []u8) {
	unsafe {
		// off is the start of the current block. See `write` for why `p_` is not resliced.
		mut off := 0
		mut w := [16]u32{}
		mut h0 := dig.h[0]
		mut h1 := dig.h[1]
		mut h2 := dig.h[2]
		mut h3 := dig.h[3]
		mut h4 := dig.h[4]
		for p_.len - off >= chunk {
			// Can interlace the computation of w with the
			// rounds below if needed for speed.
			for i in 0 .. 16 {
				j := off + i * 4
				w[i] = u32(p_[j]) << 24 | u32(p_[j + 1]) << 16 | u32(p_[j + 2]) << 8 | u32(p_[j + 3])
			}
			mut a := h0
			mut b := h1
			mut c := h2
			mut d := h3
			mut e := h4
			// Each of the four 20-iteration rounds
			// differs only in the computation of f and
			// the choice of K (_k0, _k1, etc).
			mut i := 0
			for i < 16 {
				f := b & c | (~b) & d
				t := ((a << 5) | (a >> 27)) + f + e + w[i & 0xf] + u32(_k0)
				e = d
				d = c
				c = ((b << 30) | (b >> 2))
				b = a
				a = t
				i++
			}
			for i < 20 {
				tmp := w[(i - 3) & 0xf] ^ w[(i - 8) & 0xf] ^ w[(i - 14) & 0xf] ^ w[i & 0xf]
				w[i & 0xf] = (tmp << 1) | (tmp >> (32 - 1))
				f := b & c | (~b) & d
				t := ((a << 5) | (a >> 27)) + f + e + w[i & 0xf] + u32(_k0)
				e = d
				d = c
				c = ((b << 30) | (b >> 2))
				b = a
				a = t
				i++
			}
			for i < 40 {
				tmp := w[(i - 3) & 0xf] ^ w[(i - 8) & 0xf] ^ w[(i - 14) & 0xf] ^ w[i & 0xf]
				w[i & 0xf] = (tmp << 1) | (tmp >> (32 - 1))
				f := b ^ c ^ d
				t := ((a << 5) | (a >> 27)) + f + e + w[i & 0xf] + u32(_k1)
				e = d
				d = c
				c = ((b << 30) | (b >> 2))
				b = a
				a = t
				i++
			}
			for i < 60 {
				tmp := w[(i - 3) & 0xf] ^ w[(i - 8) & 0xf] ^ w[(i - 14) & 0xf] ^ w[i & 0xf]
				w[i & 0xf] = (tmp << 1) | (tmp >> (32 - 1))
				f := ((b | c) & d) | (b & c)
				t := ((a << 5) | (a >> 27)) + f + e + w[i & 0xf] + u32(_k2)
				e = d
				d = c
				c = ((b << 30) | (b >> 2))
				b = a
				a = t
				i++
			}
			for i < 80 {
				tmp := w[(i - 3) & 0xf] ^ w[(i - 8) & 0xf] ^ w[(i - 14) & 0xf] ^ w[i & 0xf]
				w[i & 0xf] = (tmp << 1) | (tmp >> (32 - 1))
				f := b ^ c ^ d
				t := ((a << 5) | (a >> 27)) + f + e + w[i & 0xf] + u32(_k3)
				e = d
				d = c
				c = ((b << 30) | (b >> 2))
				b = a
				a = t
				i++
			}
			h0 += a
			h1 += b
			h2 += c
			h3 += d
			h4 += e
			off += chunk
		}
		dig.h[0] = h0
		dig.h[1] = h1
		dig.h[2] = h2
		dig.h[3] = h3
		dig.h[4] = h4
	}
}
