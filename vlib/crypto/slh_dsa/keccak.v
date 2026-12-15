module slh_dsa

// Zero-allocation stack-allocated SHAKE-256 sponge (FIPS 202) for SLH-DSA.

const keccak_rc = [
	u64(0x0000000000000001),
	0x0000000000008082,
	0x800000000000808a,
	0x8000000080008000,
	0x000000000000808b,
	0x0000000080000001,
	0x8000000080008081,
	0x8000000000008009,
	0x000000000000008a,
	0x0000000000000088,
	0x0000000080008009,
	0x000000008000000a,
	0x000000008000808b,
	0x800000000000008b,
	0x8000000000008089,
	0x8000000000008003,
	0x8000000000008002,
	0x8000000000000080,
	0x000000000000800a,
	0x800000008000000a,
	0x8000000080008081,
	0x8000000000008080,
	0x0000000080000001,
	0x8000000080008008,
]!

const shake256_rate = 136

struct Shake256State {
mut:
	a   [25]u64
	buf [136]u8
	pos int
}

@[inline]
fn rotl64(x u64, k u32) u64 {
	return (x << k) | (x >> (64 - k))
}

@[direct_array_access; inline]
fn load_u64_le(b []u8, off int) u64 {
	return u64(b[off]) | (u64(b[off + 1]) << 8) | (u64(b[off + 2]) << 16) | (u64(b[off + 3]) << 24) | (u64(b[off + 4]) << 32) | (u64(b[off + 5]) << 40) | (u64(b[off + 6]) << 48) | (u64(b[off + 7]) << 56)
}

@[direct_array_access]
fn (mut k Shake256State) keccak_f1600() {
	mut a00 := k.a[0]
	mut a10 := k.a[1]
	mut a20 := k.a[2]
	mut a30 := k.a[3]
	mut a40 := k.a[4]
	mut a01 := k.a[5]
	mut a11 := k.a[6]
	mut a21 := k.a[7]
	mut a31 := k.a[8]
	mut a41 := k.a[9]
	mut a02 := k.a[10]
	mut a12 := k.a[11]
	mut a22 := k.a[12]
	mut a32 := k.a[13]
	mut a42 := k.a[14]
	mut a03 := k.a[15]
	mut a13 := k.a[16]
	mut a23 := k.a[17]
	mut a33 := k.a[18]
	mut a43 := k.a[19]
	mut a04 := k.a[20]
	mut a14 := k.a[21]
	mut a24 := k.a[22]
	mut a34 := k.a[23]
	mut a44 := k.a[24]

	for round in 0 .. 24 {
		c0 := a00 ^ a01 ^ a02 ^ a03 ^ a04
		c1 := a10 ^ a11 ^ a12 ^ a13 ^ a14
		c2 := a20 ^ a21 ^ a22 ^ a23 ^ a24
		c3 := a30 ^ a31 ^ a32 ^ a33 ^ a34
		c4 := a40 ^ a41 ^ a42 ^ a43 ^ a44

		d0 := c4 ^ rotl64(c1, 1)
		d1 := c0 ^ rotl64(c2, 1)
		d2 := c1 ^ rotl64(c3, 1)
		d3 := c2 ^ rotl64(c4, 1)
		d4 := c3 ^ rotl64(c0, 1)

		a00 ^= d0
		a01 ^= d0
		a02 ^= d0
		a03 ^= d0
		a04 ^= d0
		a10 ^= d1
		a11 ^= d1
		a12 ^= d1
		a13 ^= d1
		a14 ^= d1
		a20 ^= d2
		a21 ^= d2
		a22 ^= d2
		a23 ^= d2
		a24 ^= d2
		a30 ^= d3
		a31 ^= d3
		a32 ^= d3
		a33 ^= d3
		a34 ^= d3
		a40 ^= d4
		a41 ^= d4
		a42 ^= d4
		a43 ^= d4
		a44 ^= d4

		// Rho and Pi: b[x][y] = rotl(a[x'][y'], r[x'][y'])
		b00 := a00
		b01 := rotl64(a30, 28)
		b02 := rotl64(a10, 1)
		b03 := rotl64(a40, 27)
		b04 := rotl64(a20, 62)

		b10 := rotl64(a11, 44)
		b11 := rotl64(a41, 20)
		b12 := rotl64(a21, 6)
		b13 := rotl64(a01, 36)
		b14 := rotl64(a31, 55)

		b20 := rotl64(a22, 43)
		b21 := rotl64(a02, 3)
		b22 := rotl64(a32, 25)
		b23 := rotl64(a12, 10)
		b24 := rotl64(a42, 39)

		b30 := rotl64(a33, 21)
		b31 := rotl64(a13, 45)
		b32 := rotl64(a43, 8)
		b33 := rotl64(a23, 15)
		b34 := rotl64(a03, 41)

		b40 := rotl64(a44, 14)
		b41 := rotl64(a24, 61)
		b42 := rotl64(a04, 18)
		b43 := rotl64(a34, 56)
		b44 := rotl64(a14, 2)

		a00 = b00 ^ ((~b10) & b20)
		a10 = b10 ^ ((~b20) & b30)
		a20 = b20 ^ ((~b30) & b40)
		a30 = b30 ^ ((~b40) & b00)
		a40 = b40 ^ ((~b00) & b10)

		a01 = b01 ^ ((~b11) & b21)
		a11 = b11 ^ ((~b21) & b31)
		a21 = b21 ^ ((~b31) & b41)
		a31 = b31 ^ ((~b41) & b01)
		a41 = b41 ^ ((~b01) & b11)

		a02 = b02 ^ ((~b12) & b22)
		a12 = b12 ^ ((~b22) & b32)
		a22 = b22 ^ ((~b32) & b42)
		a32 = b32 ^ ((~b42) & b02)
		a42 = b42 ^ ((~b02) & b12)

		a03 = b03 ^ ((~b13) & b23)
		a13 = b13 ^ ((~b23) & b33)
		a23 = b23 ^ ((~b33) & b43)
		a33 = b33 ^ ((~b43) & b03)
		a43 = b43 ^ ((~b03) & b13)

		a04 = b04 ^ ((~b14) & b24)
		a14 = b14 ^ ((~b24) & b34)
		a24 = b24 ^ ((~b34) & b44)
		a34 = b34 ^ ((~b44) & b04)
		a44 = b44 ^ ((~b04) & b14)

		a00 ^= keccak_rc[round]
	}

	k.a[0] = a00
	k.a[1] = a10
	k.a[2] = a20
	k.a[3] = a30
	k.a[4] = a40
	k.a[5] = a01
	k.a[6] = a11
	k.a[7] = a21
	k.a[8] = a31
	k.a[9] = a41
	k.a[10] = a02
	k.a[11] = a12
	k.a[12] = a22
	k.a[13] = a32
	k.a[14] = a42
	k.a[15] = a03
	k.a[16] = a13
	k.a[17] = a23
	k.a[18] = a33
	k.a[19] = a43
	k.a[20] = a04
	k.a[21] = a14
	k.a[22] = a24
	k.a[23] = a34
	k.a[24] = a44
}

@[direct_array_access; inline]
fn (mut k Shake256State) xor_buf_and_permute() {
	for i in 0 .. 17 {
		o := i << 3
		k.a[i] ^= u64(k.buf[o]) | (u64(k.buf[o + 1]) << 8) | (u64(k.buf[o + 2]) << 16) | (u64(k.buf[o + 3]) << 24) | (u64(k.buf[o + 4]) << 32) | (u64(k.buf[o + 5]) << 40) | (u64(k.buf[o + 6]) << 48) | (u64(k.buf[o + 7]) << 56)
	}
	k.keccak_f1600()
}

@[direct_array_access]
fn (mut k Shake256State) absorb(data []u8) {
	mut off := 0
	if k.pos > 0 {
		rem := shake256_rate - k.pos
		take := if data.len < rem { data.len } else { rem }
		for i in 0 .. take {
			k.buf[k.pos + i] = data[i]
		}
		k.pos += take
		off = take
		if k.pos < shake256_rate {
			return
		}
		k.xor_buf_and_permute()
		k.pos = 0
	}
	for data.len - off >= shake256_rate {
		for i in 0 .. 17 {
			k.a[i] ^= load_u64_le(data, off + (i << 3))
		}
		k.keccak_f1600()
		off += shake256_rate
	}
	for i in off .. data.len {
		k.buf[i - off] = data[i]
	}
	k.pos = data.len - off
}

@[direct_array_access]
fn (mut k Shake256State) finalize_and_squeeze(mut out []u8, out_len int) {
	for i in k.pos .. shake256_rate {
		k.buf[i] = 0
	}
	k.buf[k.pos] ^= 0x1f
	k.buf[shake256_rate - 1] ^= 0x80
	k.xor_buf_and_permute()
	k.pos = 0

	mut off := 0
	for off < out_len {
		take := if out_len - off < shake256_rate { out_len - off } else { shake256_rate }
		full := take >> 3
		for i in 0 .. full {
			lane := k.a[i]
			o := off + (i << 3)
			out[o + 0] = u8(lane)
			out[o + 1] = u8(lane >> 8)
			out[o + 2] = u8(lane >> 16)
			out[o + 3] = u8(lane >> 24)
			out[o + 4] = u8(lane >> 32)
			out[o + 5] = u8(lane >> 40)
			out[o + 6] = u8(lane >> 48)
			out[o + 7] = u8(lane >> 56)
		}
		rem := take & 7
		if rem != 0 {
			lane := k.a[full]
			o := off + (full << 3)
			for j in 0 .. rem {
				out[o + j] = u8(lane >> u32(8 * j))
			}
		}
		off += take
		if off < out_len {
			k.keccak_f1600()
		}
	}
}
