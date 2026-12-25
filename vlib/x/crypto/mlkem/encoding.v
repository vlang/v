module mlkem

// Constant-time Barrett multiplier: ceil(2^36 / 3329) = 20642679.
// Exact for all compress inputs ((norm << d) + 1664) with norm in 0..3328, d in {1,4,5,10,11}
// and all 12-bit decode inputs c in 0..4095.
const barrett_compress_m = u64(20642679)

@[inline]
fn compress_coeff(d int, x i16) u16 {
	norm := u64(normalize_q(x))
	mask := (u64(1) << u64(d)) - 1
	val := (norm << u64(d)) + u64(1664)
	return u16(((val * barrett_compress_m) >> 36) & mask)
}

@[inline]
fn decompress_coeff(d int, y u16) i16 {
	return i16(((u64(y) * u64(q)) + (u64(1) << u64(d - 1))) >> u64(d))
}

@[inline]
fn barrett_mod_q_u12(c u16) i16 {
	q_hat := (u64(c) * barrett_compress_m) >> 36
	return i16(u64(c) - q_hat * u64(q))
}

@[direct_array_access]
fn byte_encode_12_into(mut out []u8, off int, poly &[256]i16) {
	for i in 0 .. 128 {
		t0 := u16(normalize_q(poly[2 * i]))
		t1 := u16(normalize_q(poly[2 * i + 1]))
		out[off + 3 * i] = u8(t0)
		out[off + 3 * i + 1] = u8((t0 >> 8) | (t1 << 4))
		out[off + 3 * i + 2] = u8(t1 >> 4)
	}
}

@[direct_array_access]
fn byte_encode_12(poly Poly) []u8 {
	lp := copy_poly(poly)
	mut out := []u8{len: 384}
	byte_encode_12_into(mut out, 0, &lp)
	return out
}

// Decodes 384 bytes into 256 12-bit integers reduced mod q in constant time
// (FIPS 203 Alg. 6 for dk_pke).
@[direct_array_access]
fn byte_decode_12_into(bytes []u8, mut out [256]i16) {
	for i in 0 .. 128 {
		b0 := u16(bytes[3 * i])
		b1 := u16(bytes[3 * i + 1])
		b2 := u16(bytes[3 * i + 2])
		c0 := (b0 | (b1 << 8)) & 0x0fff
		c1 := ((b1 >> 4) | (b2 << 4)) & 0x0fff
		out[2 * i] = barrett_mod_q_u12(c0)
		out[2 * i + 1] = barrett_mod_q_u12(c1)
	}
}

@[direct_array_access]
fn byte_decode_12(bytes []u8) Poly {
	mut out := Poly{}
	byte_decode_12_into(bytes, mut out)
	return out
}

// Decodes 384 bytes from a previously validated encapsulation key where all coefficients < 3329.
@[direct_array_access]
fn byte_decode_12_unchecked_into(bytes []u8, mut out [256]i16) {
	for i in 0 .. 128 {
		b0 := u16(bytes[3 * i])
		b1 := u16(bytes[3 * i + 1])
		b2 := u16(bytes[3 * i + 2])
		out[2 * i] = i16((b0 | (b1 << 8)) & 0x0fff)
		out[2 * i + 1] = i16(((b1 >> 4) | (b2 << 4)) & 0x0fff)
	}
}

// Decodes 384 bytes into 256 coefficients in [0, q - 1], failing if any coefficient >= 3329
// (FIPS 203 Section 7.2 encapsulation key modulus check).
@[direct_array_access]
fn byte_decode_12_checked_into(bytes []u8, mut out [256]i16) ! {
	if bytes.len != 384 {
		return error('mlkem: invalid 12-bit polynomial byte length ${bytes.len}')
	}
	for i in 0 .. 128 {
		b0 := u16(bytes[3 * i])
		b1 := u16(bytes[3 * i + 1])
		b2 := u16(bytes[3 * i + 2])
		c0 := (b0 | (b1 << 8)) & 0x0fff
		c1 := ((b1 >> 4) | (b2 << 4)) & 0x0fff
		if c0 >= u16(q) || c1 >= u16(q) {
			return error('mlkem: encapsulation key coefficient out of range [0, 3328]')
		}
		out[2 * i] = i16(c0)
		out[2 * i + 1] = i16(c1)
	}
}

@[direct_array_access]
fn byte_decode_12_checked(bytes []u8) !Poly {
	mut out := Poly{}
	byte_decode_12_checked_into(bytes, mut out)!
	return out
}

@[direct_array_access]
fn poly_compress_encode_into(d int, mut out []u8, off int, poly &[256]i16) {
	match d {
		1 {
			for i in 0 .. 32 {
				mut b := u8(0)
				for j in 0 .. 8 {
					b |= u8(compress_coeff(1, poly[8 * i + j])) << u8(j)
				}
				out[off + i] = b
			}
		}
		4 {
			for i in 0 .. 128 {
				t0 := u8(compress_coeff(4, poly[2 * i]))
				t1 := u8(compress_coeff(4, poly[2 * i + 1]))
				out[off + i] = t0 | (t1 << 4)
			}
		}
		5 {
			for i in 0 .. 32 {
				t0 := compress_coeff(5, poly[8 * i + 0])
				t1 := compress_coeff(5, poly[8 * i + 1])
				t2 := compress_coeff(5, poly[8 * i + 2])
				t3 := compress_coeff(5, poly[8 * i + 3])
				t4 := compress_coeff(5, poly[8 * i + 4])
				t5 := compress_coeff(5, poly[8 * i + 5])
				t6 := compress_coeff(5, poly[8 * i + 6])
				t7 := compress_coeff(5, poly[8 * i + 7])
				out[off + 5 * i + 0] = u8(t0 | (t1 << 5))
				out[off + 5 * i + 1] = u8((t1 >> 3) | (t2 << 2) | (t3 << 7))
				out[off + 5 * i + 2] = u8((t3 >> 1) | (t4 << 4))
				out[off + 5 * i + 3] = u8((t4 >> 4) | (t5 << 1) | (t6 << 6))
				out[off + 5 * i + 4] = u8((t6 >> 2) | (t7 << 3))
			}
		}
		10 {
			for i in 0 .. 64 {
				t0 := compress_coeff(10, poly[4 * i + 0])
				t1 := compress_coeff(10, poly[4 * i + 1])
				t2 := compress_coeff(10, poly[4 * i + 2])
				t3 := compress_coeff(10, poly[4 * i + 3])
				out[off + 5 * i + 0] = u8(t0)
				out[off + 5 * i + 1] = u8((t0 >> 8) | (t1 << 2))
				out[off + 5 * i + 2] = u8((t1 >> 6) | (t2 << 4))
				out[off + 5 * i + 3] = u8((t2 >> 4) | (t3 << 6))
				out[off + 5 * i + 4] = u8(t3 >> 2)
			}
		}
		else {
			// d == 11
			for i in 0 .. 32 {
				t0 := compress_coeff(11, poly[8 * i + 0])
				t1 := compress_coeff(11, poly[8 * i + 1])
				t2 := compress_coeff(11, poly[8 * i + 2])
				t3 := compress_coeff(11, poly[8 * i + 3])
				t4 := compress_coeff(11, poly[8 * i + 4])
				t5 := compress_coeff(11, poly[8 * i + 5])
				t6 := compress_coeff(11, poly[8 * i + 6])
				t7 := compress_coeff(11, poly[8 * i + 7])
				out[off + 11 * i + 0] = u8(t0)
				out[off + 11 * i + 1] = u8((t0 >> 8) | (t1 << 3))
				out[off + 11 * i + 2] = u8((t1 >> 5) | (t2 << 6))
				out[off + 11 * i + 3] = u8(t2 >> 2)
				out[off + 11 * i + 4] = u8((t2 >> 10) | (t3 << 1))
				out[off + 11 * i + 5] = u8((t3 >> 7) | (t4 << 4))
				out[off + 11 * i + 6] = u8((t4 >> 4) | (t5 << 7))
				out[off + 11 * i + 7] = u8(t5 >> 1)
				out[off + 11 * i + 8] = u8((t5 >> 9) | (t6 << 2))
				out[off + 11 * i + 9] = u8((t6 >> 6) | (t7 << 5))
				out[off + 11 * i + 10] = u8(t7 >> 3)
			}
		}
	}
}

@[direct_array_access]
fn poly_compress_encode(d int, poly Poly) []u8 {
	lp := copy_poly(poly)
	mut out := []u8{len: 32 * d}
	poly_compress_encode_into(d, mut out, 0, &lp)
	return out
}

@[direct_array_access]
fn poly_decode_decompress_into(d int, bytes []u8, mut out [256]i16) {
	match d {
		1 {
			for i in 0 .. 32 {
				b := bytes[i]
				for j in 0 .. 8 {
					out[8 * i + j] = decompress_coeff(1, u16((b >> u8(j)) & 1))
				}
			}
		}
		4 {
			for i in 0 .. 128 {
				b := bytes[i]
				out[2 * i] = decompress_coeff(4, u16(b & 0x0f))
				out[2 * i + 1] = decompress_coeff(4, u16(b >> 4))
			}
		}
		5 {
			for i in 0 .. 32 {
				r0 := u16(bytes[5 * i + 0])
				r1 := u16(bytes[5 * i + 1])
				r2 := u16(bytes[5 * i + 2])
				r3 := u16(bytes[5 * i + 3])
				r4 := u16(bytes[5 * i + 4])
				out[8 * i + 0] = decompress_coeff(5, r0 & 0x1f)
				out[8 * i + 1] = decompress_coeff(5, ((r0 >> 5) | (r1 << 3)) & 0x1f)
				out[8 * i + 2] = decompress_coeff(5, (r1 >> 2) & 0x1f)
				out[8 * i + 3] = decompress_coeff(5, ((r1 >> 7) | (r2 << 1)) & 0x1f)
				out[8 * i + 4] = decompress_coeff(5, ((r2 >> 4) | (r3 << 4)) & 0x1f)
				out[8 * i + 5] = decompress_coeff(5, (r3 >> 1) & 0x1f)
				out[8 * i + 6] = decompress_coeff(5, ((r3 >> 6) | (r4 << 2)) & 0x1f)
				out[8 * i + 7] = decompress_coeff(5, (r4 >> 3) & 0x1f)
			}
		}
		10 {
			for i in 0 .. 64 {
				r0 := u16(bytes[5 * i + 0])
				r1 := u16(bytes[5 * i + 1])
				r2 := u16(bytes[5 * i + 2])
				r3 := u16(bytes[5 * i + 3])
				r4 := u16(bytes[5 * i + 4])
				out[4 * i + 0] = decompress_coeff(10, (r0 | (r1 << 8)) & 0x3ff)
				out[4 * i + 1] = decompress_coeff(10, ((r1 >> 2) | (r2 << 6)) & 0x3ff)
				out[4 * i + 2] = decompress_coeff(10, ((r2 >> 4) | (r3 << 4)) & 0x3ff)
				out[4 * i + 3] = decompress_coeff(10, ((r3 >> 6) | (r4 << 2)) & 0x3ff)
			}
		}
		else {
			// d == 11
			for i in 0 .. 32 {
				r0 := u16(bytes[11 * i + 0])
				r1 := u16(bytes[11 * i + 1])
				r2 := u16(bytes[11 * i + 2])
				r3 := u16(bytes[11 * i + 3])
				r4 := u16(bytes[11 * i + 4])
				r5 := u16(bytes[11 * i + 5])
				r6 := u16(bytes[11 * i + 6])
				r7 := u16(bytes[11 * i + 7])
				r8 := u16(bytes[11 * i + 8])
				r9 := u16(bytes[11 * i + 9])
				r10 := u16(bytes[11 * i + 10])
				out[8 * i + 0] = decompress_coeff(11, (r0 | (r1 << 8)) & 0x7ff)
				out[8 * i + 1] = decompress_coeff(11, ((r1 >> 3) | (r2 << 5)) & 0x7ff)
				out[8 * i + 2] = decompress_coeff(11, ((r2 >> 6) | (r3 << 2) | (r4 << 10)) & 0x7ff)
				out[8 * i + 3] = decompress_coeff(11, ((r4 >> 1) | (r5 << 7)) & 0x7ff)
				out[8 * i + 4] = decompress_coeff(11, ((r5 >> 4) | (r6 << 4)) & 0x7ff)
				out[8 * i + 5] = decompress_coeff(11, ((r6 >> 7) | (r7 << 1) | (r8 << 9)) & 0x7ff)
				out[8 * i + 6] = decompress_coeff(11, ((r8 >> 2) | (r9 << 6)) & 0x7ff)
				out[8 * i + 7] = decompress_coeff(11, ((r9 >> 5) | (r10 << 3)) & 0x7ff)
			}
		}
	}
}

@[direct_array_access]
fn poly_decode_decompress(d int, bytes []u8) Poly {
	mut out := Poly{}
	poly_decode_decompress_into(d, bytes, mut out)
	return out
}
