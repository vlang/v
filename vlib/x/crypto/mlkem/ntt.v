module mlkem

// Montgomery and Barrett reduction constants for q = 3329, R = 2^16.
const q_inv = i32(-3327) // q^(-1) mod 2^16 in signed 16-bit representation
const mont_r2_mod_q = i16(1353) // (2^16)^2 mod 3329
const inv_ntt_f = i16(1441) // 128^(-1) * (2^16)^2 mod 3329
const barrett_v = i32(20159) // floor(2^26 / 3329 + 1/2)

// Precomputed twiddle factors zeta^(BitRev_7(i)) * 2^16 mod 3329 in signed 16-bit Montgomery form.
const zetas_mont = [
	i16(2285),
	2571,
	2970,
	1812,
	1493,
	1422,
	287,
	202,
	3158,
	622,
	1577,
	182,
	962,
	2127,
	1855,
	1468,
	573,
	2004,
	264,
	383,
	2500,
	1458,
	1727,
	3199,
	2648,
	1017,
	732,
	608,
	1787,
	411,
	3124,
	1758,
	1223,
	652,
	2777,
	1015,
	2036,
	1491,
	3047,
	1785,
	516,
	3321,
	3009,
	2663,
	1711,
	2167,
	126,
	1469,
	2476,
	3239,
	3058,
	830,
	107,
	1908,
	3082,
	2378,
	2931,
	961,
	1821,
	2604,
	448,
	2264,
	677,
	2054,
	2226,
	430,
	555,
	843,
	2078,
	871,
	1550,
	105,
	422,
	587,
	177,
	3094,
	3038,
	2869,
	1574,
	1653,
	3083,
	778,
	1159,
	3182,
	2552,
	1483,
	2727,
	1119,
	1739,
	644,
	2457,
	349,
	418,
	329,
	3173,
	3254,
	817,
	1097,
	603,
	610,
	1322,
	2044,
	1864,
	384,
	2114,
	3193,
	1218,
	1994,
	2455,
	220,
	2142,
	1670,
	2144,
	1799,
	2051,
	794,
	1819,
	2475,
	2459,
	478,
	3221,
	3021,
	996,
	991,
	958,
	1869,
	1522,
	1628,
]

// Poly represents a polynomial of degree < 256 over Z_3329.
type Poly = [256]i16

@[inline]
fn montgomery_reduce(a i32) i16 {
	t := i16(a * q_inv)
	return i16((a - i32(t) * i32(q)) >> 16)
}

@[inline]
fn barrett_reduce(a i16) i16 {
	t := (barrett_v * i32(a) + (i32(1) << 25)) >> 26
	return i16(i32(a) - t * i32(q))
}

@[inline]
fn fqmul(a i16, b i16) i16 {
	return montgomery_reduce(i32(a) * i32(b))
}

// Branchlessly maps any i16 into canonical representative [0, q - 1].
@[inline]
fn normalize_q(x i16) i16 {
	mut a := barrett_reduce(x)
	a += (a >> 15) & i16(q)
	a -= i16(q)
	a += (a >> 15) & i16(q)
	return a
}

@[direct_array_access; inline]
fn copy_poly(src Poly) Poly {
	mut out := Poly{}
	for i in 0 .. n {
		out[i] = src[i]
	}
	return out
}

// poly_reduce_inplace normalizes every coefficient of `r` into [0, q - 1] in constant time.
@[direct_array_access]
fn poly_reduce_inplace(mut r [256]i16) {
	for i in 0 .. n {
		r[i] = normalize_q(r[i])
	}
}

// poly_reduce normalizes every coefficient of `r` into [0, q - 1] in constant time.
@[direct_array_access]
fn poly_reduce(r Poly) Poly {
	mut out := copy_poly(r)
	poly_reduce_inplace(mut out)
	return out
}

// poly_add_inplace adds `b` into `a` coefficient-wise with Barrett reduction.
@[direct_array_access]
fn poly_add_inplace(mut a [256]i16, b &[256]i16) {
	for i in 0 .. n {
		a[i] = barrett_reduce(a[i] + b[i])
	}
}

// poly_add adds two polynomials coefficient-wise (without modular normalization).
@[direct_array_access]
fn poly_add(a Poly, b Poly) Poly {
	mut out := copy_poly(a)
	lb := copy_poly(b)
	poly_add_inplace(mut out, &lb)
	return out
}

// poly_sub_into writes `a - b` coefficient-wise into `out` with Barrett reduction.
@[direct_array_access]
fn poly_sub_into(a &[256]i16, b &[256]i16, mut out [256]i16) {
	for i in 0 .. n {
		out[i] = barrett_reduce(a[i] - b[i])
	}
}

// poly_sub subtracts two polynomials coefficient-wise.
@[direct_array_access]
fn poly_sub(a Poly, b Poly) Poly {
	la := copy_poly(a)
	lb := copy_poly(b)
	mut out := Poly{}
	poly_sub_into(&la, &lb, mut out)
	return out
}

// poly_tomont_inplace converts coefficients in `a` from Montgomery R^-1 factor back to
// standard domain in place.
@[direct_array_access]
fn poly_tomont_inplace(mut a [256]i16) {
	for i in 0 .. n {
		a[i] = fqmul(a[i], mont_r2_mod_q)
	}
}

// poly_tomont converts coefficients from Montgomery R^-1 factor back to standard domain
// by multiplying by R^2 mod q via Montgomery multiplication.
@[direct_array_access]
fn poly_tomont(a Poly) Poly {
	mut out := copy_poly(a)
	poly_tomont_inplace(mut out)
	return out
}

// ntt_inplace computes the forward Number Theoretic Transform (FIPS 203 Algorithm 9) in place.
@[direct_array_access]
fn ntt_inplace(mut r [256]i16) {
	mut k := 1
	mut length := 128
	for length >= 2 {
		mut start := 0
		for start < n {
			zeta := zetas_mont[k]
			k++
			for j := start; j < start + length; j++ {
				t := fqmul(zeta, r[j + length])
				r[j + length] = r[j] - t
				r[j] = r[j] + t
			}
			start += 2 * length
		}
		length >>= 1
	}
	for i in 0 .. n {
		r[i] = barrett_reduce(r[i])
	}
}

// ntt computes the forward Number Theoretic Transform (FIPS 203 Algorithm 9).
@[direct_array_access]
fn ntt(input Poly) Poly {
	mut r := copy_poly(input)
	ntt_inplace(mut r)
	return r
}

// inv_ntt_inplace computes the inverse Number Theoretic Transform (FIPS 203 Algorithm 10)
// in place, scaling output by R mod q so composition with Montgomery basemul cancels R^-1.
@[direct_array_access]
fn inv_ntt_inplace(mut r [256]i16) {
	mut k := 127
	mut length := 2
	for length <= 128 {
		mut start := 0
		for start < n {
			zeta := zetas_mont[k]
			k--
			for j := start; j < start + length; j++ {
				t := r[j]
				r[j] = barrett_reduce(t + r[j + length])
				r[j + length] = r[j + length] - t
				r[j + length] = fqmul(zeta, r[j + length])
			}
			start += 2 * length
		}
		length <<= 1
	}
	for i in 0 .. n {
		r[i] = fqmul(r[i], inv_ntt_f)
	}
}

// inv_ntt computes the inverse Number Theoretic Transform (FIPS 203 Algorithm 10),
// scaling output by R mod q so composition with Montgomery basemul cancels R^-1.
@[direct_array_access]
fn inv_ntt(input Poly) Poly {
	mut r := copy_poly(input)
	inv_ntt_inplace(mut r)
	return r
}

@[inline]
fn basemul_pair(a0 i16, a1 i16, b0 i16, b1 i16, zeta i16) (i16, i16) {
	mut r0 := fqmul(a1, b1)
	r0 = fqmul(r0, zeta)
	r0 += fqmul(a0, b0)
	mut r1 := fqmul(a0, b1)
	r1 += fqmul(a1, b0)
	return r0, r1
}

// poly_basemul_mont_into writes the NTT-domain product `a * b / R mod q` into `r`.
@[direct_array_access]
fn poly_basemul_mont_into(a &[256]i16, b &[256]i16, mut r [256]i16) {
	for i in 0 .. 64 {
		z := zetas_mont[64 + i]
		idx := 4 * i
		r0, r1 := basemul_pair(a[idx], a[idx + 1], b[idx], b[idx + 1], z)
		r2, r3 := basemul_pair(a[idx + 2], a[idx + 3], b[idx + 2], b[idx + 3], -z)
		r[idx] = r0
		r[idx + 1] = r1
		r[idx + 2] = r2
		r[idx + 3] = r3
	}
}

// poly_basemul_mont_acc accumulates the NTT-domain product `a * b / R mod q` into `acc`
// with Barrett reduction.
@[direct_array_access]
fn poly_basemul_mont_acc(mut acc [256]i16, a &[256]i16, b &[256]i16) {
	for i in 0 .. 64 {
		z := zetas_mont[64 + i]
		idx := 4 * i
		r0, r1 := basemul_pair(a[idx], a[idx + 1], b[idx], b[idx + 1], z)
		r2, r3 := basemul_pair(a[idx + 2], a[idx + 3], b[idx + 2], b[idx + 3], -z)
		acc[idx] = barrett_reduce(acc[idx] + r0)
		acc[idx + 1] = barrett_reduce(acc[idx + 1] + r1)
		acc[idx + 2] = barrett_reduce(acc[idx + 2] + r2)
		acc[idx + 3] = barrett_reduce(acc[idx + 3] + r3)
	}
}

// poly_basemul_mont computes the product of two NTT-domain polynomials divided by R mod q.
@[direct_array_access]
fn poly_basemul_mont(a Poly, b Poly) Poly {
	la := copy_poly(a)
	lb := copy_poly(b)
	mut r := Poly{}
	poly_basemul_mont_into(&la, &lb, mut r)
	return r
}
