// Portable IEEE 754 fused multiply-add and rounding helpers, inspired by Odin's
// dev-2026-12a base:runtime additions (#8702). Every function in this file is
// pure V and needs no libm, so it works on freestanding and WASM targets as
// well as on hosted builds.
module math

import math.bits

const fmaf_inf_mask = u32(0x7f800000)
const fmaf_frac_mask = u32(0x007fffff)
const fmaf_implicit_bit = u32(0x00800000)
const fmaf_sign_bit = u32(0x80000000)
const fmaf_quiet_nan = u32(0x7fc00000)

// fmaf returns x*y + z with a single rounding to nearest, ties to even.
// It uses exact 128-bit fixed-point arithmetic on the binary32 significands,
// without forming an intermediate rounded product and without allocating.
//
// special cases are:
// - `fmaf(±0, y, ±0) = ±0` with the sign of the exact sum
// - `fmaf(±inf, 0, z) = nan`
// - `fmaf(±inf, y, ∓inf) = nan` for nonzero y
// - `fmaf(nan, y, z) = nan`
pub fn fmaf(x f32, y f32, z f32) f32 {
	bx, by, bz := f32_bits(x), f32_bits(y), f32_bits(z)
	if x != x || y != y || z != z {
		return f32_from_bits(fmaf_quiet_nan)
	}
	if bz & fmaf_inf_mask == fmaf_inf_mask {
		if bx & fmaf_inf_mask == fmaf_inf_mask || by & fmaf_inf_mask == fmaf_inf_mask {
			return x * y + z
		}
		// The exact product of two finite values is finite even if it would
		// overflow binary32, so the infinite addend alone determines the result.
		return z
	}
	if bx & fmaf_inf_mask == fmaf_inf_mask || by & fmaf_inf_mask == fmaf_inf_mask {
		return x * y + z
	}
	if x == 0 || y == 0 {
		return x * y + z
	}
	// The exact product of two binary32 significands has at most 48 significant
	// bits, so it fits exactly in a binary64 significand. A zero addend therefore
	// needs just one multiplication and one rounding to binary32, including the
	// sign of a negative product that underflows to zero.
	if z == 0 {
		return f32(f64(x) * f64(y))
	}
	xs, xm, xe := fmaf_split(bx)
	ys, ym, ye := fmaf_split(by)
	zs, zm, ze := fmaf_split(bz)
	ps := xs ^ ys
	pm := xm * ym
	pe := xe + ye
	if ps != zs && pe == ze && pm == zm {
		return 0.0
	}
	// Normalize both magnitudes to 64-bit words with the leading one at bit 63,
	// so exponent and word comparisons give the true magnitude order.
	p_shift := u32(bits.leading_zeros_64(pm))
	p_word, p_exp := pm << p_shift, pe - int(p_shift)
	z_word, z_exp := zm << 40, ze - 40
	mut big_word, mut big_exp, mut big_sign := p_word, p_exp, ps
	mut small_word, mut small_exp := z_word, z_exp
	if z_exp > p_exp || (z_exp == p_exp && z_word > p_word) {
		big_word, big_exp, big_sign = z_word, z_exp, zs
		small_word, small_exp = p_word, p_exp
	}
	mut s_hi, mut s_lo := u64(0), u64(0)
	mut s_sticky := false
	diff := big_exp - small_exp
	if diff == 0 {
		s_hi = small_word
	} else if diff < 64 {
		s_hi = small_word >> u32(diff)
		s_lo = small_word << u32(64 - diff)
	} else if diff == 64 {
		s_lo = small_word
	} else if diff < 128 {
		n := u32(diff - 64)
		s_lo = small_word >> n
		s_sticky = (small_word & ((u64(1) << n) - 1)) != 0
	} else {
		s_sticky = true
	}
	mut hi, mut lo := big_word, u64(0)
	mut sticky := s_sticky
	mut result_exp := big_exp - 64
	if ps == zs {
		mut carry := u64(0)
		lo, carry = bits.add_64(lo, s_lo, 0)
		mut overflow := u64(0)
		hi, overflow = bits.add_64(hi, s_hi, carry)
		if overflow != 0 {
			sticky = sticky || (lo & 1) != 0
			lo = (lo >> 1) | (hi << 63)
			hi = (hi >> 1) | (u64(1) << 63)
			result_exp++
		}
	} else {
		mut borrow := u64(0)
		lo, borrow = bits.sub_64(lo, s_lo, 0)
		hi, _ = bits.sub_64(hi, s_hi, borrow)
		if s_sticky {
			// The exact result is (hi,lo) - eps with 0 < eps < 1 unit of lo,
			// i.e. (hi,lo)-1 plus a nonzero tail below bit 0 of lo.
			mut borrow2 := u64(0)
			lo, borrow2 = bits.sub_64(lo, 1, 0)
			hi, _ = bits.sub_64(hi, 0, borrow2)
			sticky = true
		}
	}
	sgn := if ps == zs { ps } else { big_sign }
	return fmaf_round(sgn, hi, lo, sticky, result_exp)
}

// fmaf_split decomposes a finite nonzero binary32 into sign, normalized
// significand in [2^23, 2^24), and exponent such that |x| == mant * 2^exp.
fn fmaf_split(b u32) (u32, u64, int) {
	sgn_bits := b >> 31
	biased := int((b >> 23) & 0xff)
	frac := b & fmaf_frac_mask
	if biased == 0 {
		amount := u32(bits.leading_zeros_32(frac) - 8)
		return sgn_bits, u64(frac << amount), -149 - int(amount)
	}
	return sgn_bits, u64(frac | fmaf_implicit_bit), biased - 150
}

// fmaf_round rounds a positive magnitude (hi, lo, sticky) * 2^exp to binary32.
fn fmaf_round(sign u32, hi u64, lo u64, sticky bool, exp int) f32 {
	sign_bits := sign << 31
	if hi == 0 && lo == 0 {
		// Exact cancellation of opposite-signed operands yields +0 in
		// round-to-nearest, ties-to-even.
		return 0.0
	}
	bl := 128 - bits.leading_zeros_64(hi)
	msb_exp := exp + bl - 1
	subnormal := msb_exp < -126
	mut amount := msb_exp - 23 - exp
	if subnormal {
		amount = -149 - exp
	}
	mut q := u64(0)
	mut guard := false
	mut tail := sticky
	if amount <= 0 {
		_, q = fmaf_shl128(hi, lo, -amount)
	} else {
		_, q = fmaf_shr128(hi, lo, amount)
		guard = fmaf_bit128(hi, lo, amount - 1)
		tail = tail || fmaf_any_below128(hi, lo, amount - 1)
	}
	if guard && (tail || (q & 1) == 1) {
		q++
	}
	if subnormal {
		// q == 1<<23 naturally encodes the smallest normal number.
		return f32_from_bits(sign_bits | u32(q))
	}
	mut final_exp := msb_exp
	if q >= (u64(1) << 24) {
		q >>= 1
		final_exp++
	}
	if final_exp > 127 {
		return f32_from_bits(sign_bits | fmaf_inf_mask)
	}
	return f32_from_bits(sign_bits | (u32(final_exp + 127) << 23) | (u32(q) - (u32(1) << 23)))
}

fn fmaf_shr128(hi u64, lo u64, amount int) (u64, u64) {
	if amount <= 0 {
		return hi, lo
	}
	if amount >= 128 {
		return 0, 0
	}
	if amount >= 64 {
		return 0, hi >> u32(amount - 64)
	}
	return hi >> u32(amount), (lo >> u32(amount)) | (hi << u32(64 - amount))
}

fn fmaf_shl128(hi u64, lo u64, amount int) (u64, u64) {
	if amount <= 0 {
		return hi, lo
	}
	if amount >= 128 {
		return 0, 0
	}
	if amount >= 64 {
		return lo << u32(amount - 64), 0
	}
	return (hi << u32(amount)) | (lo >> u32(64 - amount)), lo << u32(amount)
}

fn fmaf_bit128(hi u64, lo u64, index int) bool {
	if index < 0 {
		return false
	}
	if index < 64 {
		return (lo >> u32(index) & 1) != 0
	}
	if index < 128 {
		return (hi >> u32(index - 64) & 1) != 0
	}
	return false
}

fn fmaf_any_below128(hi u64, lo u64, index int) bool {
	if index <= 0 {
		return false
	}
	if index >= 128 {
		return hi != 0 || lo != 0
	}
	if index == 64 {
		return lo != 0
	}
	if index < 64 {
		return (lo & ((u64(1) << u32(index)) - 1)) != 0
	}
	return lo != 0 || (hi & ((u64(1) << u32(index - 64)) - 1)) != 0
}

// truncf returns the integer part of x, rounded toward zero.
//
// special cases are:
// - `truncf(±0) = ±0`
// - `truncf(±inf) = ±inf`
// - `truncf(nan) = nan`
@[inline]
pub fn truncf(x f32) f32 {
	return f32(trunc(f64(x)))
}

// ceilf returns the least integer value greater than or equal to x.
//
// special cases are:
// - `ceilf(±0) = ±0`
// - `ceilf(±inf) = ±inf`
// - `ceilf(nan) = nan`
@[inline]
pub fn ceilf(x f32) f32 {
	return f32(ceil(f64(x)))
}

// nearbyint returns the nearest integer to x using the default round-to-nearest,
// ties-to-even mode, without allocating. IEEE 754 leaves the direction to the
// current rounding mode; this portable implementation assumes FE_TONEAREST.
//
// special cases are:
// - `nearbyint(±0) = ±0`
// - `nearbyint(±inf) = ±inf`
// - `nearbyint(nan) = nan`
@[inline]
pub fn nearbyint(x f64) f64 {
	return round_to_even(x)
}

// nearbyintf returns the nearest integer to x using round-to-nearest,
// ties-to-even (see nearbyint).
//
// special cases are:
// - `nearbyintf(±0) = ±0`
// - `nearbyintf(±inf) = ±inf`
// - `nearbyintf(nan) = nan`
@[inline]
pub fn nearbyintf(x f32) f32 {
	return f32(nearbyint(f64(x)))
}
