module math

// floor returns the greatest integer value less than or equal to x.
//
// special cases are:
// - `floor(±0) = ±0`
// - `floor(±inf) = ±inf`
// - `floor(nan) = nan`
pub fn floor(x f64) f64 {
	if x == 0 || is_nan(x) || is_inf(x, 0) {
		return x
	}
	if x < 0 {
		mut d, fract := modf(-x)
		if fract != 0.0 {
			d = d + 1
		}
		return -d
	}
	d, _ := modf(x)
	return d
}

// floorf returns the greatest integer value less than or equal to x.
//
// special cases are:
// - `floor(±0) = ±0`
// - `floor(±inf) = ±inf`
// - `floor(nan) = nan`
pub fn floorf(x f32) f32 {
	// TODO
	return f32(floor(f64(x)))
	/*
	if x == 0 || is_nan(x) || is_inf(x, 0) {
		return x
	}
	if x < 0 {
		mut d, fract := modf(-x)
		if fract != 0.0 {
			d = d + 1
		}
		return -d
	}
	d, _ := modf(x)
	return d
	*/
}

// ceil returns the least integer value greater than or equal to x.
//
// special cases are:
// - `ceil(±0) = ±0`
// - `ceil(±inf) = ±inf`
// - `ceil(nan) = nan`
pub fn ceil(x f64) f64 {
	return -floor(-x)
}

// trunc returns the integer value of x.
//
// special cases are:
// - `trunc(±0) = ±0`
// - `trunc(±inf) = ±inf`
// - `trunc(nan) = nan`
pub fn trunc(x f64) f64 {
	if x == 0 || is_nan(x) || is_inf(x, 0) {
		return x
	}
	d, _ := modf(x)
	return d
}

// round returns the nearest integer, rounding half away from zero.
//
// special cases are:
// - `round(±0) = ±0`
// - `round(±inf) = ±inf`
// - `round(nan) = nan`
pub fn round(x f64) f64 {
	mut bits := f64_bits(x)
	mut e_ := (bits >> shift) & mask
	if e_ < bias {
		// Round abs(x) < 1 including denormals.
		bits &= sign_mask // +-0
		if e_ == bias - u64(1) {
			bits |= uvone // +-1
		}
	} else if e_ < bias + shift {
		// Round any abs(x) >= 1 containing a fractional component [0,1).
		//
		// Numbers with larger exponents are returned unchanged since they
		// must be either an integer, infinity, or NaN.
		half := u64(1) << (shift - 1)
		e_ -= bias
		bits += half >> e_
		bits &= ~(frac_mask >> e_)
	}
	return f64_from_bits(bits)
}

// round_sig returns x rounded to sig_digits significant digits.
// i.e `assert round_sig(4.3239437319748394, 6) == 4.32394`
//
// sig_digits below 1 or above 16 leaves x unchanged: an f64 carries at most
// 17 significant decimal digits, so there is nothing left to round.
pub fn round_sig(x f64, sig_digits int) f64 {
	if x == 0 || is_nan(x) || is_inf(x, 0) {
		return x
	}
	if sig_digits < 1 || sig_digits > 16 {
		return x
	}
	exponent := int(floor(log10(abs(x))))
	scale := pow10(sig_digits - 1 - exponent)
	if scale == 0 || is_inf(scale, 0) {
		// the scale exceeds the f64 range; x is subnormal or at the range edge
		return x
	}
	res := round(x * scale) / scale
	if is_inf(res, 0) {
		// rounding overflowed the f64 range; keep the finite input
		return x
	}
	return res
}

// round_to_even returns the nearest integer, rounding ties to even.
//
// special cases are:
// - `round_to_even(±0) = ±0`
// - `round_to_even(±inf) = ±inf`
// - `round_to_even(nan) = nan`
pub fn round_to_even(x f64) f64 {
	mut bits := f64_bits(x)
	mut e_ := (bits >> shift) & mask
	if e_ >= bias {
		// round abs(x) >= 1.
		// - Large numbers without fractional components, infinity, and nan are unchanged.
		// - Add 0.499.. or 0.5 before truncating depending on whether the truncated
		// number is even or odd (respectively).
		half_minus_ulp := u64(u64(1) << (shift - 1)) - 1
		e_ -= u64(bias)
		bits += safe_shift(half_minus_ulp + safe_shift(bits, shift - e_) & 1, e_)
		bits &= ~safe_shift(frac_mask, e_)
	} else if e_ == bias - 1 && bits & frac_mask != 0 {
		// round 0.5 < abs(x) < 1.
		bits = bits & sign_mask | uvone // +-1
	} else {
		// round abs(x) <= 0.5 including denormals.
		bits &= sign_mask // +-0
	}
	return f64_from_bits(bits)
}

@[inline]
fn safe_shift(value u64, shift u64) u64 {
	return if shift > u64(63) {
		u64(0)
	} else {
		value >> shift
	}
}
