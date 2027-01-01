module math

const odin_f32_nan = u32(0x7fc00000)
const odin_f32_pos_zero = u32(0x00000000)
const odin_f32_neg_zero = u32(0x80000000)
const odin_f32_pos_inf = u32(0x7f800000)
const odin_f32_neg_inf = u32(0xff800000)

fn test_odin_rounding_special_values() {
	for bits in [odin_f32_pos_zero, odin_f32_neg_zero, odin_f32_pos_inf, odin_f32_neg_inf,
		odin_f32_nan] {
		x := f32_from_bits(bits)
		assert f32_bits(truncf(x)) == bits, 'truncf(${bits.hex()})'
		assert f32_bits(ceilf(x)) == bits, 'ceilf(${bits.hex()})'
		assert f32_bits(floorf(x)) == bits, 'floorf(${bits.hex()})'
		assert f32_bits(nearbyintf(x)) == bits, 'nearbyintf(${bits.hex()})'
		want_fmaf := if bits == odin_f32_neg_zero { odin_f32_pos_zero } else { bits }
		assert f32_bits(fmaf(x, 1.0, 0.0)) == want_fmaf || is_nan(x), 'fmaf(${bits.hex()}, 1, 0)'
	}
	for bits in [u64(0), sign_mask, uvinf, uvneginf, uvnan] {
		x := f64_from_bits(bits)
		assert f64_bits(trunc(x)) == bits, 'trunc(${bits.hex()})'
		assert f64_bits(ceil(x)) == bits, 'ceil(${bits.hex()})'
		assert f64_bits(floor(x)) == bits, 'floor(${bits.hex()})'
		assert f64_bits(nearbyint(x)) == bits, 'nearbyint(${bits.hex()})'
		want_fma := if bits == sign_mask { u64(0) } else { bits }
		assert f64_bits(fma(x, 1.0, 0.0)) == want_fma || is_nan(x), 'fma(${bits.hex()}, 1, 0)'
	}
}

fn test_odin_rounding_ties_and_zeros() {
	// Ties to even with round-to-nearest default mode.
	assert f64_bits(nearbyint(0.5)) == 0
	assert f64_bits(nearbyint(-0.5)) == sign_mask
	assert nearbyint(1.5) == 2.0
	assert nearbyint(-1.5) == -2.0
	assert nearbyint(2.5) == 2.0
	assert nearbyint(-2.5) == -2.0
	assert f64_bits(nearbyint(-0.49)) == sign_mask
	assert nearbyint(0.51) == 1.0
	assert nearbyint(9007199254740992.0) == 9007199254740992.0
	assert f32_bits(nearbyintf(0.5)) == odin_f32_pos_zero
	assert f32_bits(nearbyintf(-0.5)) == odin_f32_neg_zero
	assert nearbyintf(1.5) == 2.0
	assert nearbyintf(-1.5) == -2.0
	assert nearbyintf(2.5) == 2.0
	assert nearbyintf(-2.5) == -2.0
	assert nearbyintf(0.25) == 0.0
	assert nearbyintf(-0.25) == -0.0
	// Ties away from zero and toward zero for trunc/ceil/floor.
	assert f32_bits(truncf(-0.125)) == odin_f32_neg_zero
	assert f32_bits(ceilf(-0.125)) == odin_f32_neg_zero
	assert f32_bits(floorf(-0.125)) == u32(0xbf800000)
	assert truncf(-1.999) == -1.0
	assert ceilf(-1.999) == -1.0
	assert floorf(-1.999) == -2.0
	assert truncf(1.999) == 1.0
	assert ceilf(1.999) == 2.0
	assert floorf(1.999) == 1.0
}

fn test_odin_fmaf_special_values() {
	nan := f32_from_bits(odin_f32_nan)
	inf := f32_from_bits(odin_f32_pos_inf)
	assert is_nan(fmaf(nan, 1.0, 1.0))
	assert is_nan(fmaf(1.0, nan, 1.0))
	assert is_nan(fmaf(1.0, 1.0, nan))
	assert is_nan(fmaf(inf, 0.0, 1.0))
	assert is_nan(fmaf(0.0, inf, 1.0))
	assert is_nan(fmaf(inf, 1.0, -inf))
	assert fmaf(inf, 1.0, 1.0) == inf
	assert fmaf(inf, -1.0, 1.0) == -inf
	assert fmaf(1.0, 1.0, inf) == inf
	// An infinitesimally small negative product with a +0 addend keeps its sign.
	assert f32_bits(fmaf(-f32_from_bits(0x00000001), f32_from_bits(0x00000001), 0.0)) == odin_f32_neg_zero
	assert f32_bits(fmaf(-f32_from_bits(0x00000001), f32_from_bits(0x00000001), -0.0)) == odin_f32_neg_zero
	assert f32_bits(fmaf(f32_from_bits(0x00000001), f32_from_bits(0x00000001), 0.0)) == odin_f32_pos_zero
	assert f32_bits(fmaf(0.0, -1.0, -0.0)) == odin_f32_neg_zero
	assert f32_bits(fmaf(-0.0, -1.0, -0.0)) == odin_f32_pos_zero
	assert f32_bits(fmaf(-0.0, 1.0, -0.0)) == odin_f32_neg_zero
	// Exact cancellation of opposite-signed equal products yields +0.
	assert f32_bits(fmaf(1.5, 2.5, -3.75)) == odin_f32_pos_zero
}

fn test_odin_fmaf_exactness_and_rounding() {
	// (1 + 2^-23) * (1 - 2^-23) - 1 == -2^-46 exactly, which rounded twice
	// would lose the tiny residual to -0.
	assert f32_bits(fmaf(f32_from_bits(0x3f800001), f32_from_bits(0x3f7ffffe),
		-1.0)) == u32(0xa8800000)
	// Exact halfway cases round to even significand: 2^-24 is half an ulp at 1.
	one := f32(1.0)
	half_ulp := f32_from_bits(0x33800000) // 2^-24
	assert fmaf(one, one, half_ulp) == one
	assert fmaf(one, one, 3.0 * half_ulp) == f32_from_bits(0x3f800002)
	assert f32_bits(fmaf(-one, -one, -half_ulp)) == u32(0x3f7fffff)
	// 2^-75 * 2^-75 == 2^-150, exactly half of the smallest subnormal 2^-149.
	tiny := f32_from_bits(0x1a000000) // 2^-75
	max_sub := f32_from_bits(0x007fffff)
	assert fmaf(tiny, tiny, 0.0) == 0.0
	assert fmaf(-tiny, -tiny, 0.0) == -0.0
	assert f32_bits(fmaf(tiny, tiny, f32_from_bits(0x00000001))) == u32(2)
	assert f32_bits(fmaf(tiny, tiny, f32_from_bits(0x00000002))) == u32(2)
	// Largest subnormal plus 2^-150 is a halfway case that rounds up to the
	// smallest normal (even significand).
	assert fmaf(tiny, tiny, max_sub) == f32_from_bits(0x00800000)
	assert f32_bits(fmaf(-tiny, -tiny, -max_sub)) == u32(0x807ffffe)
	// Large exponent gap: the smaller summand is only a sticky bit.
	assert fmaf(one, one, f32_from_bits(0x00000001)) == one
	assert f32_bits(fmaf(-one, -one, -f32_from_bits(0x00000001))) == u32(0x3f800000)
	// Overflow in the exact sum rounds to infinity.
	assert is_inf(fmaf(max_f32, max_f32, -max_f32), 1)
	assert is_inf(fmaf(-max_f32, max_f32, max_f32), -1)
	// Subnormal product 2^-70 * 2^-70 == 2^-140.
	small := f32_from_bits(0x1c800000) // 2^-70
	assert fmaf(small, small, 0.0) == f32_from_bits(0x00000200)
	assert f32_bits(fmaf(-small, -small, f32_from_bits(0x00000200))) == u32(0x00000400)
}

fn test_odin_pure_fallback_special_values() {
	assert is_nan(pure_sin(inf(1)))
	assert is_nan(pure_cos(inf(-1)))
	si, co := pure_sincos(inf(1))
	assert is_nan(si) && is_nan(co)
	assert is_nan(pure_sin(nan()))
	assert pure_sin(0.0) == 0.0
	assert f64_bits(pure_sin(-0.0)) == sign_mask
	assert pure_cos(0.0) == 1.0
	assert pure_cos(-0.0) == 1.0
	assert pure_exp(0.0) == 1.0
	assert pure_exp(inf(1)) == inf(1)
	assert pure_exp(inf(-1)) == 0.0
	assert is_nan(pure_exp(nan()))
	assert is_nan(pure_pow(-1.0, 0.5))
	assert pure_pow(2.0, 3.0) == 8.0
	assert pure_powf(2.0, 3.0) == 8.0
}
