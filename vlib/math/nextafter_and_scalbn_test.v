module math

// nextafter(x, x) = x, and moving towards a greater y always increases the value by
// exactly one representable step (one ulp), which for 1.0 is 2**-52.
fn test_nextafter_steps_one_ulp_upwards() {
	assert nextafter(1.0, 1.0) == 1.0
	up := nextafter(1.0, 2.0)
	assert up == 1.0000000000000002
	assert up - 1.0 == pow(2.0, -52.0)
	assert up > 1.0
	assert nextafter(1.5, 2.0) - 1.5 == pow(2.0, -52.0)
	assert nextafter(2.0, 3.0) - 2.0 == pow(2.0, -51.0)
	assert nextafter(0.5, 1.0) - 0.5 == pow(2.0, -53.0)
}

fn test_nextafter_steps_one_ulp_downwards() {
	down := nextafter(1.0, 0.0)
	assert down == 0.9999999999999999
	assert 1.0 - down == pow(2.0, -53.0)
	assert down < 1.0
	// A step below 2.0 stays inside the [1, 2) binade, where the spacing is still 2**-52,
	// whereas a step above 2.0 lands in [2, 4) where it doubles to 2**-51.
	assert 2.0 - nextafter(2.0, 0.0) == pow(2.0, -52.0)
	assert 0.5 - nextafter(0.5, 0.0) == pow(2.0, -54.0)
}

// A step towards y and a step straight back must be exact inverses, so a round trip
// through the neighbouring value returns the starting value.
fn test_nextafter_round_trips() {
	for x in [f64(1.0), 1.5, 2.0, 3.75, 0.5, 1024.0, 1e-300]! {
		assert nextafter(nextafter(x, inf(1)), x) == x
		assert nextafter(nextafter(x, inf(-1)), x) == x
	}
	// Each further step moves strictly further away from x.
	mut v := 1.0
	for _ in 0 .. 5 {
		prev := v
		v = nextafter(v, 2.0)
		assert v > prev
	}
	// Five steps up take five steps to come back.
	assert nextafter(v, 1.0) < v
	mut back := v
	for _ in 0 .. 5 {
		back = nextafter(back, 1.0)
	}
	assert back == 1.0
}

// The direction is chosen by the target, not by the sign of x, so a negative x moves
// away from zero when y is more negative.
fn test_nextafter_direction_follows_the_target() {
	assert nextafter(-1.0, 0.0) == -0.9999999999999999
	assert nextafter(-1.0, 0.0) > -1.0
	assert nextafter(-1.0, -2.0) == -1.0000000000000002
	assert nextafter(-1.0, -2.0) < -1.0
	assert nextafter(1.0, inf(-1)) < 1.0
	assert nextafter(1.0, inf(1)) > 1.0
	assert nextafter(-1.0, inf(1)) > -1.0
}

fn test_nextafter_special_cases() {
	assert is_nan(nextafter(nan(), 1.0))
	assert is_nan(nextafter(1.0, nan()))
	assert nextafter(inf(1), inf(1)) == inf(1)
	assert nextafter(inf(-1), inf(-1)) == inf(-1)
	// Stepping away from the largest finite value saturates at infinity.
	assert nextafter(max_f64, inf(1)) == inf(1)
	assert nextafter(inf(-1), 0.0) == -max_f64
	// 0.0 and -0.0 compare equal, so nextafter(0, -0) returns x unchanged.
	assert nextafter(0.0, -0.0) == 0.0
}

// Zero is not a normal value, so the first step away from it is a subnormal with the
// sign of the target.
fn test_nextafter_leaves_zero_into_the_subnormals() {
	pos := nextafter(0.0, 1.0)
	assert pos == 5e-324
	assert pos > 0.0
	assert !signbit(pos)
	neg := nextafter(0.0, -1.0)
	assert neg == -5e-324
	assert neg < 0.0
	assert signbit(neg)
	assert f64_bits(pos) == 1
	assert f64_bits(neg) == sign_mask | 1
	// Stepping back towards zero from the smallest subnormal yields a positive zero.
	back := nextafter(pos, -1.0)
	assert back == 0.0
	assert !signbit(back)
}

fn test_nextafter32_steps_one_ulp() {
	assert nextafter32(f32(1.0), f32(1.0)) == f32(1.0)
	up := nextafter32(f32(1.0), f32(2.0))
	assert up == f32(1.0000001)
	assert up > f32(1.0)
	assert u32(f32_bits(up)) == u32(f32_bits(f32(1.0))) + 1
	down := nextafter32(f32(1.0), f32(0.0))
	assert down == f32(0.99999994)
	assert down < f32(1.0)
	assert u32(f32_bits(f32(1.0))) - u32(f32_bits(down)) == u32(1)
}

fn test_nextafter32_special_cases() {
	assert is_nan(f64(nextafter32(f32(nan()), f32(1.0))))
	assert is_nan(f64(nextafter32(f32(1.0), f32(nan()))))
	assert nextafter32(f32(inf(1)), f32(inf(1))) == f32(inf(1))
	assert nextafter32(f32(inf(-1)), f32(inf(-1))) == f32(inf(-1))
	assert nextafter32(f32(max_f32), f32(inf(1))) == f32(inf(1))
	assert nextafter32(f32(inf(-1)), f32(0.0)) == f32(-max_f32)
	assert nextafter32(f32(0.0), f32(-0.0)) == f32(0.0)
}

fn test_nextafter32_leaves_zero_into_the_subnormals() {
	pos := nextafter32(f32(0.0), f32(1.0))
	assert pos == f32(1e-45)
	assert pos > f32(0.0)
	assert u32(f32_bits(pos)) == u32(1)
	neg := nextafter32(f32(0.0), f32(-1.0))
	assert u32(f32_bits(neg)) == u32(1) | u32(0x80000000)
	assert neg < f32(0.0)
	back := nextafter32(pos, f32(-1.0))
	assert back == f32(0.0)
	assert !signbit(f64(back))
}

fn test_nextafter32_round_trips() {
	for x in [f32(1.0), 1.5, 2.0, 3.75, 0.5, 1024.0]! {
		assert nextafter32(nextafter32(x, f32(inf(1))), x) == x
		assert nextafter32(nextafter32(x, f32(inf(-1))), x) == x
	}
}

// The f32 and f64 variants must agree on the direction and on the subnormal entry.
fn test_nextafter_and_nextafter32_agree() {
	assert nextafter(1.0, 2.0) > 1.0
	assert nextafter32(f32(1.0), f32(2.0)) > f32(1.0)
	assert nextafter(1.0, 0.0) < 1.0
	assert nextafter32(f32(1.0), f32(0.0)) < f32(1.0)
	assert f64_bits(nextafter(0.0, 1.0)) == 1
	assert u32(f32_bits(nextafter32(f32(0.0), f32(1.0)))) == u32(1)
}

// scalbn(x, n) is x * 2**n, and ldexp is documented as exactly that, so the two must
// agree bit for bit for every exponent in the normal range.
fn test_scalbn_matches_ldexp() {
	for n in [-1074, -1000, -1022, -1023, -100, -52, -1, 0, 1, 52, 100, 1000, 1022, 1023]! {
		for x in [f64(1.0), -1.0, 1.5, -2.75, 0.5, 3.0]! {
			assert scalbn(x, n) == ldexp(x, n)
		}
	}
}

// Powers of two must be exact: 1.0 scaled by n is exactly 2**n, and scaling by n and
// then by -n returns the original value.
fn test_scalbn_scales_by_exact_powers_of_two() {
	assert scalbn(1.0, 0) == 1.0
	assert scalbn(1.0, 1) == 2.0
	assert scalbn(1.0, 10) == 1024.0
	assert scalbn(1.0, -10) == 0.0009765625
	assert scalbn(1.0, 52) == 4.503599627370496e+15
	assert scalbn(1.0, -52) == pow(2.0, -52.0)
	for n in [-60, -20, -1, 0, 1, 20, 60]! {
		assert scalbn(1.0, n) == pow(2.0, f64(n))
		assert scalbn(scalbn(1.0, n), -n) == 1.0
	}
	// The mantissa is scaled as well, so a non-power-of-two keeps its digits.
	assert scalbn(1.5, 3) == 12.0
	assert scalbn(-2.5, -4) == -0.15625
	assert scalbn(-1.0, 3) == -8.0
	assert scalbn(3.0, -1) == 1.5
	for n in [-40, -3, 0, 5, 40]! {
		for x in [f64(1.25), 3.5, -7.75, 0.1]! {
			assert scalbn(x, n) == x * pow(2.0, f64(n))
		}
	}
}

// Exponents past the f64 range saturate: the result overflows to +inf/-inf, matching
// the sign of the scaled value.
fn test_scalbn_overflows_to_infinity() {
	assert scalbn(1.0, 1024) == inf(1)
	assert scalbn(1.0, 2000) == inf(1)
	assert scalbn(1.0, 5000) == inf(1)
	assert scalbn(1.0, 3000) == inf(1)
	assert scalbn(-1.0, 2000) == inf(-1)
	// 2**1023 is still representable, so only 1024 and above overflow.
	assert is_finite(scalbn(1.0, 1023))
	assert !is_inf(scalbn(1.0, 1023), 0)
	assert scalbn(1.0, 1023) == 8.98846567431158e+307
	assert scalbn(1.0, 1022) == 4.49423283715579e+307
}

// Very negative exponents underflow. The smallest representable double is 2**-1074, so
// anything below that rounds to zero.
fn test_scalbn_underflows_through_the_subnormals() {
	assert scalbn(1.0, -1022) == 2.2250738585072014e-308
	assert scalbn(1.0, -1023) == 1.1125369292536007e-308
	assert scalbn(1.0, -1074) == 5e-324
	assert scalbn(1.0, -1200) == 0.0
	assert scalbn(1.0, -1075) == 0.0
	assert scalbn(1.0, -2046) == 0.0
	assert scalbn(1.0, -3100) == 0.0
	// The sign of the zero carries the sign of the input.
	assert scalbn(-1.0, -1200) == 0.0
	assert signbit(scalbn(-1.0, -1200))
}

fn test_scalbn_zero_and_infinity_pass_through() {
	assert scalbn(0.0, 5) == 0.0
	assert !signbit(scalbn(0.0, 5))
	assert signbit(scalbn(-0.0, 5))
	assert scalbn(inf(1), 5) == inf(1)
	assert scalbn(inf(-1), 5) == inf(-1)
	assert scalbn(inf(1), -5) == inf(1)
	assert is_nan(scalbn(nan(), 5))
}

// frexp and scalbn are inverse operations: f == frac * 2**exp, so scalbn of the
// decomposition must rebuild f exactly for normals and subnormals alike.
fn test_scalbn_inverts_frexp() {
	for x in [f64(1.0), -1.0, 0.5, 1.5, -12.75, 1024.0, 1e-300, 1e300, max_f64]! {
		frac, exp := frexp(x)
		assert abs(frac) >= 0.5
		assert abs(frac) < 1.0
		assert scalbn(frac, exp) == x
	}
	// Zero and the infinities decompose to themselves with exponent 0.
	for x in [f64(0.0), -0.0, inf(1), inf(-1)]! {
		frac, exp := frexp(x)
		assert frac == x
		assert exp == 0
	}
}
