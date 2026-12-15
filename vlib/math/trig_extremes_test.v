module math

fn test_atan2_underflowed_quotient_retains_quadrant() {
	tiny := f64_from_bits(1)
	for x in [-2.0, -22.0, -max_f64]! {
		assert atan2(tiny, x) == pi
		assert atan2(-tiny, x) == -pi
	}
	for x in [2.0, 22.0, max_f64]! {
		assert atan2(tiny, x) == 0
		assert !signbit(atan2(tiny, x))
		assert atan2(-tiny, x) == 0
		assert signbit(atan2(-tiny, x))
	}
}

fn test_hyperbolic_half_exponential_remains_finite() {
	// Independent 200-digit Decimal exp oracles, rounded to binary64.
	inputs := [709.0, 710.0, 710.4758600739439]!
	expected := [4.109203730777486e307, 1.1169973830808555e308, 1.7976931348621744e308]!
	for i, x in inputs {
		assert abs(sinh(x) / expected[i] - 1) < 8e-16
		assert abs(cosh(x) / expected[i] - 1) < 8e-16
		assert sinh(-x) == -sinh(x)
		assert cosh(-x) == cosh(x)
	}
	assert is_inf(sinh(711), 1)
	assert is_inf(sinh(-711), -1)
	assert is_inf(cosh(711), 1)
	assert is_inf(cosh(-711), 1)
	assert sinh(copysign(0, -1)) == 0
	assert signbit(sinh(copysign(0, -1)))
}
