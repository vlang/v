module math

fn test_log1mexp_special_and_accuracy() {
	neg_zero := f64_from_bits(u64(0x8000000000000000))
	assert is_inf(log1mexp(0.0), -1)
	assert is_inf(log1mexp(neg_zero), -1)
	assert f64_bits(log1mexp(inf(-1))) == f64_bits(0.0)
	assert is_nan(log1mexp(inf(1)))
	assert is_nan(log1mexp(nan()))
	assert is_nan(log1mexp(1e-20))
	assert is_nan(log1mexp(f64_from_bits(u64(1))))
	// Cancellation near zero and in the lower tail
	assert abs(log1mexp(-1e-20) - (-46.051701859880914)) < 1e-14
	assert abs(log1mexp(-1e-300) - (-690.7755278982137)) < 1e-12
	assert abs(log1mexp(-40.0) / (-4.248354255291589e-18) - 1.0) < 5e-15
	assert abs(log1mexp(-700.0) / (-9.85967654375977e-305) - 1.0) < 5e-15
	assert abs(log1mexp(-1.0) + 0.4586751453870819) < 2e-15
	// Continuity and monotonicity across the -ln(2) split
	below := nextafter(-ln2, inf(-1))
	above := nextafter(-ln2, 0.0)
	v_below := log1mexp(below)
	v_at := log1mexp(-ln2)
	v_above := log1mexp(above)
	assert abs(v_at + ln2) < 1e-15
	assert v_below >= v_at && v_at >= v_above
	assert abs(v_below - v_above) < 1e-14
}
