import math

const f32_samples = [f32(1.0), f32(-2.5), f32(0.0), f32(-0.0), f32(math.inf(1)), f32(math.inf(-1)),
	f32(3.14159), f32(1e-30), f32(1e30)]!

const f64_samples = [f64(1.0), f64(-2.5), f64(0.0), f64(-0.0), f64(math.inf(1)), f64(math.inf(-1)),
	f64(3.14159), f64(1e-300), f64(1e300)]!

fn test_f32_bits_known_patterns() {
	assert math.f32_bits(f32(1.0)) == u32(0x3f800000)
	assert math.f32_bits(f32(-2.5)) == u32(0xc0200000)
	assert math.f32_bits(f32(0.0)) == u32(0x00000000)
	assert math.f32_bits(f32(-0.0)) == u32(0x80000000)
	assert math.f32_bits(f32(math.inf(1))) == u32(0x7f800000)
	assert math.f32_bits(f32(math.inf(-1))) == u32(0xff800000)
}

fn test_f32_from_bits_known_patterns() {
	assert math.f32_from_bits(u32(0x3f800000)) == f32(1.0)
	assert math.f32_from_bits(u32(0xc0200000)) == f32(-2.5)
	assert math.f32_from_bits(u32(0x00000000)) == f32(0.0)
	assert math.f32_from_bits(u32(0x7f800000)) == math.inf(1)
	assert math.f32_from_bits(u32(0xff800000)) == math.inf(-1)
}

fn test_f32_bits_round_trip() {
	for x in f32_samples {
		assert math.f32_from_bits(math.f32_bits(x)) == x
		assert math.f32_bits(math.f32_from_bits(math.f32_bits(x))) == math.f32_bits(x)
	}
}

// NaN has many bit patterns, so f32_from_bits(f32_bits(nan)) is checked on the
// pattern rather than by ==, which is false for NaN.
fn test_f32_nan_pattern_round_trip() {
	nan_pattern := math.f32_bits(f32(math.nan()))
	nan_value := math.f32_from_bits(nan_pattern)
	assert u32(nan_pattern) & u32(0x7f800000) == u32(0x7f800000)
	assert u32(nan_pattern) & u32(0x007fffff) != 0
	assert nan_value != nan_value
	assert math.f32_bits(nan_value) == nan_pattern
}

fn test_f64_bits_known_patterns() {
	assert math.f64_bits(1.0) == u64(0x3ff0000000000000)
	assert math.f64_bits(-2.5) == u64(0xc004000000000000)
	assert math.f64_bits(0.0) == u64(0x0000000000000000)
	assert math.f64_bits(math.inf(1)) == u64(0x7ff0000000000000)
	assert math.f64_bits(math.inf(-1)) == u64(0xfff0000000000000)
	assert math.f64_bits(math.nan()) == u64(0x7ff8000000000001)
}

fn test_f64_from_bits_known_patterns() {
	assert math.f64_from_bits(u64(0x3ff0000000000000)) == 1.0
	assert math.f64_from_bits(u64(0xc004000000000000)) == -2.5
	assert math.f64_from_bits(u64(0x7ff0000000000000)) == math.inf(1)
	assert math.f64_from_bits(u64(0xfff0000000000000)) == math.inf(-1)
}

fn test_f64_bits_round_trip() {
	for x in f64_samples {
		assert math.f64_from_bits(math.f64_bits(x)) == x
		assert math.f64_bits(math.f64_from_bits(math.f64_bits(x))) == math.f64_bits(x)
	}
}

fn test_f64_nan_pattern_round_trip() {
	nan_pattern := math.f64_bits(math.nan())
	nan_value := math.f64_from_bits(nan_pattern)
	assert nan_pattern & u64(0x7ff0000000000000) == u64(0x7ff0000000000000)
	assert nan_pattern & u64(0x000fffffffffffff) != 0
	assert nan_value != nan_value
	assert math.f64_bits(nan_value) == nan_pattern
}

fn test_get_high_word() {
	assert math.get_high_word(1.0) == u32(0x3ff00000)
	assert math.get_high_word(-1.0) == u32(0xbff00000)
	assert math.get_high_word(0.0) == u32(0x00000000)
	assert math.get_high_word(math.inf(1)) == u32(0x7ff00000)
	assert math.get_high_word(2.0) == u32(0x40000000)
	for x in f64_samples {
		assert math.get_high_word(x) == u32(math.f64_bits(x) >> 32)
	}
}

fn test_with_set_low_word() {
	assert math.f64_bits(math.with_set_low_word(1.0, 0)) == u64(0x3ff0000000000000)
	assert math.f64_bits(math.with_set_low_word(1.0, 0xffffffff)) == u64(0x3ff00000ffffffff)
	assert math.with_set_low_word(1.0, 0) == 1.0
	// only the low 32 bits are replaced
	for x in f64_samples {
		assert math.get_high_word(math.with_set_low_word(x, 0)) == math.get_high_word(x)
		assert math.with_set_low_word(x, u32(math.f64_bits(x))) == x
	}
}

fn test_with_set_high_word() {
	assert math.with_set_high_word(0.0, u32(0x3ff00000)) == 1.0
	assert math.with_set_high_word(0.0, u32(0x40000000)) == 2.0
	assert math.with_set_high_word(1.0, u32(0x80000000)) == -0.0
	assert math.f64_bits(math.with_set_high_word(1.0, u32(0x80000000))) == u64(0x8000000000000000)
	// only the high 32 bits are replaced; the low word survives untouched
	for x in f64_samples {
		hi := math.get_high_word(x)
		assert math.with_set_high_word(x, hi) == x
		assert u32(math.f64_bits(math.with_set_high_word(x, u32(0x7ff00000)))) == u32(math.f64_bits(x))
	}
}

fn test_round_to_even() {
	assert math.round_to_even(0.123) == 0.0
	assert math.round_to_even(123.12345) == 123.00
}

fn test_rount_to_even_edge() {
	vrounds_ := [f64(-0.0), 0.0, -0.5, 0.5, -1.0, 1.0, 0.12345, 1.2345, 12.345, 123.45, 1234.5,
		12345.0, -math.pi, math.pi, math.inf(-1), math.inf(1), math.nan()]!
	rounds_ := [f64(0.0), 0.0, -0.0, 0.0, -1.0, 1.0, 0.0, 1.0, 12.0, 123.0, 1234.0, 12345, -3.0,
		3.0, math.inf(-1), math.inf(1), math.nan()]!
	for i, v in vrounds_ {
		assert math.alike(math.round_to_even(v), rounds_[i])
	}
}

fn test_log_base() {
	assert math.log(math.e) == 1.0
}

fn test_log2_base() {
	assert math.log2(2.0) == 1.0
}

fn test_log2_exact_powers_of_two() {
	for exponent in -1074 .. 1024 {
		x := math.ldexp(1.0, exponent)
		assert math.log2(x) == f64(exponent), 'exponent: ${exponent}'
	}
}

fn test_log2_special_values() {
	assert math.log2(0.0) == math.inf(-1)
	assert math.log2(-0.0) == math.inf(-1)
	assert math.log2(math.inf(1)) == math.inf(1)
	assert math.is_nan(math.log2(-1.0))
	assert math.is_nan(math.log2(math.inf(-1)))
	assert math.is_nan(math.log2(math.nan()))
	assert math.abs(math.log2(3.0) - 1.584962500721156) < 1e-15
}

fn test_log10_base() {
	assert math.log10(10.0) == 1.0
	assert math.log10(0.00000000000000001) == -17.0
}

fn test_log1p_base() {
	assert math.log1p(math.e - 1) == 1.0
}

fn test_log1p_inf() {
	assert math.log1p(math.inf(1)) == math.inf(1)
	assert math.log1p(-1.0) == math.inf(-1)
	assert math.is_nan(math.log1p(math.inf(-1)))
}

fn test_log_b_base() {
	assert math.log_b(2.0) == 1.0
}

fn test_log_n_matches_log_quotient() {
	for x in [f64(0.25), 0.5, 2.0, math.e, 7.25, 1000.0]! {
		for b in [f64(2.0), 10.0, math.e]! {
			assert math.abs(math.log_n(x, b) - math.log(x) / math.log(b)) < 1e-13
		}
	}
}

fn test_log_n_same_base_is_one() {
	for b in [f64(2.0), 10.0, 0.5, math.e]! {
		assert math.log_n(b, b) == 1.0
	}
}

fn test_log_n_exact_powers() {
	assert math.log_n(8.0, 2.0) == 3.0
	assert math.log_n(100.0, 10.0) == 2.0
	assert math.log_n(1.0, 7.0) == 0.0
	// log_n(27, 3) is 3 up to the last ulp
	assert math.abs(math.log_n(27.0, 3.0) - 3.0) < 1e-15
}

fn test_ilog_b_is_the_binary_exponent() {
	assert math.ilog_b(1.0) == 0
	assert math.ilog_b(1.5) == 0
	assert math.ilog_b(2.0) == 1
	assert math.ilog_b(3.9) == 1
	assert math.ilog_b(7.999) == 2
	assert math.ilog_b(8.0) == 3
	assert math.ilog_b(255.0) == 7
	assert math.ilog_b(256.0) == 8
	assert math.ilog_b(257.0) == 8
	for k in [i32(0), 1, 2, 5, 10, 40]! {
		assert math.ilog_b(math.pow(2.0, f64(k))) == k
	}
}

fn test_ilog_b_documented_special_cases() {
	assert math.ilog_b(1.0) == 0
	assert math.ilog_b(2.0) == 1
	assert math.ilog_b(0.5) == -1
	assert math.ilog_b(0.0) == int(min_i32)
	assert math.ilog_b(math.nan()) == int(max_i32)
	assert math.ilog_b(math.inf(1)) == int(max_i32)
	assert math.ilog_b(math.inf(-1)) == int(max_i32)
}

fn test_cot_is_reciprocal_of_tan() {
	for x in [f64(0.1), 0.3, 0.7, 1.2, -0.4]! {
		assert math.cot(x) == 1.0 / math.tan(x)
	}
}

fn test_cot_exact_values() {
	assert math.abs(math.cot(math.pi / 4) - 1.0) < 1e-14
	assert math.cot(0.0) == math.inf(1)
}

fn test_logf() {
	assert math.logf(f32(1.0)) == f32(0.0)
	assert math.abs(math.logf(f32(math.e)) - f32(1.0)) < f32(1e-7)
	assert math.abs(math.logf(f32(10.0)) - f32(2.302585)) < f32(1e-6)
}

fn test_logf_special_values() {
	assert math.logf(f32(0.0)) == f32(math.inf(-1))
	assert math.logf(f32(-0.0)) == f32(math.inf(-1))
	assert math.logf(f32(math.inf(1))) == f32(math.inf(1))
	assert math.is_nan(math.logf(f32(-1.0)))
	assert math.is_nan(math.logf(f32(math.inf(-1))))
	assert math.is_nan(math.logf(f32(math.nan())))
	for bits in [u32(1), 0x00800000, 0x7f7fffff]! {
		x := math.f32_from_bits(bits)
		assert math.abs(math.logf(x) - f32(math.log(f64(x)))) < f32(1e-5)
	}
}

fn test_acosh() {
	assert math.close(math.acosh(1234567890.12345), 21.627134039822003)
	assert math.close(math.acosh(12.123456789), 3.1865840454481904)
}

fn test_asinh() {
	assert math.close(math.asinh(1234567890.12345), 21.627134039822003)
	assert math.close(math.asinh(12.123456789), 3.1899859431901603)
}
