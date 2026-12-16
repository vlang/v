module math

fn approx(a f64, b f64) bool {
	d := a - b
	if d < 0 {
		return -d < 1e-12 * (if b < 0 { -b } else { b }) || -d < 1e-12
	}
	return d < 1e-12 * b || d < 1e-12
}

fn test_lgamma_known_values() {
	assert approx(lgamma(1.0), 0.0)
	assert approx(lgamma(5.0), 3.1780538303479458) // ln(24)
	assert approx(lgamma(0.5), 0.5723649429247001) // ln(sqrt(pi))
	assert approx(lgamma(10.0), 12.801827480081469) // ln(362880)
	assert lgamma(0.0) == inf(1)
	assert lgamma(-2.0) == inf(1)
	assert lgamma(nan()) != lgamma(nan())
	assert lgamma(inf(1)) == inf(1)
}

fn test_remainder_ieee() {
	assert remainder(5.0, 3.0) == -1.0 // 5/3 rounds to 2 (ties not involved)
	assert remainder(4.0, 3.0) == 1.0
	assert remainder(2.5, 2.0) == 0.5 // 1.25 -> 1
	assert remainder(3.5, 2.0) == -0.5 // 1.75 -> 2
	assert remainder(-5.0, 3.0) == 1.0
	assert remainder(1.0, 0.0) != remainder(1.0, 0.0)
	assert remainder(inf(1), 2.0) != remainder(inf(1), 2.0)
	assert remainder(2.0, inf(1)) == 2.0
}

fn test_fma_and_floor_mod() {
	assert fma(2.0, 3.0, 4.0) == 10.0
	assert fma(0.0, 1.0, 5.0) == 5.0
	assert floor_mod(-1.0, 3.0) == 2.0 // Python semantics
	assert floor_mod(5.0, 3.0) == 2.0
	assert floor_mod(-5.0, 3.0) == 1.0
	assert floor_mod(5.0, -3.0) == -1.0
	assert floor_mod(6.0, 3.0) == 0.0
	assert floor_mod(1.0, 0.0) != floor_mod(1.0, 0.0)
}

fn test_floor_div() {
	// Floored quotient, the counterpart of floor_mod (issue #31082).
	assert floor_div(-10.0, 7.0) == -2.0
	assert floor_div(10.0, -7.0) == -2.0
	assert floor_div(-10.0, -7.0) == 1.0
	assert floor_div(10.0, 7.0) == 1.0
	assert floor_div(6.0, 3.0) == 2.0
	assert floor_div(-6.0, 3.0) == -2.0
	assert floor_div(5.5, 2.0) == 2.0
	assert floor_div(-5.5, 2.0) == -3.0
	// Quotient/remainder invariant: q * y + r == x.
	for x in [-10.0, -5.5, -1.0, 0.0, 1.0, 5.5, 10.0]! {
		for y in [-7.0, -3.0, -1.5, 1.5, 3.0, 7.0]! {
			q := floor_div(x, y)
			r := floor_mod(x, y)
			assert q * y + r == x
			if y > 0 {
				assert q * y <= x
			} else {
				assert q * y >= x
			}
		}
	}
	// Zero divisor and NaN propagate as NaN, like floor_mod.
	assert floor_div(1.0, 0.0) != floor_div(1.0, 0.0)
	assert is_nan(floor_div(1.0, 0.0))
	assert is_nan(floor_div(nan(), 1.0))
	assert is_nan(floor_div(1.0, nan()))
	// Integer dividends promote to f64, including magnitudes above max i64,
	// and fractional float divisors work (astronomy/signal-processing case).
	a := -10
	assert floor_div(a, 7.0) == -2.0
	assert floor_mod(a, 7.0) == 4.0
	assert floor_div(10.0, 2.5) == 4.0
	assert floor_mod(10.0, 2.5) == 0.0
	assert floor_div(-10.0, 2.5) == -4.0
	big := 1e19
	assert floor_div(big, 7.0) * 7.0 + floor_mod(big, 7.0) == big
	// Divisors without an exact binary representation, like 0.3, pi and e
	// (also suggested in the discussion of PR #31083): binary rounding makes
	// the true quotient shift slightly off an integer boundary, which must
	// not flip the floored result to the neighbouring integer.
	y3 := 0.3
	assert floor_div(1.0, y3) == 3.0 // 1.0 / 0.3 is near 3.33, never near 4.0
	assert approx(floor_mod(1.0, y3), 0.1)
	assert floor_div(-1.0, y3) == -4.0 // -3.33 floored toward -inf
	assert approx(floor_mod(-1.0, y3), 0.2)
	assert floor_div(pi, y3) == 10.0 // pi / 0.3 is near 10.47
	assert approx(floor_mod(pi, y3), pi - 3.0)
	assert floor_div(2.0, pi) == 0.0
	assert floor_mod(2.0, pi) == 2.0
	assert floor_div(-2.0, pi) == -1.0
	assert approx(floor_mod(-2.0, pi), pi - 2.0)
	assert floor_div(10.0, e) == 3.0 // 10.0 / e is near 3.68
	assert approx(floor_mod(10.0, e), 10.0 - 3.0 * e)
	assert floor_div(-10.0, e) == -4.0 // -3.68 floored toward -inf
	assert approx(floor_mod(-10.0, e), 4.0 * e - 10.0)
	// The invariant still holds for these divisors, allowing for f64 rounding.
	for x in [-10.0, -1.0, 1.0, 10.0]! {
		for y in [y3, pi, e]! {
			q := floor_div(x, y)
			r := floor_mod(x, y)
			assert approx(q * y + r, x)
			if y > 0 {
				assert q * y <= x
			} else {
				assert q * y >= x
			}
		}
	}
}

fn test_angle_conversion() {
	assert approx(to_degrees(pi), 180.0)
	assert approx(to_radians(180.0), pi)
	assert approx(to_degrees(pi / 2), 90.0)
	assert to_degrees(0.0) == 0.0
}

fn test_powers_of_two() {
	assert next_power_of_two(1) == 1
	assert next_power_of_two(2) == 2
	assert next_power_of_two(3) == 4
	assert next_power_of_two(1000) == 1024
	assert next_power_of_two(1024) == 1024
	assert next_power_of_two(0) == 1
	assert next_power_of_two(u64(1) << 62) == u64(1) << 62
	assert next_power_of_two((u64(1) << 63) + 1) == 0, '2^64 overflows u64'
	assert is_power_of_two(1)
	assert is_power_of_two(1024)
	assert !is_power_of_two(0)
	assert !is_power_of_two(1000)
	assert is_power_of_two(u64(1) << 63), '2^63 is a power of two in u64'
	assert next_power_of_two(u64(1) << 63) == u64(1) << 63
}

fn test_classify() {
	assert classify(0.0) == .zero
	assert classify(-0.0) == .zero
	assert classify(1.0) == .normal
	assert classify(-1.5) == .normal
	assert classify(nan()) == .nan
	assert classify(inf(1)) == .infinite
	assert classify(inf(-1)) == .infinite
	assert classify(1e-320) == .subnormal // below 2.2250738585072014e-308
	assert classify(2.2250738585072014e-308) == .normal
}

fn test_ieee_remainder_large_quotients_and_zero() {
	assert remainder(4294967297.5, 1.0) == -0.5
	assert remainder(-4294967297.5, 1.0) == 0.5
	assert remainder(max_f64, 1.0) == 0.0
	assert remainder(max_f64, 0.5) == 0.0, 'finite division overflow must not produce NaN'
	assert remainder(1.0, inf(1)) == 1.0
	assert signbit(remainder(-4.0, 2.0))
	assert signbit(remainder(-0.0, 3.0))
	assert !signbit(remainder(4.0, -2.0))
	assert signbit(floor_mod(4.0, -2.0))
	assert !signbit(floor_mod(-4.0, 2.0))
	assert is_nan(remainder(inf(1), 1.0))
	assert is_nan(remainder(1.0, 0.0))
}

fn test_fma_single_rounding_and_finite_overflow_cancellation() {
	x := 1.0 + exp2(-27.0)
	y := 1.0 - exp2(-27.0)
	assert fma(x, y, -1.0) == -exp2(-54.0)
	assert fma(max_f64, 2.0, -max_f64) == max_f64
	assert is_nan(fma(0.0, inf(1), 1.0))
	assert signbit(fma(-0.0, 2.0, -0.0))
}

fn test_lgamma_existing_special_values_and_large_inputs() {
	for x in [inf(-1), inf(1), -1000000.5, 1000000.0, -0.0000000001]! {
		assert lgamma(x) == log_gamma(x)
	}
	assert is_nan(lgamma(nan()))
	assert is_inf(lgamma(-2.0), 1)
}

type SignedZero32 = f32

type SignedZero64 = f64

fn test_abs_float_alias_signed_zero() {
	for value in [SignedZero32(0), SignedZero32(f32_from_bits(0x80000000))]! {
		assert f32_bits(f32(abs(value))) == 0
	}
	for value in [SignedZero64(0), SignedZero64(copysign(0, -1))]! {
		assert f64_bits(f64(abs(value))) == 0
	}
}

fn test_abs_float_signed_zero() {
	for value in [f64(0), copysign(0, -1)]! {
		assert f64_bits(abs(value)) == 0
	}
	for value in [f32(0), f32_from_bits(0x80000000)]! {
		assert f32_bits(abs(value)) == 0
	}
	assert abs(-4) == 4
	assert abs(i64(-4)) == 4
	assert abs(u64(4)) == 4
	assert abs(f32(-4)) == 4
	assert abs(f64(-4)) == 4
	assert abs(inf(-1)) == inf(1)
	assert is_nan(abs(nan()))
}

fn test_expm1_signed_zero() {
	for value in [f64(0), copysign(0, -1)]! {
		assert f64_bits(expm1(value)) == f64_bits(value)
	}
	assert expm1(inf(-1)) == -1
	assert expm1(inf(1)) == inf(1)
	assert is_nan(expm1(nan()))
}

// Check the f32 variants against f64 references at representative inputs.
fn test_floorf_matches_floor() {
	for x in [f32(0.0), 1.5, -1.5, 3.0, -3.0, 0.25, 100.75, -100.75, 1e10, -1e10]! {
		assert floorf(x) == f32(floor(f64(x)))
	}
	assert floorf(1.5) == f32(1.0)
	assert floorf(-1.5) == f32(-2.0)
	assert floorf(3.0) == f32(3.0)
}

fn test_sqrtf_matches_sqrt() {
	assert sqrtf(4.0) == f32(2.0)
	assert sqrtf(2.0) == f32(sqrt(2.0))
	assert sqrtf(0.0) == f32(0.0)
	for x in [f32(1.0), 9.0, 0.25, 100.0, 12345.0]! {
		assert sqrtf(x) == f32(sqrt(f64(x)))
	}
}

fn test_powf_matches_pow() {
	assert powf(2.0, 10.0) == f32(1024.0)
	assert powf(2.0, 0.5) == f32(sqrt(2.0))
	assert powf(2.0, -1.0) == f32(0.5)
	for a in [f32(2.0), 3.5, 10.0, 0.5]! {
		for b in [f32(0.0), 1.0, 2.0, 3.0, -2.0, 0.5]! {
			assert powf(a, b) == f32(pow(f64(a), f64(b)))
		}
	}
}

// pow10 is a table lookup, so it must be exact for the whole documented range and
// saturate outside it.
fn test_pow10_is_exact_over_the_documented_range() {
	assert pow10(0) == 1.0
	assert pow10(1) == 10.0
	assert pow10(2) == 100.0
	assert pow10(3) == 1000.0
	assert pow10(10) == 1e10
	assert pow10(22) == 1e22
	// The tables split the exponent into a high 32-power part and a low 32-entry part.
	assert pow10(31) == 1e31
	assert pow10(32) == 1e32
	for n in [33, 63, 64, 65, 100, 200, 300, 308]! {
		// The two table factors are multiplied, which is a rounding step on its own, so
		// above 32 the result can be one ulp away from pow(10.0, n).
		assert tolerance(pow10(n), pow(10.0, f64(n)), 1e-15)
	}
	for n in [-1, -20, -32, -33, -100, -300, -323]! {
		// The negative table divides rather than multiplies, which can also be a ulp off.
		assert tolerance(pow10(n), pow(10.0, f64(n)), 1e-15)
	}
	// Outside the documented range the special cases apply.
	assert pow10(309) == inf(1)
	assert pow10(1000) == inf(1)
	assert pow10(-324) == 0.0
	assert pow10(-1000) == 0.0
}

fn f32_within_one_ulp(actual f32, expected f32) bool {
	return actual >= nextafter32(expected, f32(inf(-1)))
		&& actual <= nextafter32(expected, f32(inf(1)))
}

// The C overrides use independent f32 libm routines. Their results can differ from
// the cast f64 reference by one representable f32 step, as with OpenBSD's sinf(1).
fn test_sinf_cosf_and_tanf_match_their_f64_versions() {
	for x in [f32(0.0), 0.5, 1.0, 2.0, 3.0, 100.0, 0.25, -1.0]! {
		assert f32_within_one_ulp(sinf(x), f32(sin(f64(x))))
		assert f32_within_one_ulp(cosf(x), f32(cos(f64(x))))
		assert f32_within_one_ulp(tanf(x), f32(tan(f64(x))))
	}
	assert f32_within_one_ulp(sinf(1.0), f32(0.8414709848078965))
	assert f32_within_one_ulp(cosf(1.0), f32(0.5403023058681398))
	assert f32_within_one_ulp(tanf(1.0), f32(1.557407724654902))
	assert sinf(0.0) == f32(0.0)
	assert cosf(0.0) == f32(1.0)
	assert tanf(0.0) == f32(0.0)
}

// The lolremez approximations are documented as approximations, so the check is a loose
// absolute tolerance rather than an exact match.
fn test_aprox_sin_and_cos_track_sin_and_cos_near_zero() {
	for a in [f64(0.0), 0.25, 0.5, 0.75, 1.0, 1.25, 1.5707963267948966]! {
		assert abs(aprox_sin(a) - sin(a)) < 1e-3
		// cos near pi/2 is near zero, so the absolute difference is the meaningful check.
		assert abs(aprox_cos(a) - cos(a)) < 1e-3
	}
	// Known measured values.
	assert tolerance(aprox_sin(0.5), 0.4790747547514415, 1e-12)
	assert tolerance(aprox_sin(1.0), 0.8418268033911863, 1e-12)
	assert tolerance(aprox_cos(0.5), 0.8775494664027866, 1e-12)
	assert tolerance(aprox_cos(1.0), 0.5403148100758485, 1e-12)
	// Both polynomials are close to the identity and the constant at zero...
	assert abs(aprox_sin(0.0)) < 1e-3
	assert abs(aprox_cos(0.0) - 1.0) < 1e-3
}

// NOTE: these lolremez polynomials are only fitted over a small positive interval.
// aprox_sin(-1.0) returns -0.9256... while sin(-1.0) is -0.8415, a 10% error, and
// aprox_cos(-1.0) returns 0.4962 against cos(-1.0) = 0.5403. That is the fitted
// function's behaviour outside its range, not a bug; it is recorded here so the
// limitation is visible.
fn test_aprox_sin_and_cos_are_only_fitted_away_from_zero() {
	assert abs(aprox_sin(3.0) - sin(3.0)) < 1e-3
	assert abs(aprox_cos(3.0) - cos(3.0)) < 1e-3
	// Out of the fitted interval the error is visible but still bounded.
	assert abs(aprox_sin(-1.0) - sin(-1.0)) < 0.1
	assert abs(aprox_cos(-1.0) - cos(-1.0)) < 0.1
}

// degrees converts radians to degrees, and is exactly the inverse of radians.
fn test_degrees_converts_radians() {
	assert degrees(0.0) == 0.0
	assert degrees(pi) == 180.0
	assert degrees(pi / 2.0) == 90.0
	assert degrees(pi / 4.0) == 45.0
	assert degrees(-pi) == -180.0
	for a in [f64(0.5), 1.0, 3.0, -2.0, 100.0]! {
		assert degrees(a) == a * 180.0 / pi
		// The two constants 180/pi and pi/180 are not exact reciprocals, so the round
		// trip is close rather than exact.
		assert close(radians(degrees(a)), a)
		assert close(degrees(radians(a)), a)
	}
}

fn test_dim() {
	assert dim(5, 3) == 2
	assert dim(3, 5) == 0
	assert dim(5, 5) == 0
	assert is_nan(dim(nan(), 1))
}

fn test_dim_negative_and_fractional_values() {
	assert dim(-3, -5) == 2
	assert dim(-5, -3) == 0
	assert dim(1.5, -2.25) == 3.75
	assert dim(-2.25, 1.5) == 0
}

fn test_dim_nan_in_either_operand() {
	for value in [f64(0), 1.0, -1.0, inf(1), inf(-1), nan()]! {
		assert is_nan(dim(nan(), value))
		assert is_nan(dim(value, nan()))
	}
}

fn test_dim_infinities() {
	assert is_nan(dim(inf(1), inf(1)))
	assert is_nan(dim(inf(-1), inf(-1)))
	assert is_inf(dim(inf(1), inf(-1)), 1)
	assert dim(inf(-1), inf(1)) == 0
	assert is_inf(dim(inf(1), 1), 1)
	assert is_inf(dim(1, inf(-1)), 1)
	assert dim(inf(-1), 1) == 0
	assert dim(1, inf(1)) == 0
}

fn test_dim_zero_is_positive() {
	negative_zero := copysign(0.0, -1.0)
	for x in [f64(0), negative_zero]! {
		for y in [f64(0), negative_zero]! {
			result := dim(x, y)
			assert result == 0
			assert !signbit(result)
		}
	}
	assert !signbit(dim(-1, 1))
	assert !signbit(dim(-1, -1))
}

fn test_dim_extreme_finite_values() {
	assert is_inf(dim(max_f64, -max_f64), 1)
	assert dim(-max_f64, max_f64) == 0
	assert dim(smallest_non_zero_f64, 0) == smallest_non_zero_f64
	assert dim(0, -smallest_non_zero_f64) == smallest_non_zero_f64
}

struct FmaBitsCase {
	x    u64
	y    u64
	z    u64
	want u64
}

// Exact binary64 vectors cover cancellation, overflow, subnormals and signed zero.
fn test_software_fma_exact_rounding_vectors() {
	cases := [
		FmaBitsCase{0x3ff0000002000000, 0x3feffffffc000000, 0xbff0000000000000, 0xbc90000000000000},
		FmaBitsCase{0x7fefffffffffffff, 0x4000000000000000, 0xffefffffffffffff, 0x7fefffffffffffff},
		FmaBitsCase{0x0000000000000001, 0x3fe0000000000000, 0x0000000000000001, 0x0000000000000002},
		FmaBitsCase{0x8000000000000001, 0x3fe0000000000000, 0x0000000000000000, 0x8000000000000000},
		FmaBitsCase{0x0000000000000001, 0x3fe0000000000000, 0x8000000000000001, 0x8000000000000000},
		FmaBitsCase{0x0000000000000001, 0x4012000000000000, 0x8000000000000004, 0x0000000000000000},
		FmaBitsCase{0x0000000000000001, 0x401c000000000000, 0x8000000000000007, 0x0000000000000000},
		FmaBitsCase{0x0000000000000001, 0x3fe0000000000001, 0x8000000000000001, 0x8000000000000000},
		FmaBitsCase{0x0010000000000000, 0x3ff0000000000000, 0x0000000000000001, 0x0010000000000001},
		FmaBitsCase{0x3ff0000000000001, 0x3ff0000000000001, 0xbff0000000000000, 0x3cc0000000000000},
		FmaBitsCase{0xc000000000800001, 0x00000020000fffff, 0x80000010000003ff, 0x80000050002005fd},
		FmaBitsCase{0x8000000100400000, 0xffe5f5ab6b91271c, 0xbfd07fffffffe000, 0xbfd07ff5026b74ca},
		FmaBitsCase{0x002ed9300341fb2f, 0x3fe351d4d84c81e4, 0x801ffff7fffffff7, 0x00053fb6e5b28dc1},
		FmaBitsCase{0x001c0915326698ca, 0xbfef83ffffffffff, 0x001bfffffeffffff, 0x0000638dfebcb4c6},
		FmaBitsCase{0x3fc6c1e02a707b7a, 0xc0400000800fffff, 0xbcafffffdf7fffff, 0xc016c1e0e0963ead},
		FmaBitsCase{0x0000000000000000, 0x4000000000000000, 0x8000000000000000, 0x0000000000000000},
		FmaBitsCase{0x8000000000000000, 0x4000000000000000, 0x8000000000000000, 0x8000000000000000},
		FmaBitsCase{0x8000000000000000, 0x4000000000000000, 0x0000000000000000, 0x0000000000000000},
		FmaBitsCase{0x3ff0000000000000, 0x3ff0000000000000, 0xbff0000000000000, 0x0000000000000000},
		FmaBitsCase{0x7fefffffffffffff, 0x7fefffffffffffff, 0xfff0000000000000, 0xfff0000000000000},
		FmaBitsCase{0x7ff0000000000000, 0x4000000000000000, 0x7ff0000000000000, 0x7ff0000000000000},
		FmaBitsCase{0xfff0000000000000, 0x4000000000000000, 0xfff0000000000000, 0xfff0000000000000},
	]!
	for entry in cases {
		got := fma_software(f64_from_bits(entry.x), f64_from_bits(entry.y), f64_from_bits(entry.z))
		assert f64_bits(got) == entry.want, '${entry}: got ${f64_bits(got).hex()}'
	}
}

fn test_software_fma_nonfinite_inputs() {
	assert is_nan(fma_software(0.0, inf(1), 1.0))
	assert is_nan(fma_software(inf(1), 2.0, inf(-1)))
	assert is_nan(fma_software(nan(), 2.0, 1.0))
	assert is_nan(fma_software(1.0, nan(), 1.0))
	assert is_nan(fma_software(1.0, 2.0, nan()))
}

// fmod takes the sign of x, not of y, and the result satisfies x == n*y + fmod(x, y)
// for some integer n.
fn test_fmod_follows_the_sign_of_the_dividend() {
	assert fmod(5.0, 3.0) == 2.0
	assert fmod(-5.0, 3.0) == -2.0
	assert fmod(5.0, -3.0) == 2.0
	assert fmod(-5.0, -3.0) == -2.0
	assert fmod(7.5, 2.5) == 0.0
	assert fmod(-7.5, 2.5) == -0.0
	assert fmod(7.5, -2.5) == 0.0
	assert fmod(-7.5, -2.5) == -0.0
}

fn test_fmod_result_is_smaller_in_magnitude_than_the_divisor() {
	for x in [f64(5.0), -5.0, 7.5, -7.5, 100.25, -100.25, 0.5, -0.5, 1e10]! {
		for y in [f64(1.0), 2.0, 3.5, -2.5, 10.0]! {
			r := fmod(x, y)
			assert abs(r) < abs(y)
			// sign(fmod) is the sign of x only when x is not a multiple of y.
			if r != 0.0 {
				assert signbit(r) == signbit(x)
			}
		}
	}
}

fn test_fmod_zero_dividend_gives_zero() {
	assert fmod(0.0, 3.0) == 0.0
	assert fmod(-0.0, 3.0) == 0.0
	assert fmod(0.0, -3.0) == 0.0
}

fn test_fmod_special_cases() {
	// A zero divisor is a NaN, as is a NaN or infinite dividend.
	assert is_nan(fmod(5.0, 0.0))
	assert is_nan(fmod(inf(1), 1.0))
	assert is_nan(fmod(inf(-1), 1.0))
	assert is_nan(fmod(nan(), 1.0))
	// An infinite divisor leaves a finite dividend untouched.
	assert fmod(1.0, inf(1)) == 1.0
	assert fmod(-1.0, inf(-1)) == -1.0
}

// V's integer % and fmod share the same rounding rule (truncate towards zero, remainder
// takes the dividend's sign), which angle_diff then relies on.
fn test_fmod_matches_the_integer_modulo_operator() {
	assert -5 % 3 == -2
	assert 5 % -3 == 2
	assert -5 % -3 == -2
	assert fmod(-5.0, 3.0) == f64(-5 % 3)
	assert fmod(5.0, -3.0) == f64(5 % -3)
	assert fmod(-5.0, -3.0) == f64(-5 % -3)
	// The same split on a fraction: -5.5 / 2 truncates towards -2, so the remainder
	// is -5.5 - (-2 * 2) = -1.5.
	assert fmod(-5.5, 2.0) == -1.5
	assert fmod(5.5, 2.0) == 1.5
	assert fmod(5.5, -2.0) == 1.5
}

// modf splits f into an integer part and a fractional part that sum back to f, with the
// integer part truncated towards zero.
fn test_modf_splits_finite_values() {
	i, f := modf(1.5)
	assert i == 1.0
	assert f == 0.5
	zi, zf := modf(0.5)
	assert zi == 0.0
	assert zf == 0.5
	wi, wf := modf(3.0)
	assert wi == 3.0
	assert wf == 0.0
	qi, qf := modf(2.75)
	assert qi == 2.0
	assert qf == 0.75
	bi, bf := modf(123.456)
	assert bi == 123.0
	assert bf == 0.45600000000000307
	// A whole number has a zero fraction whatever its magnitude.
	hi, hf := modf(1024.0)
	assert hi == 1024.0
	assert hf == 0.0
	li, lf := modf(1.0e17)
	assert li == 1.0e17
	assert lf == 0.0
}

// Both returned parts carry the sign of the input, so the integer part of -1.5 is -1.0
// (not -2.0) and the fraction of -0.75 is -0.75.
fn test_modf_parts_share_the_sign_of_the_input() {
	i, f := modf(-1.5)
	assert i == -1.0
	assert f == -0.5
	assert i + f == -1.5
	ni, nf := modf(-3.75)
	assert ni == -3.0
	assert nf == -0.75
	assert ni + nf == -3.75
	// The integer part of a negative fraction is negative zero, not positive zero.
	zi, _ := modf(-0.75)
	assert zi == 0.0
	assert signbit(zi)
	pi, _ := modf(0.75)
	assert !signbit(pi)
}

fn test_modf_integer_plus_fraction_reconstructs_the_input() {
	for x in [f64(0.0), 1.0, -1.0, 0.5, -0.5, 1.5, -1.5, 123.456, -123.456, 1e10, -1e10, 0.1, -0.1,
		3.141592653589793]! {
		i, f := modf(x)
		assert i == trunc(x)
		assert i + f == x
		assert abs(f) < 1.0
	}
}

fn test_modf_special_cases() {
	// modf(±inf) = ±inf, nan
	i, f := modf(inf(1))
	assert i == inf(1)
	assert is_nan(f)
	ni, nf := modf(inf(-1))
	assert ni == inf(-1)
	assert is_nan(nf)
	// modf(nan) = nan, nan
	n_i, n_f := modf(nan())
	assert is_nan(n_i)
	assert is_nan(n_f)
	// modf(±0) = ±0, ±0
	zi, zf := modf(0.0)
	assert zi == 0.0
	assert zf == 0.0
	assert !signbit(zi)
	assert !signbit(zf)
	mzi, mzf := modf(-0.0)
	assert mzi == 0.0
	assert mzf == 0.0
	assert signbit(mzi)
	assert signbit(mzf)
	// Any other negative value, however small, does give a negative integer part.
	tiny_i, tiny_f := modf(-1e-20)
	assert tiny_i == 0.0
	assert signbit(tiny_i)
	assert tiny_f == -1e-20
	assert signbit(tiny_f)
}

// Every value at or above 2**52 is already an integer, so the fraction must be zero and
// the returned integer part must be the input itself.
fn test_modf_large_values_are_already_integers() {
	maxpowtwo := 4.503599627370496e+15 // 2**52
	ti, tf := modf(maxpowtwo)
	assert ti == maxpowtwo
	assert tf == 0.0
	nti, ntf := modf(-maxpowtwo)
	assert nti == -maxpowtwo
	assert ntf == 0.0
	pi, pf := modf(maxpowtwo - 1.0)
	assert pi == maxpowtwo - 1.0
	assert pf == 0.0
	// Above the threshold the input is passed through untouched.
	for x in [f64(1.0e16), 1.0e17, 1.0e100, max_f64, -1.0e17]! {
		i, f := modf(x)
		assert i == x
		assert f == 0.0
		assert signbit(f) == signbit(x)
	}
}

// modf_maxpowtwo is the constant the implementation shifts the fraction off with; the
// split must stop producing a fraction at exactly that magnitude.
fn test_modf_boundary_at_maxpowtwo() {
	just_below := 4.503599627370495e+15
	i, f := modf(just_below)
	assert i == trunc(just_below)
	assert i + f == just_below
	assert abs(f) < 1.0
	at := 4.503599627370496e+15
	bi, bf := modf(at)
	assert bi == at
	assert bf == 0.0
}

fn test_modf_preserves_zero_signs() {
	for value in [0.0, -0.0, 2.0, -2.0]! {
		integer, fraction := modf(value)
		assert integer == value
		assert fraction == 0.0
		assert signbit(integer) == signbit(value)
		assert signbit(fraction) == signbit(value)
	}
	for value in [0.25, -0.25]! {
		integer, fraction := modf(value)
		assert integer == 0.0
		assert fraction == value
		assert signbit(integer) == signbit(value)
	}
}

fn test_log_gamma_negative_infinity() {
	assert is_inf(log_gamma(inf(-1)), 1)
	value, sign := log_gamma_sign(inf(-1))
	assert is_inf(value, 1)
	assert sign == 1
}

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
