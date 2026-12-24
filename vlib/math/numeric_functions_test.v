module math

import strconv

fn pow_oracle_bits(text string) u64 {
	return strconv.parse_uint(text, 16, 64) or { panic(err) }
}

fn pow_oracle_close(actual f64, expected f64) bool {
	if is_nan(expected) {
		return is_nan(actual)
	}
	if is_inf(expected, 0) || expected == 0 {
		return f64_bits(actual) == f64_bits(expected)
	}
	if is_nan(actual) || is_inf(actual, 0) || signbit(actual) != signbit(expected) {
		return false
	}
	a := f64_bits(actual) & 0x7fffffffffffffff
	b := f64_bits(expected) & 0x7fffffffffffffff
	return if a > b { a - b <= 4 } else { b - a <= 4 }
}

fn test_pow_independent_mpfr_oracles() {
	fixture := $embed_file('testdata/pow_bits.tsv').to_string()
	mut count := 0
	for row in fixture.split_into_lines() {
		if row.len == 0 || row[0] == `#` {
			continue
		}
		fields := row.split('\t')
		assert fields.len == 3
		x := f64_from_bits(pow_oracle_bits(fields[0]))
		y := f64_from_bits(pow_oracle_bits(fields[1]))
		expected := f64_from_bits(pow_oracle_bits(fields[2]))
		// Exercise the portable kernel even when this package's public pow
		// is overridden by the C source family in a hosted test build.
		actual := pow_software(x, y)
		assert pow_oracle_close(actual, expected), 'row ${count}, pow(${x}, ${y}): ${actual} != ${expected}'
		count++
	}
	assert count == 854
}

fn test_pow_integer_parity_stays_in_the_binary64_integer_range() {
	assert is_odd_int(9007199254740991.0)
	assert is_odd_int(-9007199254740991.0)
	for value in [9007199254740992.0, -9007199254740992.0, max_f64, -max_f64, inf(1), inf(-1),
		nan()]! {
		assert !is_odd_int(value)
	}
}

struct FractionalPowCase {
	x    f64
	y    f64
	want f64
}

fn test_pow_fractional_binary_powers() {
	// Avoid the +/-0.5 shortcuts and exercise both signs of the frexp exponent.
	cases := [
		FractionalPowCase{16.0, 1.25, 32.0},
		FractionalPowCase{16.0, -1.25, 0.03125},
		FractionalPowCase{16.0, 1.75, 128.0},
		FractionalPowCase{16.0, -1.75, 0.0078125},
		FractionalPowCase{0.0625, 1.25, 0.03125},
		FractionalPowCase{0.0625, -1.25, 32.0},
		FractionalPowCase{0.0625, 1.75, 0.0078125},
		FractionalPowCase{0.0625, -1.75, 128.0},
		FractionalPowCase{16.0, 4.25, 131072.0},
		FractionalPowCase{16.0, -4.25, 0.00000762939453125},
		FractionalPowCase{0.0625, 4.25, 0.00000762939453125},
		FractionalPowCase{0.0625, -4.25, 131072.0},
	]!
	for tc in cases {
		got := pow(tc.x, tc.y)
		assert close(got, tc.want), 'pow(${tc.x}, ${tc.y}): got ${got}, want ${tc.want}'
	}
}

fn test_pow_fractional_overflow_and_underflow() {
	// Exercise both exponent bounds, including reciprocals of the final result.
	assert is_inf(pow(16.0, 4096.25), 1)
	assert pow(16.0, -4096.25) == 0.0
	assert pow(0.0625, 4096.25) == 0.0
	assert is_inf(pow(0.0625, -4096.25), 1)
}

fn test_sqrt_rounding_and_finite_extremes() {
	cases := [
		[u64(0x0000000000000001), 0x1e60000000000000]!,
		[u64(0x0000000000000002), 0x1e66a09e667f3bcd]!,
		[u64(0x000fffffffffffff), 0x1fffffffffffffff]!,
		[u64(0x0010000000000000), 0x2000000000000000]!,
		[u64(0x3fefffffffffffff), 0x3fefffffffffffff]!,
		[u64(0x3ff0000000000000), 0x3ff0000000000000]!,
		[u64(0x3ff0000000000001), 0x3ff0000000000000]!,
		[u64(0x4000000000000000), 0x3ff6a09e667f3bcd]!,
		[u64(0x4004000000000000), 0x3ff94c583ada5b53]!,
		[u64(0x4008000000000000), 0x3ffbb67ae8584caa]!,
		[u64(0x401921fb54442d18), 0x40040d931ff62705]!,
		[u64(0x7fefffffffffffff), 0x5fefffffffffffff]!,
	]!
	for pair in cases {
		assert f64_bits(sqrt(f64_from_bits(pair[0]))) == pair[1]
	}
}

const sqrt_special_bits = [u64(0), sign_mask, uvinf]!

fn test_sqrt_preserves_special_values() {
	for value in sqrt_special_bits {
		assert f64_bits(sqrt(f64_from_bits(value))) == value
	}
	assert is_nan(sqrt(-1.0))
	assert is_nan(sqrt(inf(-1)))
	assert is_nan(sqrt(nan()))
}

const inverse_sqrt_inputs = [f64(1.0), 2.0, 4.0, 0.25, 100.0, 0.5, 3.0, 1024.0, 1e10, 1e-10]!

// q_rsqrt is the Quake fast inverse square root, an approximation with a bounded
// relative error, so the check is |q_rsqrt(x) - 1/sqrt(x)| / (1/sqrt(x)) being small.
fn test_q_rsqrt_approximates_the_inverse_square_root() {
	for x in inverse_sqrt_inputs {
		got := q_rsqrt(x)
		want := 1.0 / sqrt(x)
		relative_error := abs(got - want) / want
		assert relative_error < 1e-4
	}
	// Measured at roughly 4.3e-06 for these inputs; the assertion above is the contract.
	assert tolerance(q_rsqrt(4.0), 0.5, 1e-5)
	assert tolerance(q_rsqrt(0.25), 2.0, 1e-4)
	assert tolerance(q_rsqrt(1.0), 1.0, 1e-4)
}

// Newton refinement keeps the result on the same side of the true value and does not
// diverge, so the approximation must be a small underestimate, never an overestimate.
fn test_q_rsqrt_stays_close_over_a_wide_range() {
	mut x := 1.0
	for _ in 0 .. 200 {
		got := q_rsqrt(x)
		want := 1.0 / sqrt(x)
		assert got <= want
		assert want - got < want * 1e-4
		x *= 1.05
		if x > 1e12 {
			x = 1.0
		}
	}
	assert tolerance(q_rsqrt(1e100), 1.0e-50, 1e-6)
	assert tolerance(q_rsqrt(1e-100), 1.0e50, 1e-4)
}

// 1/sqrt(x) is strictly decreasing, so the approximation must be too.
fn test_q_rsqrt_is_monotonically_decreasing() {
	mut x := 1.0
	mut prev := q_rsqrt(x)
	for _ in 0 .. 200 {
		x *= 1.05
		got := q_rsqrt(x)
		assert got < prev
		prev = got
	}
}

// The function reads the bits of its argument, so zero does not produce a NaN and the
// result is a large finite number rather than a division by zero.
// NOTE: q_rsqrt(0.0) returns 2.1606767556858245e+154, not inf or nan. That is what the
// bit trick produces for a zero input; it is current behaviour, not a documented case.
fn test_q_rsqrt_zero_is_not_a_documented_case() {
	got := q_rsqrt(0.0)
	assert !is_nan(got)
	assert is_finite(got)
	assert got > 0.0
}

fn test_factorial() {
	assert factorial(12) == 479001600
	assert factorial(5) == 120
	assert factorial(0) == 1
}

fn test_log_factorial() {
	assert log_factorial(12) == log(479001600)
	assert log_factorial(5) == log(120)
	assert log_factorial(0) == log(1)
}

fn test_factoriali() {
	assert factoriali(20) == 2432902008176640000
	assert factoriali(1) == 1
	assert factoriali(2) == 2
	assert factoriali(0) == 1
	assert factoriali(-2) == 1
	assert factoriali(1000) == -1
}

fn test_factorial_overflow() {
	for n in [171.0, 171.5, 172.0, 1e10, 1e300, max_f64, inf(1)]! {
		assert is_inf(factorial(n), 1), 'factorial(${n}) should overflow to +inf'
	}
}

fn test_factorial_overflow_boundary() {
	assert factorial(170) == factorials_table[170]
	assert !is_inf(factorial(170), 0)
	assert factorial(170.5) == gamma(171.5)
	assert !is_inf(factorial(170.5), 0)
	assert is_inf(factorial(170.75), 1)
}

fn test_factorial_gamma_extension() {
	assert factorial(-0.5) == gamma(0.5)
	assert is_inf(factorial(-1), 1)
	assert is_nan(factorial(-2))
	assert is_nan(factorial(-1e300))
	assert is_nan(factorial(-max_f64))
	assert is_nan(factorial(inf(-1)))
	assert is_nan(factorial(nan()))
}

const log_gamma_sign_inputs = [f64(0.5), 1.0, 2.0, 5.0, 10.0, 0.25, 3.5, 100.0, 1e-5, 1e-30, -0.5,
	-1.5, -2.5, -3.5, -100.5]!

// log_gamma is the wrapper around log_gamma_sign that drops the sign, so the first
// return value must be returned unchanged for every input.
fn test_log_gamma_drops_the_sign_of_log_gamma_sign() {
	for x in log_gamma_sign_inputs {
		lg, _ := log_gamma_sign(x)
		assert log_gamma(x) == lg
	}
}

const positive_log_gamma_inputs = [f64(0.5), 1.0, 2.0, 5.0, 0.25, 3.5, 1e-5, 1e-30]!

// For positive arguments where Gamma(x) > 0, log(Gamma(x)) is exactly the log-gamma.
fn test_log_gamma_equals_log_of_gamma() {
	for x in positive_log_gamma_inputs {
		assert tolerance(log_gamma(x), log(gamma(x)), 1e-15)
	}
	assert log_gamma(1.0) == 0.0
	assert log_gamma(2.0) == 0.0
	// gamma(5) = 4! = 120 and gamma(10) = 9! = 362880.
	assert tolerance(log_gamma(5.0), log(24.0), 1e-15)
	assert tolerance(log_gamma(10.0), log(362880.0), 1e-15)
	assert tolerance(log_gamma(0.5), log(sqrt(pi)), 1e-15)
}

const gamma_recovery_inputs = [f64(0.5), 1.5, 2.5, 5.0, 10.0, 100.0]!

// exp(log_gamma(x)) recovers |Gamma(x)|, and the sign is what log_gamma_sign carries.
fn test_exp_of_log_gamma_is_the_absolute_gamma() {
	for x in gamma_recovery_inputs {
		_, sgn := log_gamma_sign(x)
		recovered := exp(log_gamma(x))
		assert tolerance(recovered, abs(gamma(x)), 1e-13)
		// Gamma(x) > 0 for all of these, so the sign must be +1.
		assert sgn == 1
	}
	// Gamma(-0.5) is negative, so the sign carries the information exp() cannot.
	lg, sgn := log_gamma_sign(-0.5)
	assert sgn == -1
	assert tolerance(exp(lg), abs(gamma(-0.5)), 1e-13)
	assert log_gamma(-0.5) == lg
}

// The negative arguments are where the two functions differ most from log(gamma(x)),
// because gamma itself is negative there.
fn test_log_gamma_on_negative_arguments() {
	assert log_gamma(-2.5) == -0.05624371649767412
	assert log_gamma(-1.5) == 0.8600470153764809
	assert log_gamma(-20.5) == -42.70719597482576
	assert log_gamma(-50.5) == -149.29649894115255
	assert log_gamma(-100.5) == -364.90096830942736
}

fn test_log_gamma_special_cases() {
	// log_gamma(+inf) = +inf
	assert log_gamma(inf(1)) == inf(1)
	// log_gamma(0) = +inf
	assert log_gamma(0.0) == inf(1)
	// log_gamma(-integer) = +inf
	assert log_gamma(-1.0) == inf(1)
	assert log_gamma(-2.0) == inf(1)
	assert log_gamma(-10.0) == inf(1)
	// log_gamma(nan) = nan
	assert is_nan(log_gamma(nan()))
}

// NOTE: the doc comment above log_gamma claims log_gamma(-inf) = -inf, but both the
// wrapper and log_gamma_sign return +inf for -inf: log_gamma_sign hits the
// "x >= exp2(52), must be -integer" branch for negative infinities. The documented
// value and the implementation disagree; the implementation's value is asserted here.
fn test_log_gamma_negative_infinity_contradicts_its_doc_comment() {
	assert log_gamma(inf(-1)) == inf(1)
	assert is_inf(log_gamma(inf(-1)), 1)
	lg, sgn := log_gamma_sign(inf(-1))
	assert lg == inf(1)
	assert sgn == 1
}

fn test_gcd_basic() {
	assert gcd(54, 24) == 6
	assert gcd(24, 54) == 6
	assert gcd(0, 5) == 5
	assert gcd(5, 0) == 5
	assert gcd(0, 0) == 0
	assert gcd(13, 13) == 13
	assert gcd(17, 19) == 1
}

fn test_gcd_signs() {
	assert gcd(-54, 24) == 6
	assert gcd(54, -24) == 6
	assert gcd(-54, -24) == 6
	assert gcd_many([12, 18, 24]) == 6
	assert gcd_many([]int{}) == 0
}

fn test_gcd_min_edge() {
	// |min| is unrepresentable: saturates to max.
	assert gcd(min_i8, i8(0)) == 127
	assert gcd(min_i8, min_i8) == 127
	assert gcd(u8(200), u8(150)) == 50
}

fn test_lcm_basic() {
	assert lcm(21, 6) == 42
	assert lcm(0, 5) == 0
	assert lcm(5, 0) == 0
	assert lcm(-4, 6) == 12
	assert lcm(-4, -6) == 12
	assert lcm_many([2, 3, 4]) == 12
	assert lcm_many([]int{}) == 1
}

fn test_lcm_saturates() {
	assert lcm(u8(200), u8(150)) == 255
	assert lcm(i32(2000000000), i32(3)) == 2147483647
	assert lcm(max_u64, u64(2)) == max_u64
}

fn test_gcd_many_preserves_unsaturated_magnitude() {
	assert gcd_many([min_i8, i8(0), i8(2)]) == 2
	assert gcd_many([min_i8, i8(2), i8(0)]) == 2
	assert gcd_many([i8(0), min_i8, i8(2)]) == 2
	assert gcd_many([min_i64, i64(0), i64(16)]) == 16
	assert gcd_many([min_i8]) == max_i8
	assert lcm(min_i8, min_i8) == max_i8
}

fn test_is_finite_rejects_infinities_and_nan() {
	assert is_finite(0.0)
	assert is_finite(-0.0)
	assert is_finite(1.5)
	assert is_finite(-1.5)
	assert is_finite(max_f64)
	assert is_finite(-max_f64)
	assert !is_finite(inf(1))
	assert !is_finite(inf(-1))
	assert !is_finite(nan())
	// -nan() is a NaN with the sign bit set, a different bit pattern with the same "not finite" answer.
	assert !is_finite(-nan())
}

fn test_is_finite_accepts_smallest_and_largest_magnitudes() {
	// The smallest positive subnormal, f64_from_bits(1), is finite but far below min_normal.
	smallest_subnormal := f64_from_bits(u64(1))
	assert is_finite(smallest_subnormal)
	assert !is_inf(smallest_subnormal, 0)
	// 1.0 - 2**-53 is the largest double strictly below 1.0; still finite.
	assert is_finite(1.0 - pow(2.0, -53.0))
	// Every finite value satisfies x - x == 0, an identity that fails for both infinities and nan.
	for x in [f64(0.0), -0.0, 1.0, -1.0, 1e-300, 1e300, max_f64, -max_f64, smallest_subnormal]! {
		assert is_finite(x)
		assert x - x == 0.0
	}
}

fn test_is_finite_is_the_negation_of_nan_or_inf() {
	for x in [f64(0.0), 1.0, -1.0, max_f64, inf(1), inf(-1), nan(), f64_from_bits(u64(1))]! {
		assert is_finite(x) == (!is_nan(x) && !is_inf(x, 0))
	}
}

const normalization_min_normal = 2.2250738585072014e-308 // 2**-1022
const normalization_inputs = [f64(1.0), -1.0, 0.5, -12.75, normalization_min_normal,
	-normalization_min_normal, max_f64]!

// math.normalize is the copy of math/bits.normalize that lives in the top-level math
// module; bits.normalize is covered by vlib/math/bits/bits_test.v, this one is not.
fn test_normalize_keeps_the_value_and_reports_an_exponent() {
	for x in normalization_inputs {
		y, exp := normalize(x)
		assert y == x
		assert exp == 0
	}
}

fn test_normalize_scales_subnormals_up_by_2_pow_52() {
	smallest_normal := 2.2250738585072014e-308 // 2**-1022
	scale := pow(2.0, 52.0)
	for x in [f64(1.0e-310), -1.0e-310, 5.0e-315, f64_from_bits(u64(1))]! {
		assert abs(x) < smallest_normal
		y, exp := normalize(x)
		assert exp == -52
		assert y == x * scale
		// y * 2**exp must reconstruct x exactly.
		assert y * pow(2.0, -52.0) == x
	}
}

// normalize documents that it "assumes x is finite and non-zero". Feeding it 0.0 hits
// that assumption, and it returns (0.0, -52) because |0| is below the smallest normal.
// NOTE: this is the observed behaviour of an inputs outside the documented domain, not
// a documented guarantee; it is asserted only to pin it down.
fn test_normalize_zero_is_outside_the_documented_domain() {
	y, exp := normalize(0.0)
	assert y == 0.0
	assert exp == -52
}

const finite_f32_bits = [u32(0), 0x80000000, 1, 0x7f7fffff, 0x7f800000, 0xff800000, 0x7fc00000,
	0x7f800001]!

// is_finite tests the exponent bits; it must agree with the NaN and infinity
// predicates for every class of value, including signed zeros, subnormals and
// NaN payloads, whether the input is f64 or a widened f32.
fn test_is_finite_agrees_with_nan_and_inf() {
	bit_patterns := [u64(0), 0x8000000000000000, 1, 0x800fffffffffffff, 0x0010000000000000,
		0x3ff0000000000000, 0xbff0000000000000, 0x7fefffffffffffff, 0xffefffffffffffff,
		0x7ff0000000000000, 0xfff0000000000000, 0x7ff0000000000001, 0xfff0000000000001,
		0x7ff8000000000000, 0xfff8000000000000, 0x7fffffffffffffff, 0xffffffffffffffff]!
	for bits_value in bit_patterns {
		f := f64_from_bits(bits_value)
		assert is_finite(f) == (!is_nan(f) && !is_inf(f, 0)), '${bits_value:016x}'
	}
	for bits_value in finite_f32_bits {
		f := f32_from_bits(bits_value)
		assert is_finite(f) == (!is_nan(f) && !is_inf(f, 0)), '${bits_value:08x}'
	}
	assert is_finite(max_f64) && is_finite(-max_f64) && is_finite(smallest_non_zero_f64)
	assert !is_finite(inf(1)) && !is_finite(inf(-1)) && !is_finite(nan())
}

fn test_erf() {
	assert is_nan(erf(nan()))
	assert tolerance(erf(-1.0), -0.8427007888650501, 1e-8)
	assert tolerance(erf(0.0), 0.0, 1e-11)
	assert tolerance(erf(1e-15),
		0.0000000000000011283791670955126615773132947717431253912942469337536, 1e-11)
	assert tolerance(erf(0.1), 0.11246291601917208, 1e-11)
	assert tolerance(erf(0.3), 0.32862677677789676, 1e-7)
	assert tolerance(erf(0.5), 0.5204998778130465376827466538919645287364515757579637, 1e-9)
	assert tolerance(erf(1.0), 0.8427007888650501, 1e-8)
	assert tolerance(erf(1.5), 0.966105146259005, 1e-9)
	assert tolerance(erf(6.0), 0.99999999999999997848026328750108688340664960081261537, 1e-12)
	assert tolerance(erf(5.0), 0.99999999999846254020557196514981165651461662110988195, 1e-12)
	assert tolerance(erf(4.0), 0.999999984582742, 1e-12)
	assert tolerance(erf(inf(1)), 1.0, 1e-12)
	assert tolerance(erf(inf(-1)), -1.0, 1e-12)
}

fn test_erfc() {
	assert tolerance(erfc(-1.0), 1.84270078886505, 1e-8)
	assert tolerance(erfc(0.0), 1.0, 1e-11)
	assert tolerance(erfc(0.1), 0.8875370839808279, 1e-11)
	assert tolerance(erfc(0.2), 0.7772974103342554, 1e-9)
}

const atan2_negative_denominators = [-2.0, -22.0, -max_f64]!
const atan2_positive_denominators = [2.0, 22.0, max_f64]!

fn test_atan2_underflowed_quotient_retains_quadrant() {
	tiny := f64_from_bits(1)
	for x in atan2_negative_denominators {
		assert atan2(tiny, x) == pi
		assert atan2(-tiny, x) == -pi
	}
	for x in atan2_positive_denominators {
		positive := atan2(tiny, x)
		assert positive == 0
		assert !signbit(positive)
		negative := atan2(-tiny, x)
		assert negative == 0
		assert signbit(negative)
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

// Inputs to test trig_reduce, from huge_test.go of the Go standard library.
const trig_huge_ = [ldexp(1.0, 28), ldexp(1.0, 29), ldexp(1.0, 30), ldexp(1.0, 35), ldexp(1.0, 120),
	ldexp(1.0, 240), ldexp(1.0, 480), ldexp(1234567891234567.0, 180), ldexp(1234567891234567.0, 300),
	max_f64]

// Results for trig_huge_[i], calculated there with https://github.com/robpike/ivy
// using 4096 bits of working precision.
const cos_huge_ = [f64(-0.16556897949057876), -0.94517382606089662, 0.78670712294118812,
	-0.76466301249635305, -0.92587902285483787, 0.93601042593353793, -0.28282777640193788,
	-0.14616431394103619, -0.79456058210671406, -0.99998768942655994]
const sin_huge_ = [f64(-0.98619821183697566), 0.32656766301856334, -0.61732641504604217,
	-0.64443035102329113, 0.37782010936075202, -0.35197227524865778, 0.95917070894368716,
	0.98926032637023618, -0.60718488235646949, 0.00496195478918406]
const tan_huge_ = [f64(5.95641897939639421), -0.34551069233430392, -0.78469661331920043,
	0.84276385870875983, -0.40806638884180424, -0.37603456702698076, -3.39135965054779932,
	-6.76813854009065030, 0.76417695016604922, -0.00496201587444489]

// The last f64 below 1 << 29, which still goes through the three part
// reduction, and powers of ten, among them the ones of
// https://github.com/vlang/v/issues/30022. 1e40, 1e60 and 1e300 are given by
// their bits, so that they do not depend on how a C compiler rounds such a
// literal. The results come from a 2600 bit fixed point calculation.
const trig_issue_ = [f64_from_bits(0x41bfffffffffffff), 1e10, 1e12, 1e13, 1e17, 1e22,
	f64_from_bits(0x483d6329f1c35ca5), f64_from_bits(0x4c63e9e4e4c2f344),
	f64_from_bits(0x7e37e43c8800759c)]
const sin_issue_ = [f64(3.2656771935531291030e-01), -4.8750602508751069153e-01,
	-6.1123870237688949819e-01, -2.8888529481752512226e-01, -4.6453010483537269615e-01,
	-8.5220084976718880177e-01, 6.4678458842683437610e-01, -5.6078663590264580335e-01,
	-8.1788191211590859705e-01]
const cos_issue_ = [f64(-9.4517380659594539230e-01), 8.7311962267685600118e-01,
	7.9144630185289027005e-01, 9.5736371690083993528e-01, -8.8555732829763068505e-01,
	5.2321478539513894550e-01, -7.6267273202437915903e-01, 8.2796035472297426233e-01,
	-5.7538611195754904669e-01]
const tan_issue_ = [f64(-3.4551075905441180354e-01), -5.5834963781124184656e-01,
	-7.7230596813187614161e-01, -3.0175082856983471200e-01, 5.2456243090255001593e-01,
	-1.6287782256068988785e+00, -8.4804997119807822235e-01, -6.7731097594676302599e-01,
	1.4214488238747244124e+00]

// Arguments next to a multiple of pi/2, where the sine or the cosine is tiny
// and takes all its digits from the low bits of the reduced argument:
// 6381956970095103 * 2^797, the f64 that is closest to such a multiple, and
// the f64 nearest to k * pi/2 for k = 341782638, 683565277, 1099511627777
// and 1099511627778 (the first two are just above 1 << 29 and 1 << 30).
// The results come from the same calculation.
const trig_near_ = [f64_from_bits(0x7506ac5b262ca1ff), f64_from_bits(0x41c00000002a94ed),
	f64_from_bits(0x41d00000008f1cda), f64_from_bits(0x427921fb5444463a),
	f64_from_bits(0x427921fb54445f5c)]
const sin_near_ = [f64(1.0), -2.7059608751609932032e-09, 9.9999999999999754398e-01,
	9.9999999802360518325e-01, 5.8416759539072478388e-05]
const cos_near_ = [f64(-4.6871659242546276111e-19), -9.9999999999999999634e-01,
	7.0085977798596777901e-08, 6.2871214634258504752e-05, -9.9999999829374110102e-01]
const tan_near_ = [f64(-2.1334853857537038437e+18), 2.7059608751609932131e-09,
	1.4268189321316980792e+07, 1.5905530119640880996e+04, -5.8416759638746594371e-05]

// check_sincos_tan_cot compares sincos, tan and cot of x and of -x with the expected values.
fn check_sincos_tan_cot(x f64, sin_x f64, cos_x f64, tan_x f64) {
	s, c := sincos(x)
	assert close(s, sin_x), 'sincos(${x}) = ${s}, ${c}, want ${sin_x}, ${cos_x}'
	assert close(c, cos_x), 'sincos(${x}) = ${s}, ${c}, want ${sin_x}, ${cos_x}'
	ns, nc := sincos(-x)
	assert close(ns, -sin_x), 'sincos(${-x}) = ${ns}, ${nc}, want ${-sin_x}, ${cos_x}'
	assert close(nc, cos_x), 'sincos(${-x}) = ${ns}, ${nc}, want ${-sin_x}, ${cos_x}'
	assert close(tan(x), tan_x), 'tan(${x}) = ${tan(x)}, want ${tan_x}'
	assert close(tan(-x), -tan_x), 'tan(${-x}) = ${tan(-x)}, want ${-tan_x}'
	assert close(cot(x), 1.0 / tan_x), 'cot(${x}) = ${cot(x)}, want ${1.0 / tan_x}'
	assert close(cot(-x), -1.0 / tan_x), 'cot(${-x}) = ${cot(-x)}, want ${-1.0 / tan_x}'
}

// Check that trig values of huge angles return accurate results.
// This confirms that argument reduction works for very large values
// up to max_f64.
fn test_huge_sincos_tan_cot() {
	for i := 0; i < trig_huge_.len; i++ {
		check_sincos_tan_cot(trig_huge_[i], sin_huge_[i], cos_huge_[i], tan_huge_[i])
	}
}

fn test_issue_30022_sincos_tan_cot() {
	for i := 0; i < trig_issue_.len; i++ {
		check_sincos_tan_cot(trig_issue_[i], sin_issue_[i], cos_issue_[i], tan_issue_[i])
	}
}

fn test_near_multiples_of_half_pi_sincos_tan_cot() {
	for i := 0; i < trig_near_.len; i++ {
		check_sincos_tan_cot(trig_near_[i], sin_near_[i], cos_near_[i], tan_near_[i])
	}
}

fn test_cot_of_infinity_is_nan() {
	assert is_nan(cot(inf(1)))
	assert is_nan(cot(inf(-1)))
	assert is_nan(cot(nan()))
}

// check_trig_reduce rebuilds the sine and the cosine of x from the octant j
// and the rest z that trig_reduce returns for it.
fn check_trig_reduce(x f64, sin_x f64, cos_x f64) {
	j, z := trig_reduce(x)
	assert j in [0, 2, 4, 6], 'trig_reduce(${x}) = ${j}, ${z}'
	assert abs(z) <= pi_4, 'trig_reduce(${x}) = ${j}, ${z}'
	mut s := sin(z)
	mut c := cos(z)
	if j == 2 || j == 6 {
		s, c = c, -s
	}
	if j > 3 {
		s, c = -s, -c
	}
	assert close(s, sin_x), 'trig_reduce(${x}) = ${j}, ${z}, which gives the sine ${s}, want ${sin_x}'
	assert close(c, cos_x), 'trig_reduce(${x}) = ${j}, ${z}, which gives the cosine ${c}, want ${cos_x}'
}

fn test_trig_reduce() {
	for i := 0; i < trig_huge_.len; i++ {
		check_trig_reduce(trig_huge_[i], sin_huge_[i], cos_huge_[i])
	}
	for i := 0; i < trig_issue_.len; i++ {
		check_trig_reduce(trig_issue_[i], sin_issue_[i], cos_issue_[i])
	}
	for i := 0; i < trig_near_.len; i++ {
		check_trig_reduce(trig_near_[i], sin_near_[i], cos_near_[i])
	}
	// an argument below pi/4 is already reduced
	j, z := trig_reduce(0.5)
	assert j == 0
	assert z == 0.5
	// there is nothing to reduce in an infinite argument
	_, zinf := trig_reduce(inf(1))
	assert is_nan(zinf)
}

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

const floor_div_dividends = [-10.0, -5.5, -1.0, 0.0, 1.0, 5.5, 10.0]!
const floor_div_divisors = [-7.0, -3.0, -1.5, 1.5, 3.0, 7.0]!
const floor_div_rounding_dividends = [-10.0, -1.0, 1.0, 10.0]!
const floor_div_rounding_divisors = [0.3, pi, e]!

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
	for x in floor_div_dividends {
		for y in floor_div_divisors {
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
	for x in floor_div_rounding_dividends {
		for y in floor_div_rounding_divisors {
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

fn test_log1p_signed_zero_and_tiny() {
	for value in [f64(0), f64_from_bits(u64(0x8000000000000000))]! {
		got := log1p(value)
		assert got == 0.0
		assert f64_bits(got) == f64_bits(value)
	}
	for value in [1e-20, -1e-20, 1e-300, -1e-300, f64_from_bits(u64(1)),
		f64_from_bits(u64(0x8000000000000001))]! {
		assert f64_bits(log1p(value)) == f64_bits(value)
	}
}

fn test_exp2_subnormal_underflow_boundary() {
	min_subnormal := f64_from_bits(u64(1))
	for x in [-1074.0, -1074.4, -1074.5, -1074.6, -1074.9]! {
		assert exp2(x) == min_subnormal
	}
	assert exp2(-1075.0) == 0.0
	assert exp2(-1075.5) == 0.0
}

const floorf_inputs = [f32(0.0), 1.5, -1.5, 3.0, -3.0, 0.25, 100.75, -100.75, 1e10, -1e10]!

// Check the f32 variants against f64 references at representative inputs.
fn test_floorf_matches_floor() {
	for x in floorf_inputs {
		assert floorf(x) == f32(floor(f64(x)))
	}
	assert floorf(1.5) == f32(1.0)
	assert floorf(-1.5) == f32(-2.0)
	assert floorf(3.0) == f32(3.0)
}

fn test_floorf_special_cases() {
	assert floorf(f32(inf(1))) == f32(inf(1))
	assert floorf(f32(-inf(1))) == f32(-inf(1))
	assert is_nan(f64(floorf(f32(nan()))))
	assert f32_bits(floorf(f32(0.0))) == f32_bits(f32(0.0))
	assert f32_bits(floorf(f32(-0.0))) == f32_bits(f32(-0.0))
	assert floorf(f32(0.5)) == f32(0.0)
	assert floorf(f32(-0.5)) == f32(-1.0)
	// above 2^23 every f32 is already integral
	assert floorf(f32(1e30)) == f32(1e30)
	assert floorf(f32(-1e30)) == f32(-1e30)
}

const sqrtf_inputs = [f32(1.0), 9.0, 0.25, 100.0, 12345.0]!

fn test_sqrtf_matches_sqrt() {
	assert sqrtf(4.0) == f32(2.0)
	assert sqrtf(2.0) == f32(sqrt(2.0))
	assert sqrtf(0.0) == f32(0.0)
	for x in sqrtf_inputs {
		assert sqrtf(x) == f32(sqrt(f64(x)))
	}
}

const powf_bases = [f32(2.0), 3.5, 10.0, 0.5]!
const powf_exponents = [f32(0.0), 1.0, 2.0, 3.0, -2.0, 0.5]!

fn test_powf_matches_pow() {
	assert powf(2.0, 10.0) == f32(1024.0)
	assert powf(2.0, 0.5) == f32(sqrt(2.0))
	assert powf(2.0, -1.0) == f32(0.5)
	for a in powf_bases {
		for b in powf_exponents {
			assert powf(a, b) == f32(pow(f64(a), f64(b)))
		}
	}
}

const positive_pow10_exponents = [33, 63, 64, 65, 100, 200, 300, 308]!
const negative_pow10_exponents = [-1, -20, -32, -33, -100, -300, -323]!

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
	for n in positive_pow10_exponents {
		// The two table factors are multiplied, which is a rounding step on its own, so
		// above 32 the result can be one ulp away from pow(10.0, n).
		assert tolerance(pow10(n), pow(10.0, f64(n)), 1e-15)
	}
	for n in negative_pow10_exponents {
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

const trig_f32_angles = [f32(0.0), 0.5, 1.0, 2.0, 3.0, 100.0, 0.25, -1.0]!

// The C overrides use independent f32 libm routines. Their results can differ from
// the cast f64 reference by one representable f32 step, as with OpenBSD's sinf(1).
fn test_sinf_cosf_and_tanf_match_their_f64_versions() {
	for x in trig_f32_angles {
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

const approximation_angles = [f64(0.0), 0.25, 0.5, 0.75, 1.0, 1.25, 1.5707963267948966]!

// The lolremez approximations are documented as approximations, so the check is a loose
// absolute tolerance rather than an exact match.
fn test_aprox_sin_and_cos_track_sin_and_cos_near_zero() {
	for a in approximation_angles {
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

const radian_inputs = [f64(0.5), 1.0, 3.0, -2.0, 100.0]!

// degrees converts radians to degrees, and is exactly the inverse of radians.
fn test_degrees_converts_radians() {
	assert degrees(0.0) == 0.0
	assert degrees(pi) == 180.0
	assert degrees(pi / 2.0) == 90.0
	assert degrees(pi / 4.0) == 45.0
	assert degrees(-pi) == -180.0
	for a in radian_inputs {
		deg := degrees(a)
		assert deg == a * 180.0 / pi
		// The two constants 180/pi and pi/180 are not exact reciprocals, so the round
		// trip is close rather than exact.
		assert close(radians(deg), a)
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

const fmod_dividends = [f64(5.0), -5.0, 7.5, -7.5, 100.25, -100.25, 0.5, -0.5, 1e10]!
const fmod_divisors = [f64(1.0), 2.0, 3.5, -2.5, 10.0]!

fn test_fmod_result_is_smaller_in_magnitude_than_the_divisor() {
	for x in fmod_dividends {
		for y in fmod_divisors {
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

const modf_reconstruction_inputs = [f64(0.0), 1.0, -1.0, 0.5, -0.5, 1.5, -1.5, 123.456, -123.456,
	1e10, -1e10, 0.1, -0.1, 3.141592653589793]!

fn test_modf_integer_plus_fraction_reconstructs_the_input() {
	for x in modf_reconstruction_inputs {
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

const modf_large_integers = [f64(1.0e16), 1.0e17, 1.0e100, max_f64, -1.0e17]!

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
	for x in modf_large_integers {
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

const modf_signed_integers = [0.0, -0.0, 2.0, -2.0]!
const modf_signed_fractions = [0.25, -0.25]!

fn test_modf_preserves_zero_signs() {
	for value in modf_signed_integers {
		integer, fraction := modf(value)
		assert integer == value
		assert fraction == 0.0
		assert signbit(integer) == signbit(value)
		assert signbit(fraction) == signbit(value)
	}
	for value in modf_signed_fractions {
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

const nextafter_inputs = [f64(1.0), 1.5, 2.0, 3.75, 0.5, 1024.0, 1e-300]!

// A step towards y and a step straight back must be exact inverses, so a round trip
// through the neighbouring value returns the starting value.
fn test_nextafter_round_trips() {
	for x in nextafter_inputs {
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

const nextafter32_inputs = [f32(1.0), 1.5, 2.0, 3.75, 0.5, 1024.0]!

fn test_nextafter32_round_trips() {
	for x in nextafter32_inputs {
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

const ldexp_comparison_exponents = [-1074, -1000, -1022, -1023, -100, -52, -1, 0, 1, 52, 100, 1000,
	1022, 1023]!
const ldexp_comparison_values = [f64(1.0), -1.0, 1.5, -2.75, 0.5, 3.0]!

// scalbn(x, n) is x * 2**n, and ldexp is documented as exactly that, so the two must
// agree bit for bit for every exponent in the normal range.
fn test_scalbn_matches_ldexp() {
	for n in ldexp_comparison_exponents {
		for x in ldexp_comparison_values {
			assert scalbn(x, n) == ldexp(x, n)
		}
	}
}

const scalbn_round_trip_exponents = [-60, -20, -1, 0, 1, 20, 60]!
const scalbn_product_exponents = [-40, -3, 0, 5, 40]!
const scalbn_product_values = [f64(1.25), 3.5, -7.75, 0.1]!

// Powers of two must be exact: 1.0 scaled by n is exactly 2**n, and scaling by n and
// then by -n returns the original value.
fn test_scalbn_scales_by_exact_powers_of_two() {
	assert scalbn(1.0, 0) == 1.0
	assert scalbn(1.0, 1) == 2.0
	assert scalbn(1.0, 10) == 1024.0
	assert scalbn(1.0, -10) == 0.0009765625
	assert scalbn(1.0, 52) == 4.503599627370496e+15
	assert scalbn(1.0, -52) == pow(2.0, -52.0)
	for n in scalbn_round_trip_exponents {
		assert scalbn(1.0, n) == pow(2.0, f64(n))
		assert scalbn(scalbn(1.0, n), -n) == 1.0
	}
	// The mantissa is scaled as well, so a non-power-of-two keeps its digits.
	assert scalbn(1.5, 3) == 12.0
	assert scalbn(-2.5, -4) == -0.15625
	assert scalbn(-1.0, 3) == -8.0
	assert scalbn(3.0, -1) == 1.5
	for n in scalbn_product_exponents {
		factor := pow(2.0, f64(n))
		for x in scalbn_product_values {
			assert scalbn(x, n) == x * factor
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

const scalbn_roundtrip_inputs = [f64(1.0), -1.0, 0.5, 1.5, -12.75, 1024.0, 1e-300, 1e300, max_f64]!

// frexp and scalbn are inverse operations: f == frac * 2**exp, so scalbn of the
// decomposition must rebuild f exactly for normals and subnormals alike.
fn test_scalbn_inverts_frexp() {
	for x in scalbn_roundtrip_inputs {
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
