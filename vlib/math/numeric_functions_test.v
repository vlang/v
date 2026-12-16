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

fn test_sqrt_preserves_special_values() {
	for value in [u64(0), sign_mask, uvinf]! {
		assert f64_bits(sqrt(f64_from_bits(value))) == value
	}
	assert is_nan(sqrt(-1.0))
	assert is_nan(sqrt(inf(-1)))
	assert is_nan(sqrt(nan()))
}

// q_rsqrt is the Quake fast inverse square root, an approximation with a bounded
// relative error, so the check is |q_rsqrt(x) - 1/sqrt(x)| / (1/sqrt(x)) being small.
fn test_q_rsqrt_approximates_the_inverse_square_root() {
	for x in [f64(1.0), 2.0, 4.0, 0.25, 100.0, 0.5, 3.0, 1024.0, 1e10, 1e-10]! {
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

// log_gamma is the wrapper around log_gamma_sign that drops the sign, so the first
// return value must be returned unchanged for every input.
fn test_log_gamma_drops_the_sign_of_log_gamma_sign() {
	for x in [f64(0.5), 1.0, 2.0, 5.0, 10.0, 0.25, 3.5, 100.0, 1e-5, 1e-30, -0.5, -1.5, -2.5, -3.5,
		-100.5]! {
		lg, _ := log_gamma_sign(x)
		assert log_gamma(x) == lg
	}
}

// For positive arguments where Gamma(x) > 0, log(Gamma(x)) is exactly the log-gamma.
fn test_log_gamma_equals_log_of_gamma() {
	for x in [f64(0.5), 1.0, 2.0, 5.0, 0.25, 3.5, 1e-5, 1e-30]! {
		assert tolerance(log_gamma(x), log(gamma(x)), 1e-15)
	}
	assert log_gamma(1.0) == 0.0
	assert log_gamma(2.0) == 0.0
	// gamma(5) = 4! = 120 and gamma(10) = 9! = 362880.
	assert tolerance(log_gamma(5.0), log(24.0), 1e-15)
	assert tolerance(log_gamma(10.0), log(362880.0), 1e-15)
	assert tolerance(log_gamma(0.5), log(sqrt(pi)), 1e-15)
}

// exp(log_gamma(x)) recovers |Gamma(x)|, and the sign is what log_gamma_sign carries.
fn test_exp_of_log_gamma_is_the_absolute_gamma() {
	for x in [f64(0.5), 1.5, 2.5, 5.0, 10.0, 100.0]! {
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

// math.normalize is the copy of math/bits.normalize that lives in the top-level math
// module; bits.normalize is covered by vlib/math/bits/bits_test.v, this one is not.
fn test_normalize_keeps_the_value_and_reports_an_exponent() {
	smallest_normal := 2.2250738585072014e-308 // 2**-1022
	for x in [f64(1.0), -1.0, 0.5, -12.75, smallest_normal, -smallest_normal, max_f64]! {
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
	for bits_value in [u32(0), 0x80000000, 1, 0x7f7fffff, 0x7f800000, 0xff800000, 0x7fc00000,
		0x7f800001]! {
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
