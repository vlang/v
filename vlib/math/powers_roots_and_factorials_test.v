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
