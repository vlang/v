module math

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
