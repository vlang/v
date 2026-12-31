module math

// factorial calculates the factorial of the provided value.
// Non-integer values use gamma(n + 1); overflow returns positive infinity.
pub fn factorial(n f64) f64 {
	// The table ends at 170!, the largest finite integer factorial in f64.
	if n >= factorials_table.len {
		return inf(1)
	}
	// Otherwise return n!.
	if n >= 0.0 && n == f64(i64(n)) {
		return factorials_table[int(n)]
	}
	return gamma(n + 1.0)
}

// log_factorial returns the natural logarithm of n! for nonnegative integers.
// Fractional inputs use log_gamma(n + 1). Negative inputs return -max_f64.
pub fn log_factorial(n f64) f64 {
	if n < 0 {
		return -max_f64
	}
	// From 2^58, log_gamma computes x * (log(x) - 1) without forming
	// x * log(x), which can overflow before the subtraction.
	if n >= f64(u64(1) << 58) || n != trunc(n) {
		return log_gamma(n + 1)
	} else if n < log_factorials_table.len {
		return log_factorials_table[int(n)]
	}
	// Otherwise return asymptotic expansion of ln(n!).
	return log_factorial_asymptotic_expansion(n)
}

fn log_factorial_asymptotic_expansion(n f64) f64 {
	m := 6
	mut term := []f64{}
	mut xj := n + 1
	xx := xj * xj
	log_fact := log_sqrt_2pi - xj + (xj - 0.5) * log(xj)
	mut i := 0
	for i = 0; i < m; i++ {
		term << bernoulli[i] / xj
		xj *= xx
	}
	mut sum := term[m - 1]
	for i = m - 2; i >= 0; i-- {
		if abs(sum) <= abs(term[i]) {
			break
		}
		sum = term[i]
	}
	for i >= 0 {
		sum += term[i]
		i--
	}
	return log_fact + sum
}

// factoriali returns 1 for n <= 0 and -1 if the result is too large for a 64 bit integer
pub fn factoriali(n int) i64 {
	if n <= 0 {
		return i64(1)
	}

	if n < 21 {
		return i64(factorials_table[n])
	}

	return i64(-1)
}
