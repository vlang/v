module complex

import math

fn test_positive_real_axis_powers_at_binary64_boundaries() {
	exponents := [1023.0, 1024.0, -1074.0, -1075.0]!
	expected := [math.f64_from_bits(0x7fe0000000000000), math.inf(1), math.f64_from_bits(1), 0.0]!
	for im in [0.0, math.copysign(0, -1)]! {
		z := Complex{2, im}
		for i, n in exponents {
			for result in [z.pow(n), z.cpow(Complex{n, 0})]! {
				assert math.f64_bits(result.re) == math.f64_bits(expected[i])
					|| c_runtime_rounds_half_subnormal_up(n, result.re)
				assert math.f64_bits(result.im) == math.f64_bits(n * im)
			}
		}
	}
}

// c_runtime_rounds_half_subnormal_up reports whether `re` is 2^n as the pow of the
// Windows C runtime gives it for n = -1075: the positive real axis takes the real
// pow of the C library, and C leaves its accuracy to the library. 2^-1075 is half
// of the least subnormal, which rounds to the even 0, but the pow of Microsoft's
// UCRT, which MSVC builds call (and MinGW builds against the UCRT), rounds it up to
// that subnormal.
fn c_runtime_rounds_half_subnormal_up(n f64, re f64) bool {
	$if windows {
		return n == -1075 && math.f64_bits(re) == 1
	}
	return false
}

fn test_power_product_sum_scales_overflowing_sums_of_finite_products() {
	for sign in [-1.0, 1.0]! {
		assert power_product_sum(sign * 1e308, 1, sign * 1e308, 1) == math.inf(int(sign))
	}
}

fn test_complex_power_underflows_to_zero_when_real_exponent_sum_overflows() {
	z := Complex{0, -math.exp(1)}
	result := z.cpow(Complex{-1e308, -1e308})
	// Re(p * log(z)) is below -max_f64, but its imaginary part is finite.
	assert result.re == 0
	assert result.im == 0
}

fn test_complex_power_overflows_without_nan_when_real_exponent_sum_overflows() {
	z := Complex{0, -math.exp(1)}
	result := z.cpow(Complex{1e308, 1e308})
	assert math.is_inf(result.re, 0)
	assert math.is_inf(result.im, 0)
}
