// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module complex

import math

pub struct Complex {
pub mut:
	re f64
	im f64
}

// complex returns a complex struct with the given `real` and `imaginary` values
pub fn complex(real f64, imaginary f64) Complex {
	return Complex{real, imaginary}
}

// str formats both components with six decimal places and preserves signed zeros.
pub fn (c Complex) str() string {
	mut out := '${c.re:.6f}'
	out += if c.im >= 0 && !math.signbit(c.im) { '+${c.im:.6f}' } else { '${c.im:.6f}' }
	out += 'i'
	return out
}

// Complex Modulus value
// mod() and abs() return the same
pub fn (c Complex) abs() f64 {
	return math.hypot(c.re, c.im)
}

// mod returns the modulus value of `c`
pub fn (c Complex) mod() f64 {
	return c.abs()
}

// Complex Angle
pub fn (c Complex) angle() f64 {
	return math.atan2(c.im, c.re)
}

// Complex Addition c1 + c2
pub fn (c1 Complex) + (c2 Complex) Complex {
	return Complex{c1.re + c2.re, c1.im + c2.im}
}

// Complex Substraction c1 - c2
pub fn (c1 Complex) - (c2 Complex) Complex {
	return Complex{c1.re - c2.re, c1.im - c2.im}
}

// Complex Multiplication c1 * c2
pub fn (c1 Complex) * (c2 Complex) Complex {
	return Complex{(c1.re * c2.re) + ((c1.im * c2.im) * -1), (c1.re * c2.im) + (c1.im * c2.re)}
}

const smallest_normal = 2.2250738585072014e-308

// / divides c1 by c2, scaling extreme finite products before division.
pub fn (c1 Complex) / (c2 Complex) Complex {
	denom := c2.re * c2.re + c2.im * c2.im
	re := c1.re * c2.re + c1.im * c2.im
	im := c1.im * c2.re - c1.re * c2.im
	if (denom >= smallest_normal && math.is_finite(denom) && math.is_finite(re)
		&& math.is_finite(im)) || (c2.re == 0 && c2.im == 0) || !math.is_finite(c1.re)
		|| !math.is_finite(c1.im) || !math.is_finite(c2.re) || !math.is_finite(c2.im) {
		return Complex{re / denom, im / denom}
	}
	// Keep the exponents separate until after division, even when only
	// one of the two numerator components overflows.
	d, de := scaled_product_sum(c2.re, c2.re, c2.im, c2.im)
	r, rexp := scaled_product_sum(c1.re, c2.re, c1.im, c2.im)
	i, iexp := scaled_product_sum(c1.im, c2.re, -c1.re, c2.im)
	return Complex{math.ldexp(r / d, rexp - de), math.ldexp(i / d, iexp - de)}
}

// Complex Addition c1.add(c2)
pub fn (c1 Complex) add(c2 Complex) Complex {
	return c1 + c2
}

// Complex Subtraction c1.subtract(c2)
pub fn (c1 Complex) subtract(c2 Complex) Complex {
	return c1 - c2
}

// Complex Multiplication c1.multiply(c2)
pub fn (c1 Complex) multiply(c2 Complex) Complex {
	return Complex{(c1.re * c2.re) + ((c1.im * c2.im) * -1), (c1.re * c2.im) + (c1.im * c2.re)}
}

// divide returns the quotient of c1 and c2.
pub fn (c1 Complex) divide(c2 Complex) Complex {
	return c1 / c2
}

// Complex Conjugate
pub fn (c Complex) conjugate() Complex {
	return Complex{c.re, -c.im}
}

// Complex Additive Inverse
// Based on
// http://tutorial.math.lamar.edu/Extras/ComplexPrimer/Arithmetic.aspx
pub fn (c Complex) addinv() Complex {
	return Complex{-c.re, -c.im}
}

// mulinv returns the multiplicative inverse of c.
pub fn (c Complex) mulinv() Complex {
	denom := c.re * c.re + c.im * c.im
	if (denom >= smallest_normal && math.is_finite(denom)) || (c.re == 0 && c.im == 0)
		|| !math.is_finite(c.re) || !math.is_finite(c.im) {
		return Complex{c.re / denom, -c.im / denom}
	}
	d, de := scaled_product_sum(c.re, c.re, c.im, c.im)
	r, rexp := math.frexp(c.re)
	i, iexp := math.frexp(-c.im)
	return Complex{math.ldexp(r / d, rexp - de), math.ldexp(i / d, iexp - de)}
}

// pow raises c to the real exponent n using the principal value.
pub fn (c Complex) pow(n f64) Complex {
	if n == 0 {
		return Complex{1, 0}
	}
	if n == 1 {
		return c
	}
	if c.re > 0 && c.im == 0 && math.is_finite(n) {
		return Complex{math.pow(c.re, n), n * c.im}
	}
	if c.re == 0 && c.im == 0 {
		if n > 0 {
			return Complex{0, 0}
		}
		if n < 0 {
			return Complex{math.inf(1), 0}
		}
	}
	w := logarithm(c)
	return exponential(Complex{n * w.re, n * w.im})
}

// Complex nth root
pub fn (c Complex) root(n f64) Complex {
	return c.pow(1.0 / n)
}

// Complex Exponential
// Using Euler's Identity
// Based on
// https://www.math.wisc.edu/~angenent/Free-Lecture-Notes/freecomplexnumbers.pdf
pub fn (c Complex) exp() Complex {
	return exponential(c)
}

// Complex Natural Logarithm
// Based on
// http://www.chemistrylearning.com/logarithm-of-complex-number/
pub fn (c Complex) ln() Complex {
	return logarithm(c)
}

// Complex Log Base Complex
// Based on
// http://www.milefoot.com/math/complex/summaryops.htm
pub fn (c Complex) log(base Complex) Complex {
	return c.ln().divide(base.ln())
}

// Complex Argument
// Based on
// http://mathworld.wolfram.com/ComplexArgument.html
pub fn (c Complex) arg() f64 {
	return math.atan2(c.im, c.re)
}

// cpow raises c to the complex power p. A real exponent uses the same result as pow.
pub fn (c Complex) cpow(p Complex) Complex {
	if p.im == 0 {
		return c.pow(p.re)
	}
	w := logarithm(c)
	return exponential(Complex{power_product_sum(p.re, w.re, -p.im, w.im), power_product_sum(p.re, w.im, p.im, w.re)})
}

// Complex Sin
// Based on
// http://www.milefoot.com/math/complex/functionsofi.htm
pub fn (c Complex) sin() Complex {
	w := hyperbolic_sine(Complex{c.im, c.re})
	return Complex{w.im, w.re}
}

// Complex Cosine
// Based on
// http://www.milefoot.com/math/complex/functionsofi.htm
pub fn (c Complex) cos() Complex {
	return hyperbolic_cosine(Complex{-c.im, c.re})
}

// Complex Tangent
// Based on
// http://www.milefoot.com/math/complex/functionsofi.htm
pub fn (c Complex) tan() Complex {
	w := hyperbolic_tangent(Complex{c.im, c.re})
	return Complex{w.im, w.re}
}

// Complex Cotangent
// Based on
// http://www.suitcaseofdreams.net/Trigonometric_Functions.htm
pub fn (c Complex) cot() Complex {
	return c.cos().divide(c.sin())
}

// Complex Secant
// Based on
// http://www.suitcaseofdreams.net/Trigonometric_Functions.htm
pub fn (c Complex) sec() Complex {
	return complex(1, 0).divide(c.cos())
}

// Complex Cosecant
// Based on
// http://www.suitcaseofdreams.net/Trigonometric_Functions.htm
pub fn (c Complex) csc() Complex {
	return complex(1, 0).divide(c.sin())
}

// Complex Arc Sin / Sin Inverse
// Based on
// http://www.milefoot.com/math/complex/summaryops.htm
pub fn (c Complex) asin() Complex {
	w := inverse_hyperbolic_sine(Complex{c.im, c.re})
	return Complex{w.im, w.re}
}

// Complex Arc Consine / Consine Inverse
// Based on
// http://www.milefoot.com/math/complex/summaryops.htm
pub fn (c Complex) acos() Complex {
	return inverse_cosine(c)
}

// Complex Arc Tangent / Tangent Inverse
// Based on
// http://www.milefoot.com/math/complex/summaryops.htm
pub fn (c Complex) atan() Complex {
	w := inverse_hyperbolic_tangent(Complex{c.im, c.re})
	return Complex{w.im, w.re}
}

// Complex Arc Cotangent / Cotangent Inverse
// Based on
// http://www.suitcaseofdreams.net/Inverse_Functions.htm
pub fn (c Complex) acot() Complex {
	return complex(1, 0).divide(c).atan()
}

// Complex Arc Secant / Secant Inverse
// Based on
// http://www.suitcaseofdreams.net/Inverse_Functions.htm
pub fn (c Complex) asec() Complex {
	return complex(1, 0).divide(c).acos()
}

// Complex Arc Cosecant / Cosecant Inverse
// Based on
// http://www.suitcaseofdreams.net/Inverse_Functions.htm
pub fn (c Complex) acsc() Complex {
	return complex(1, 0).divide(c).asin()
}

// Complex Hyperbolic Sin
// Based on
// http://www.milefoot.com/math/complex/functionsofi.htm
pub fn (c Complex) sinh() Complex {
	return hyperbolic_sine(c)
}

// Complex Hyperbolic Cosine
// Based on
// http://www.milefoot.com/math/complex/functionsofi.htm
pub fn (c Complex) cosh() Complex {
	return hyperbolic_cosine(c)
}

// Complex Hyperbolic Tangent
// Based on
// http://www.milefoot.com/math/complex/functionsofi.htm
pub fn (c Complex) tanh() Complex {
	return hyperbolic_tangent(c)
}

// Complex Hyperbolic Cotangent
// Based on
// http://www.suitcaseofdreams.net/Hyperbolic_Functions.htm
pub fn (c Complex) coth() Complex {
	return c.cosh().divide(c.sinh())
}

// Complex Hyperbolic Secant
// Based on
// http://www.suitcaseofdreams.net/Hyperbolic_Functions.htm
pub fn (c Complex) sech() Complex {
	return complex(1, 0).divide(c.cosh())
}

// Complex Hyperbolic Cosecant
// Based on
// http://www.suitcaseofdreams.net/Hyperbolic_Functions.htm
pub fn (c Complex) csch() Complex {
	return complex(1, 0).divide(c.sinh())
}

// Complex Hyperbolic Arc Sin / Sin Inverse
// Based on
// http://www.suitcaseofdreams.net/Inverse__Hyperbolic_Functions.htm
pub fn (c Complex) asinh() Complex {
	return inverse_hyperbolic_sine(c)
}

// Complex Hyperbolic Arc Consine / Consine Inverse
// Based on
// http://www.suitcaseofdreams.net/Inverse__Hyperbolic_Functions.htm
pub fn (c Complex) acosh() Complex {
	w := inverse_cosine(c)
	if math.is_nan(w.re) && math.is_nan(w.im) {
		return Complex{w.im, w.re}
	}
	if math.is_nan(w.re) {
		return Complex{math.abs(w.im), w.re}
	}
	if math.is_nan(w.im) {
		// ISO C's principal-value convention for acosh(0 + i*NaN).
		return Complex{w.im, math.copysign(w.re, c.im)}
	}
	return Complex{math.abs(w.im), math.copysign(w.re, c.im)}
}

// Complex Hyperbolic Arc Tangent / Tangent Inverse
// Based on
// http://www.suitcaseofdreams.net/Inverse__Hyperbolic_Functions.htm
pub fn (c Complex) atanh() Complex {
	return inverse_hyperbolic_tangent(c)
}

// Complex Hyperbolic Arc Cotangent / Cotangent Inverse
// Based on
// http://www.suitcaseofdreams.net/Inverse__Hyperbolic_Functions.htm
pub fn (c Complex) acoth() Complex {
	one := complex(1, 0)
	if c.re < 0 || c.re > 1 {
		return complex(1.0 / 2, 0).multiply(c.add(one).divide(c.subtract(one)).ln())
	} else {
		div := one.divide(c)
		return complex(1.0 / 2, 0).multiply(one.add(div).ln().subtract(one.subtract(div).ln()))
	}
}

// Complex Hyperbolic Arc Secant / Secant Inverse
// Based on
// http://www.suitcaseofdreams.net/Inverse__Hyperbolic_Functions.htm
// For certain scenarios, Result mismatch in crossverification with Wolfram Alpha - analysis pending
// pub fn (c Complex) asech() Complex {
// 	one := complex(1,0)
// if(c.re < -1.0) {
// 	return one.subtract(
// 		one.subtract(
// 			c.pow(2)
// 		)
// 		.root(2)
// 	)
// 	.divide(c)
// 	.ln()
// }
// else {
// return one.add(
// 	one.subtract(
// 		c.pow(2)
// 	)
// 	.root(2)
// )
// .divide(c)
// .ln()
// }
// }

// Complex Hyperbolic Arc Cosecant / Cosecant Inverse
// Based on
// http://www.suitcaseofdreams.net/Inverse__Hyperbolic_Functions.htm
pub fn (c Complex) acsch() Complex {
	one := complex(1, 0)
	if c.re < 0 {
		return one.subtract(one.add(c.pow(2)).root(2)).divide(c).ln()
	} else {
		return one.add(one.add(c.pow(2)).root(2)).divide(c).ln()
	}
}

// Complex Equals
pub fn (c1 Complex) equals(c2 Complex) bool {
	return c1.re.eq_epsilon(c2.re) && c1.im.eq_epsilon(c2.im)
}
