module vec

import math

// Compare each component independently so a small absolute error in one
// coordinate can coexist with a small relative error in another.
@[inline]
fn component_eq_approx[T, U](a T, b T, tolerance U) bool {
	diff := math.abs(a - b)
	if diff <= tolerance {
		return true
	}
	$if T is $float {
		if !math.is_finite(f64(diff)) {
			return false
		}
	}
	return diff <= math.max(math.abs(a), math.abs(b)) * tolerance
}

// Return a scale and a length so normalization need not form their product.
// Widening to f64 suffices for f32. Rescale extreme f64 inputs before squaring.
@[inline]
fn scaled_norm(x f64, y f64, z f64, w f64) (f64, f64) {
	squared := x * x + y * y + z * z + w * w
	if squared < 2.2250738585072014e-308 || math.is_inf(squared, 1) {
		scale := math.max(math.max(math.abs(x), math.abs(y)), math.max(math.abs(z), math.abs(w)))
		if scale > 0 && math.is_finite(scale) {
			sx, sy := x / scale, y / scale
			sz, sw := z / scale, w / scale
			return scale, math.sqrt(sx * sx + sy * sy + sz * sz + sw * sw)
		}
	}
	return 1.0, math.sqrt(squared)
}
