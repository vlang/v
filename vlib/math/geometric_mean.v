module math

// geometric_mean returns the geometric mean of `values`.
pub fn geometric_mean(values []f64) f64 {
	if values.len == 0 {
		return 0
	}
	// Log-domain accumulation: the naive product overflows to +inf (or
	// underflows to 0) long before the mean leaves f64 range, e.g.
	// [1e308, 1e308] and [1e-300, 1e-300]. math.log maps 0 to -inf (mean 0)
	// and negatives to NaN, matching the product formulation.
	mut sum := 0.0
	for v in values {
		sum += math.log(v)
	}
	return math.exp(sum / f64(values.len))
}
