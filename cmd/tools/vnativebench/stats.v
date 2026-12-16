module vnativebench

import math

// Xorshift64Star is a small deterministic pseudo-random number generator.
// The bootstrap uses it instead of `rand` so that a run is reproducible from
// the seed alone, on any platform.
struct Xorshift64Star {
mut:
	state u64
}

fn new_xorshift64star(seed u64) Xorshift64Star {
	mut s := seed
	if s == 0 {
		// Zero is a fixed point of the generator, so start from the golden ratio instead.
		s = 0x9E3779B97F4A7C15
	}
	return Xorshift64Star{
		state: s
	}
}

fn (mut r Xorshift64Star) next() u64 {
	mut x := r.state
	x ^= x >> 12
	x ^= x << 25
	x ^= x >> 27
	r.state = x
	return x * 0x2545F4914F6CDD1D
}

// median returns the median of xs, or 0 for an empty slice.
// The caller's slice is not modified: the values are sorted on a copy.
pub fn median(xs []f64) f64 {
	if xs.len == 0 {
		return 0.0
	}
	mut sorted := xs.clone()
	sorted.sort()
	return median_of_sorted(sorted)
}

fn median_of_sorted(sorted []f64) f64 {
	n := sorted.len
	if n == 0 {
		return 0.0
	}
	mid := n / 2
	if n % 2 == 1 {
		return sorted[mid]
	}
	return (sorted[mid - 1] + sorted[mid]) / 2.0
}

// percentile returns the p-th percentile of xs, where p is clamped to
// [0, 100] and fractional ranks are linearly interpolated between neighbours.
// An empty slice returns 0. The caller's slice is not modified.
pub fn percentile(xs []f64, p f64) f64 {
	if xs.len == 0 {
		return 0.0
	}
	mut sorted := xs.clone()
	sorted.sort()
	return percentile_of_sorted(sorted, p)
}

fn percentile_of_sorted(sorted []f64, p f64) f64 {
	n := sorted.len
	if n == 0 {
		return 0.0
	}
	if n == 1 {
		return sorted[0]
	}
	mut pp := p
	if pp < 0 || pp != pp { // also maps NaN to the lowest rank
		pp = 0.0
	} else if pp > 100 {
		pp = 100.0
	}
	rank := pp / 100.0 * f64(n - 1)
	lo := int(rank)
	if lo >= n - 1 {
		return sorted[n - 1]
	}
	frac := rank - f64(lo)
	return sorted[lo] + frac * (sorted[lo + 1] - sorted[lo])
}

// geometric_mean returns the geometric mean of xs, computed in log space to
// avoid overflow. It returns 0 when xs is empty or contains any value <= 0.
pub fn geometric_mean(xs []f64) f64 {
	if xs.len == 0 {
		return 0.0
	}
	mut log_sum := 0.0
	for x in xs {
		if x <= 0 {
			return 0.0
		}
		log_sum += math.log(x)
	}
	return math.exp(log_sum / f64(xs.len))
}

// BootstrapStat selects the statistic computed for each bootstrap resample.
enum BootstrapStat {
	median
	geomean
}

// bootstrap_ci_median returns a 95% percentile bootstrap confidence interval
// for the median of xs, from `resamples` resamples with replacement drawn by a
// deterministic xorshift64* generator seeded with `seed`.
// An empty slice returns (0, 0); a non-positive resample count returns the
// point estimate twice. The caller's slice is not modified.
pub fn bootstrap_ci_median(xs []f64, resamples int, seed u64) (f64, f64) {
	return bootstrap_ci(xs, resamples, seed, .median)
}

// bootstrap_ci_geomean returns a 95% percentile bootstrap confidence interval
// for the geometric mean of xs, using the same deterministic resampling as
// bootstrap_ci_median. It returns (0, 0) when xs is empty or contains a value
// <= 0, matching geometric_mean. The caller's slice is not modified.
pub fn bootstrap_ci_geomean(xs []f64, resamples int, seed u64) (f64, f64) {
	return bootstrap_ci(xs, resamples, seed, .geomean)
}

fn bootstrap_ci(xs []f64, resamples int, seed u64, stat BootstrapStat) (f64, f64) {
	if xs.len == 0 {
		return 0.0, 0.0
	}
	mut point := f64(0)
	if stat == .median {
		point = median(xs)
	} else {
		point = geometric_mean(xs)
		if point <= 0 {
			return 0.0, 0.0
		}
	}
	if resamples <= 0 {
		return point, point
	}
	n := xs.len
	mut rng := new_xorshift64star(seed)
	mut sample := []f64{len: n}
	mut stats := []f64{cap: resamples}
	for _ in 0 .. resamples {
		for i in 0 .. n {
			sample[i] = xs[int(rng.next() % u64(n))]
		}
		sample.sort()
		if stat == .median {
			stats << median_of_sorted(sample)
		} else {
			stats << geometric_mean(sample)
		}
	}
	stats.sort()
	return percentile_of_sorted(stats, 2.5), percentile_of_sorted(stats, 97.5)
}

// paired_ratios returns candidate[i] / baseline[i] for every pair, truncated
// to the shorter of the two slices. A pair with a zero baseline contributes 0.
pub fn paired_ratios(baseline []f64, candidate []f64) []f64 {
	mut n := baseline.len
	if candidate.len < n {
		n = candidate.len
	}
	mut ratios := []f64{cap: n}
	for i in 0 .. n {
		if baseline[i] == 0 {
			ratios << 0.0
		} else {
			ratios << candidate[i] / baseline[i]
		}
	}
	return ratios
}
