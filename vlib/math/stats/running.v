module stats

import math

// RunningStats accumulates single-pass online sample statistics using Welford's
// numerically stable recurrence and supports parallel combination via Chan's
// merge formula. Originated from vlang-science/vsl (`vsl.stats`).
pub struct RunningStats {
mut:
	n      int
	mean_v f64
	m2     f64
	min_v  f64
	max_v  f64
}

// RunningStats.new returns an empty RunningStats accumulator.
pub fn RunningStats.new() RunningStats {
	return RunningStats{}
}

// push adds a single observation `x` to the accumulator.
pub fn (mut r RunningStats) push(x f64) {
	if r.n == 0 {
		r.n = 1
		r.mean_v = x
		r.m2 = 0.0
		r.min_v = x
		r.max_v = x
		return
	}
	r.n++
	delta := x - r.mean_v
	r.mean_v += delta / f64(r.n)
	delta2 := x - r.mean_v
	r.m2 += delta * delta2
	if math.is_nan(x) || math.is_nan(r.min_v) {
		r.min_v = math.nan()
		r.max_v = math.nan()
	} else {
		if x < r.min_v {
			r.min_v = x
		}
		if x > r.max_v {
			r.max_v = x
		}
	}
}

// merge combines two independent RunningStats accumulators into one using
// Chan's parallel variance formula.
pub fn (a RunningStats) merge(b RunningStats) RunningStats {
	if a.n == 0 {
		return b
	}
	if b.n == 0 {
		return a
	}
	total_n := a.n + b.n
	delta := b.mean_v - a.mean_v
	na := f64(a.n)
	nb := f64(b.n)
	nt := f64(total_n)
	mean_v := a.mean_v + delta * (nb / nt)
	m2 := a.m2 + b.m2 + delta * delta * (na * nb / nt)
	min_v := if math.is_nan(a.min_v) || math.is_nan(b.min_v) {
		math.nan()
	} else {
		math.min(a.min_v, b.min_v)
	}
	max_v := if math.is_nan(a.max_v) || math.is_nan(b.max_v) {
		math.nan()
	} else {
		math.max(a.max_v, b.max_v)
	}
	return RunningStats{
		n:      total_n
		mean_v: mean_v
		m2:     m2
		min_v:  min_v
		max_v:  max_v
	}
}

// count returns the number of pushed observations.
pub fn (r &RunningStats) count() int {
	return r.n
}

// mean returns the running arithmetic mean, or NaN if no samples were pushed.
pub fn (r &RunningStats) mean() f64 {
	if r.n == 0 {
		return math.nan()
	}
	return r.mean_v
}

// population_variance returns the population variance (ddof = 0), or NaN if empty.
pub fn (r &RunningStats) population_variance() f64 {
	if r.n == 0 {
		return math.nan()
	}
	return r.m2 / f64(r.n)
}

// sample_variance returns the unbiased sample variance (ddof = 1), or NaN if fewer than 2 samples were pushed.
pub fn (r &RunningStats) sample_variance() f64 {
	if r.n < 2 {
		return math.nan()
	}
	return r.m2 / f64(r.n - 1)
}

// population_stddev returns the population standard deviation, or NaN if empty.
pub fn (r &RunningStats) population_stddev() f64 {
	return math.sqrt(r.population_variance())
}

// sample_stddev returns the unbiased sample standard deviation, or NaN if fewer than 2 samples were pushed.
pub fn (r &RunningStats) sample_stddev() f64 {
	return math.sqrt(r.sample_variance())
}

// min returns the minimum observed value, or NaN if empty.
pub fn (r &RunningStats) min() f64 {
	if r.n == 0 {
		return math.nan()
	}
	return r.min_v
}

// max returns the maximum observed value, or NaN if empty.
pub fn (r &RunningStats) max() f64 {
	if r.n == 0 {
		return math.nan()
	}
	return r.max_v
}

fn sorted_f64_copy[T](data []T) ([]f64, bool) {
	mut vals := []f64{cap: data.len}
	for v in data {
		fv := f64(v)
		if math.is_nan(fv) {
			return []f64{}, true
		}
		vals << fv
	}
	vals.sort()
	return vals, false
}

fn sorted_median_f64(sorted []f64) f64 {
	n := sorted.len
	if n == 0 {
		return math.nan()
	}
	mid := n / 2
	if n % 2 == 1 {
		return sorted[mid]
	}
	return 0.5 * (sorted[mid - 1] + sorted[mid])
}

// median_absolute_deviation returns the median absolute deviation (MAD),
// defined as `median(|x_i - median(x)|)`, without modifying `data`.
// Returns NaN for empty input or if any element is NaN.
// Originated from vlang-science/vsl (`vsl.stats.median_absolute_deviation`).
pub fn median_absolute_deviation[T](data []T) f64 {
	if data.len == 0 {
		return math.nan()
	}
	sorted, has_nan := sorted_f64_copy(data)
	if has_nan {
		return math.nan()
	}
	med := sorted_median_f64(sorted)
	mut devs := []f64{len: sorted.len}
	for i, v in sorted {
		devs[i] = math.abs(v - med)
	}
	devs.sort()
	return sorted_median_f64(devs)
}

// trimmed_mean returns the arithmetic mean after discarding `proportion` of the
// smallest and `proportion` of the largest observations. `proportion` must be
// finite and satisfy `0.0 <= proportion < 0.5`.
// Originated from vlang-science/vsl (`vsl.stats.trimmed_mean`).
pub fn trimmed_mean[T](data []T, proportion f64) !f64 {
	if data.len == 0 {
		return error('stats: trimmed_mean requires non-empty data')
	}
	if math.is_nan(proportion) || proportion < 0.0 || proportion >= 0.5 {
		return error('stats: trimmed_mean proportion must be in [0, 0.5), got ${proportion}')
	}
	sorted, has_nan := sorted_f64_copy(data)
	if has_nan {
		return math.nan()
	}
	cut := int(math.floor(f64(sorted.len) * proportion))
	if 2 * cut >= sorted.len {
		return error('stats: trimmed_mean removes all elements')
	}
	mut sum := 0.0
	kept := sorted.len - 2 * cut
	for i in cut .. sorted.len - cut {
		sum += sorted[i]
	}
	return sum / f64(kept)
}

struct RankedIndex {
	value f64
	index int
}

fn average_ranks[T](data []T) ([]f64, bool) {
	mut items := []RankedIndex{len: data.len}
	for i, v in data {
		fv := f64(v)
		if math.is_nan(fv) {
			return []f64{}, true
		}
		items[i] = RankedIndex{
			value: fv
			index: i
		}
	}
	items.sort(a.value < b.value)
	mut ranks := []f64{len: data.len}
	mut i := 0
	for i < items.len {
		mut j := i + 1
		for j < items.len && items[j].value == items[i].value {
			j++
		}
		// Average 1-based rank across tied elements [i, j).
		avg_rank := 0.5 * f64(i + 1 + j)
		for k in i .. j {
			ranks[items[k].index] = avg_rank
		}
		i = j
	}
	return ranks, false
}

// spearman_correlation computes Spearman's rank-order correlation coefficient
// for paired numeric samples using average ranks for ties. Panics if slice
// lengths differ; returns NaN for empty, constant, or NaN-containing inputs.
// Originated from vlang-science/vsl (`vsl.stats.spearman_correlation`).
pub fn spearman_correlation[T](data1 []T, data2 []T) f64 {
	if data1.len != data2.len {
		panic('stats.spearman_correlation: slices must have equal length')
	}
	if data1.len == 0 {
		return math.nan()
	}
	ranks1, nan1 := average_ranks(data1)
	if nan1 {
		return math.nan()
	}
	ranks2, nan2 := average_ranks(data2)
	if nan2 {
		return math.nan()
	}
	return correlation(ranks1, ranks2)
}
