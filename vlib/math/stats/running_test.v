import math
import math.stats

fn approx_eq(a f64, b f64, tol f64) bool {
	return math.abs(a - b) <= tol
}

fn test_running_stats_empty_and_single() {
	empty := stats.RunningStats.new()
	assert empty.count() == 0
	assert math.is_nan(empty.mean())
	assert math.is_nan(empty.population_variance())
	assert math.is_nan(empty.sample_variance())
	assert math.is_nan(empty.min())
	assert math.is_nan(empty.max())

	mut single := stats.RunningStats.new()
	single.push(42.5)
	assert single.count() == 1
	assert single.mean() == 42.5
	assert single.population_variance() == 0.0
	assert math.is_nan(single.sample_variance())
	assert single.min() == 42.5
	assert single.max() == 42.5
}

fn test_running_stats_welford_stability_and_merge() {
	// Large offset tests catastrophic-cancellation resistance.
	offset := 1e9
	samples := [offset + 4.0, offset + 7.0, offset + 13.0, offset + 16.0]
	mut all := stats.RunningStats.new()
	for s in samples {
		all.push(s)
	}
	assert all.count() == 4
	assert approx_eq(all.mean(), offset + 10.0, 1e-9)
	assert approx_eq(all.population_variance(), 22.5, 1e-9)
	assert approx_eq(all.sample_variance(), 30.0, 1e-9)
	assert approx_eq(all.population_stddev(), math.sqrt(22.5), 1e-9)
	assert approx_eq(all.sample_stddev(), math.sqrt(30.0), 1e-9)
	assert all.min() == offset + 4.0
	assert all.max() == offset + 16.0

	mut left := stats.RunningStats.new()
	mut right := stats.RunningStats.new()
	left.push(samples[0])
	left.push(samples[1])
	right.push(samples[2])
	right.push(samples[3])
	merged := left.merge(right)
	assert merged.count() == all.count()
	assert approx_eq(merged.mean(), all.mean(), 1e-9)
	assert approx_eq(merged.sample_variance(), all.sample_variance(), 1e-9)
	assert merged.min() == all.min()
	assert merged.max() == all.max()
}

fn test_median_absolute_deviation() {
	assert math.is_nan(stats.median_absolute_deviation([]f64{}))
	assert math.is_nan(stats.median_absolute_deviation([1.0, math.nan(), 3.0]))
	// [1, 1, 2, 2, 4, 6, 9] -> median 2, deviations [0, 0, 1, 1, 2, 4, 7] -> MAD 1
	assert approx_eq(stats.median_absolute_deviation([1, 1, 2, 2, 4, 6, 9]), 1.0, 1e-12)
	assert approx_eq(stats.median_absolute_deviation([10.0, 2.0, 4.0, 8.0]), 3.0, 1e-12)
}

fn test_trimmed_mean() ! {
	assert approx_eq(stats.trimmed_mean([1, 2, 3, 4, 100], 0.2)!, 3.0, 1e-12)
	assert approx_eq(stats.trimmed_mean([1.0, 2.0, 3.0, 4.0], 0.0)!, 2.5, 1e-12)
	assert math.is_nan(stats.trimmed_mean([1.0, math.nan(), 3.0], 0.0)!)
	if _ := stats.trimmed_mean([]f64{}, 0.1) {
		assert false, 'expected empty error'
	}
	if _ := stats.trimmed_mean([1.0, 2.0, 3.0], 0.5) {
		assert false, 'expected proportion >= 0.5 error'
	}
	if _ := stats.trimmed_mean([1.0, 2.0, 3.0], -0.1) {
		assert false, 'expected negative proportion error'
	}
}

fn test_spearman_correlation() {
	// Monotonic non-linear relation (y = x^3) -> exact +1.0
	assert approx_eq(stats.spearman_correlation([1.0, 2.0, 3.0, 4.0, 5.0], [1.0, 8.0, 27.0, 64.0,
		125.0]), 1.0, 1e-12)
	// Strictly decreasing -> exact -1.0
	assert approx_eq(stats.spearman_correlation([1, 2, 3, 4], [40, 30, 20, 10]), -1.0, 1e-12)
	// Average-rank ties
	r := stats.spearman_correlation([1.0, 2.0, 2.0, 4.0], [1.0, 2.0, 3.0, 4.0])
	assert approx_eq(r, 0.9486832980505138, 1e-12)
	// Constant or empty -> NaN
	assert math.is_nan(stats.spearman_correlation([]f64{}, []f64{}))
	assert math.is_nan(stats.spearman_correlation([2.0, 2.0, 2.0], [1.0, 2.0, 3.0]))
	assert math.is_nan(stats.spearman_correlation([1.0, math.nan()], [1.0, 2.0]))
}
