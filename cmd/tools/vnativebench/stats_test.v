module vnativebench

import math

fn approx_equal(a f64, b f64) bool {
	scale := math.max(1.0, math.max(math.abs(a), math.abs(b)))
	return math.abs(a - b) <= 1e-9 * scale
}

fn test_median_odd() {
	assert median([3.0, 1.0, 2.0]) == 2.0
}

fn test_median_even() {
	assert median([4.0, 1.0, 3.0, 2.0]) == 2.5
}

fn test_median_edge_cases() {
	assert median([]f64{}) == 0.0
	assert median([7.5]) == 7.5
	assert median([5.0, 5.0, 5.0]) == 5.0
}

fn test_percentile() {
	xs := [1.0, 2.0, 3.0, 4.0]
	assert percentile(xs, 0) == 1.0
	assert percentile(xs, 25) == 1.75
	assert percentile(xs, 50) == 2.5
	assert percentile(xs, 100) == 4.0
	assert percentile(xs, -10) == 1.0
	assert percentile(xs, 150) == 4.0
}

fn test_percentile_edge_cases() {
	assert percentile([]f64{}, 50) == 0.0
	assert percentile([5.0], 37) == 5.0
	assert percentile([2.0, 2.0, 2.0], 99) == 2.0
}

fn test_geometric_mean() {
	assert approx_equal(geometric_mean([1.0, 4.0]), 2.0)
	assert approx_equal(geometric_mean([1.0, 2.0, 4.0, 8.0]), 2.8284271247461903)
}

fn test_geometric_mean_edge_cases() {
	assert geometric_mean([]f64{}) == 0.0
	assert geometric_mean([0.0, 4.0]) == 0.0
	assert geometric_mean([-1.0, 4.0]) == 0.0
	assert approx_equal(geometric_mean([3.0]), 3.0)
}

fn test_bootstrap_deterministic() {
	xs := [1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0]
	lo_a, hi_a := bootstrap_ci_median(xs, 500, 42)
	lo_b, hi_b := bootstrap_ci_median(xs, 500, 42)
	assert lo_a == lo_b
	assert hi_a == hi_b
	lo_c, hi_c := bootstrap_ci_geomean(xs, 500, 42)
	lo_d, hi_d := bootstrap_ci_geomean(xs, 500, 42)
	assert lo_c == lo_d
	assert hi_c == hi_d
}

fn test_bootstrap_ci_brackets_median() {
	xs := [1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0]
	lo, hi := bootstrap_ci_median(xs, 1000, 12345)
	assert lo < hi
	assert lo <= 5.5
	assert 5.5 <= hi
}

fn test_bootstrap_ci_brackets_geomean() {
	xs := [1.0, 2.0, 4.0, 8.0, 16.0]
	lo, hi := bootstrap_ci_geomean(xs, 1000, 12345)
	assert lo < hi
	assert lo <= 4.0
	assert 4.0 <= hi
}

fn test_bootstrap_edge_cases() {
	lo, hi := bootstrap_ci_median([]f64{}, 100, 1)
	assert lo == 0.0
	assert hi == 0.0
	lo_single, hi_single := bootstrap_ci_median([3.5], 100, 1)
	assert lo_single == 3.5
	assert hi_single == 3.5
	lo_equal, hi_equal := bootstrap_ci_median([5.0, 5.0, 5.0, 5.0], 100, 1)
	assert lo_equal == 5.0
	assert hi_equal == 5.0
	lo_point, hi_point := bootstrap_ci_median([1.0, 2.0, 3.0], 0, 1)
	assert lo_point == 2.0
	assert hi_point == 2.0
	lo_empty, hi_empty := bootstrap_ci_geomean([]f64{}, 100, 1)
	assert lo_empty == 0.0
	assert hi_empty == 0.0
	lo_zero, hi_zero := bootstrap_ci_geomean([0.0, 2.0], 100, 1)
	assert lo_zero == 0.0
	assert hi_zero == 0.0
	lo_neg, hi_neg := bootstrap_ci_geomean([-2.0, 2.0], 100, 1)
	assert lo_neg == 0.0
	assert hi_neg == 0.0
}

fn test_paired_ratios() {
	ratios := paired_ratios([2.0, 0.0, 4.0], [3.0, 5.0, 2.0])
	assert ratios.len == 3
	assert approx_equal(ratios[0], 1.5)
	assert ratios[1] == 0.0
	assert approx_equal(ratios[2], 0.5)
}

fn test_paired_ratios_truncates_to_shorter() {
	ratios := paired_ratios([1.0, 2.0, 4.0, 8.0], [10.0, 20.0])
	assert ratios.len == 2
	assert ratios[0] == 10.0
	assert ratios[1] == 10.0
}

fn test_paired_ratios_empty() {
	assert paired_ratios([]f64{}, []f64{}).len == 0
	assert paired_ratios([1.0], []f64{}).len == 0
}

fn test_inputs_are_not_mutated() {
	xs := [3.0, 1.0, 2.0]
	_ = median(xs)
	_ = percentile(xs, 50)
	lo, hi := bootstrap_ci_median(xs, 50, 7)
	assert lo <= hi
	_ = geometric_mean(xs)
	lo_g, hi_g := bootstrap_ci_geomean(xs, 50, 7)
	assert lo_g <= hi_g
	assert xs == [3.0, 1.0, 2.0]
	baseline := [2.0, 0.0]
	candidate := [1.0, 1.0]
	_ = paired_ratios(baseline, candidate)
	assert baseline == [2.0, 0.0]
	assert candidate == [1.0, 1.0]
}
