import math
import math.stats { correlation, linear_regression, multimode, new_normal_dist, quantiles }

const positive_sample = [10.0, 4.45, 5.9, 2.7]
const mixed_sign_sample = [-3.0, 67.31, 4.4, 1.89]
const wide_range_sample = [12.0, 7.88, 76.122, 54.83]
const odd_numbers_int = [1, 3, 5, 7]
const odd_numbers_i64 = [i64(1), 3, 5, 7]
const odd_numbers_f32 = [f32(1.0), 3, 5, 7]
const int_sample = [1, 2, 3, 1]
const i64_sample = [i64(1), 2, 3, 1]
const f32_sample = [f32(1.0), 3, 5, 7, 3]

fn test_freq() {
	// Tests were also verified on Wolfram Alpha
	data := [10.0, 10.0, 5.9, 2.7]
	mut o := stats.freq(data, 10.0)
	assert o == 2
	o = stats.freq(data, 2.7)
	assert o == 1
	o = stats.freq(data, 15)
	assert o == 0

	// test for int, i64, f32 array
	assert stats.freq[int](odd_numbers_int, 5) == 1
	assert stats.freq[i64](odd_numbers_i64, 5) == 1
	assert stats.freq[f32](odd_numbers_f32, 3.0) == 1
}

fn test_mean() {
	// Tests were also verified on Wolfram Alpha
	mut o := stats.mean(positive_sample)
	assert math.alike(o, 5.7625)
	o = stats.mean(mixed_sign_sample)
	assert math.alike(o, 17.65)
	o = stats.mean(wide_range_sample)
	assert math.alike(o, 37.708)

	// test for int, i64, f32 array
	assert stats.mean[int](int_sample[..2]) == 1
	assert stats.mean[i64](i64_sample[..2]) == 1
	o = stats.mean[f32](odd_numbers_f32)
	assert math.alike(o, 4.0)
}

fn test_geometric_mean() {
	// Tests were also verified on Wolfram Alpha
	mut o := stats.geometric_mean(positive_sample)
	// Accept rounding on either side of the expected binary64 value.
	assert math.veryclose(o, 5.159931624158176)
	o = stats.geometric_mean(mixed_sign_sample)
	assert math.is_nan(o) // Because in math it yields a complex number
	o = stats.geometric_mean(wide_range_sample)
	assert math.veryclose(o, 25.064495926603378)

	// test for int, i64, f32 array
	assert stats.geometric_mean[int](odd_numbers_int) == 3
	assert stats.geometric_mean[i64](odd_numbers_i64) == 3
	o = stats.geometric_mean[f32](odd_numbers_f32)
	assert math.alike(o, 3.2010858058929443)
}

fn test_harmonic_mean() {
	// Tests were also verified on Wolfram Alpha
	mut o := stats.harmonic_mean(positive_sample)
	assert math.alike(o, 4.626518526616179)
	o = stats.harmonic_mean(mixed_sign_sample)
	assert math.alike(o, 9.134577425605814)
	o = stats.harmonic_mean(wide_range_sample)
	assert math.alike(o, 16.555477040152685)

	// test for int, i64, f32 array
	assert stats.harmonic_mean[int](int_sample[..2]) == 1
	assert stats.harmonic_mean[i64](i64_sample[..2]) == 1
	o = stats.harmonic_mean[f32](odd_numbers_f32)
	assert math.alike(o, 2.3863635063171387)
}

fn test_harmonic_mean_floating_point_limits() {
	tiny64 := f64(1e-310)
	assert stats.harmonic_mean([tiny64, tiny64]) == tiny64
	assert math.abs(stats.harmonic_mean([tiny64, 2 * tiny64]) / tiny64 - 4.0 / 3) < 1e-12
	assert stats.harmonic_mean([math.max_f64, math.max_f64]) == math.max_f64

	tiny32 := f32(1e-40)
	large32 := f32(math.max_f32)
	assert stats.harmonic_mean([tiny32, tiny32]) == tiny32
	assert stats.harmonic_mean([large32, large32]) == large32
	assert stats.harmonic_mean([f64(0), tiny64]) == 0
}

fn test_median() {
	// Tests were also verified on Wolfram Alpha
	// Assumes sorted array

	// Even
	mut data := [2.7, 4.45, 5.9, 10.0]
	mut o := stats.median(data)
	assert math.alike(o, 5.175000000000001)
	data = [-3.0, 1.89, 4.4, 67.31]
	o = stats.median(data)
	assert math.alike(o, 3.145)
	data = [7.88, 12.0, 54.83, 76.122]
	o = stats.median(data)
	assert math.alike(o, 33.415)

	// Odd
	data = [2.7, 4.45, 5.9, 10.0, 22]
	o = stats.median(data)
	assert math.alike(o, 5.9)
	data = [-3.0, 1.89, 4.4, 9, 67.31]
	o = stats.median(data)
	assert math.alike(o, 4.4)
	data = [7.88, 3.3, 12.0, 54.83, 76.122]
	o = stats.median(data)
	assert math.alike(o, 12.0)

	// test for int, i64, f32 array
	assert stats.median[int](int_sample[..3]) == 2
	assert stats.median[i64](i64_sample[..3]) == 2
	o = stats.median[f32](odd_numbers_f32)
	assert math.alike(o, 4)
}

fn test_median_numeric_limits() {
	tiny := f64(5e-324)
	assert stats.median([tiny, tiny]) == tiny
	assert stats.median([math.max_f64, math.max_f64]) == math.max_f64
	assert stats.median([-math.max_f64, -math.max_f64]) == -math.max_f64
	assert stats.median([f32(math.max_f32), f32(math.max_f32)]) == f32(math.max_f32)

	assert stats.median([i64(max_i64), max_i64]) == max_i64
	assert stats.median([i64(min_i64), min_i64]) == min_i64
	assert stats.median([u64(max_u64 - 1), max_u64]) == max_u64 - 1
	assert stats.median([i64(min_i64), max_i64]) == 0
	assert stats.median([-4, 1]) == -1
	assert stats.median([-1, 4]) == 1
}

fn test_mode() {
	// Tests were also verified on Wolfram Alpha
	mut data := [2.7, 2.7, 4.45, 5.9, 10.0]
	mut o := stats.mode(data)
	assert math.alike(o, 2.7)
	data = [-3.0, 1.89, 1.89, 1.89, 9, 4.4, 4.4, 9, 67.31]
	o = stats.mode(data)
	assert math.alike(o, 1.89)
	// Testing greedy nature
	data = [2.0, 4.0, 2.0, 4.0]
	o = stats.mode(data)
	assert math.alike(o, 2.0)

	// test for int, i64, f32 array
	assert stats.mode[int](int_sample) == 1
	assert stats.mode[i64](i64_sample) == 1
	o = stats.mode[f32](f32_sample)
	assert math.alike(o, 3)
}

fn test_mode_large_integer_input_preserves_first_occurrence() {
	first := max_u64
	mut data := [first, u64(7), 7]
	for i in 100 .. 356 {
		data << u64(i)
	}
	data << first
	assert stats.mode(data) == first
	data << u64(7)
	assert stats.mode(data) == 7
}

type ModeBucket = int

fn (a ModeBucket) == (b ModeBucket) bool {
	return int(a) % 10 == int(b) % 10
}

fn test_mode_integer_alias_preserves_custom_equality() {
	data := []ModeBucket{len: 256, init: if index == 0 {
		ModeBucket(12)
	} else if index < 130 {
		ModeBucket(22)
	} else {
		ModeBucket(7)
	}}
	assert int(stats.mode(data)) == 12
}

fn test_rms() {
	// Tests were also verified on Wolfram Alpha
	mut o := stats.rms(positive_sample)
	assert math.alike(o, 6.362045661577729)
	o = stats.rms(mixed_sign_sample)
	assert math.alike(o, 33.77339263384714)
	o = stats.rms(wide_range_sample)
	assert math.alike(o, 47.45256100570337)

	// test for int, i64, f32 array
	assert stats.rms[int](int_sample) == 1
	assert stats.rms[i64](i64_sample) == 1
	o = stats.rms[f32](f32_sample)
	assert math.alike(o, 4.312771797180176)
}

fn test_rms_at_float_limits() {
	for magnitude in [math.max_f64, math.smallest_non_zero_f64]! {
		assert stats.rms([magnitude, -magnitude]) == magnitude
	}
	for magnitude in [f32(math.max_f32), f32(math.smallest_non_zero_f32)]! {
		assert stats.rms([magnitude, -magnitude]) == magnitude
	}
	for magnitude in [1e200, 1e-200]! {
		result := stats.rms([0.0, 3.0 * magnitude, -4.0 * magnitude])
		assert math.abs(result / magnitude - math.sqrt(25.0 / 3.0)) < 1e-14
	}
}

fn test_rms_nonfinite_values() {
	assert math.is_inf(stats.rms([1.0, math.inf(-1)]), 1)
	assert math.is_nan(stats.rms([math.inf(1), math.nan()]))
	assert math.is_nan(stats.rms([math.nan(), math.inf(1)]))
}

fn test_population_variance() {
	// Tests were also verified on Wolfram Alpha
	mut o := stats.population_variance(positive_sample)
	assert math.alike(o, 7.269218749999999)
	o = stats.population_variance(mixed_sign_sample)
	assert math.alike(o, 829.119550)
	o = stats.population_variance(wide_range_sample)
	assert math.alike(o, 829.852282)

	// test for int, i64, f32 array
	assert stats.population_variance[int](int_sample) == 1
	assert stats.population_variance[i64](i64_sample) == 1
	o = stats.population_variance[f32](f32_sample)
	assert math.alike(o, 4.159999847412109)
}

fn test_sample_variance() {
	// Tests were also verified on Wolfram Alpha
	mut o := stats.sample_variance(positive_sample)
	assert math.alike(o, 9.692291666666666)
	o = stats.sample_variance(mixed_sign_sample)
	assert math.alike(o, 1105.4927333333333)
	o = stats.sample_variance(wide_range_sample)
	assert math.alike(o, 1106.4697093333332)

	// test for int, i64, f32 array
	assert stats.sample_variance[int](int_sample) == 1
	assert stats.sample_variance[i64](i64_sample) == 1
	o = stats.sample_variance[f32](f32_sample)
	assert math.alike(o, 5.199999809265137)
}

fn test_population_stddev() {
	// Tests were also verified on Wolfram Alpha
	mut o := stats.population_stddev(positive_sample)
	assert math.alike(o, 2.6961488738569312)
	o = stats.population_stddev(mixed_sign_sample)
	assert math.alike(o, 28.794436094495754)
	o = stats.population_stddev(wide_range_sample)
	assert math.alike(o, 28.80715678438259)

	// test for int, i64, f32 array
	assert stats.population_stddev[int](int_sample) == 1
	assert stats.population_stddev[i64](i64_sample) == 1
	o = stats.population_stddev[f32](f32_sample)
	assert math.alike(o, 2.0396077632904053)
}

fn test_sample_stddev() {
	// Tests were also verified on Wolfram Alpha
	mut o := stats.sample_stddev(positive_sample)
	assert math.alike(o, 3.1132445561932114)
	o = stats.sample_stddev(mixed_sign_sample)
	assert math.alike(o, 33.2489508606412)
	o = stats.sample_stddev(wide_range_sample)
	assert math.alike(o, 33.26363944810208)

	// test for int, i64, f32 array
	assert stats.sample_stddev[int](int_sample) == 1
	assert stats.sample_stddev[i64](i64_sample) == 1
	o = stats.sample_stddev[f32](f32_sample)
	assert math.alike(o, 2.280350923538208)
}

fn test_absdev() {
	// Tests were also verified on Wolfram Alpha
	mut o := stats.absdev(positive_sample)
	assert o == 2.1875
	assert math.alike(o, 2.1875)
	o = stats.absdev(mixed_sign_sample)
	assert o == 24.830000000000002
	assert math.alike(o, 24.830000000000002)
	o = stats.absdev(wide_range_sample)
	assert o == 27.768
	assert math.alike(o, 27.768)

	// test for int, i64, f32 array
	assert stats.absdev[int](int_sample) == 0
	assert stats.absdev[i64](i64_sample) == 0
	o = stats.absdev[f32](f32_sample)
	assert math.alike(o, 1.7599999904632568)
}

fn test_tss() {
	mut o := stats.tss(positive_sample)
	assert math.alike(o, 29.076874999999998)
	o = stats.tss(mixed_sign_sample)
	assert math.alike(o, 3316.4782)
	o = stats.tss(wide_range_sample)
	assert math.alike(o, 3319.409128)

	// test for int, i64, f32 array
	assert stats.tss[int](int_sample) == 5
	assert stats.tss[i64](i64_sample) == 5
	o = stats.tss[f32](f32_sample)
	assert math.alike(o, 20.799999237060547)
}

fn test_min() {
	// Tests were also verified on Wolfram Alpha
	mut o := stats.min(positive_sample)
	assert math.alike(o, 2.7)
	o = stats.min(mixed_sign_sample)
	assert math.alike(o, -3.0)
	o = stats.min(wide_range_sample)
	assert math.alike(o, 7.88)

	// test for int, i64, f32 array
	assert stats.min[int](int_sample) == 1
	assert stats.min[i64](i64_sample) == 1
	o = stats.min[f32](f32_sample)
	assert math.alike(o, 1.0)
}

fn test_max() {
	// Tests were also verified on Wolfram Alpha
	mut o := stats.max(positive_sample)
	assert math.alike(o, 10.0)
	o = stats.max(mixed_sign_sample)
	assert math.alike(o, 67.31)
	o = stats.max(wide_range_sample)
	assert math.alike(o, 76.122)

	// test for int, i64, f32 array
	assert stats.max[int](int_sample) == 3
	assert stats.max[i64](i64_sample) == 3
	o = stats.max[f32](f32_sample)
	assert math.alike(o, 7.0)
}

fn test_minmax() {
	// Tests were also verified on Wolfram Alpha
	mut o_min, mut o_max := stats.minmax(positive_sample)
	assert o_min == 2.7 && o_max == 10.0
	o_min, o_max = stats.minmax(mixed_sign_sample)
	assert o_min == -3.0 && o_max == 67.31
	o_min, o_max = stats.minmax(wide_range_sample)
	assert o_min == 7.88 && o_max == 76.122

	// test for int, i64, f32 array
	o_min_int, o_max_int := stats.minmax[int](int_sample)
	assert o_min_int == 1 && o_max_int == 3
	o_min_i64, o_max_i64 := stats.minmax[i64](i64_sample)
	assert o_min_i64 == i64(1) && o_max_i64 == 3
	o_min_f32, o_max_f32 := stats.minmax[f32](f32_sample)
	assert o_min_f32 == f32(1.0) && o_max_f32 == 7
}

fn test_min_index() {
	// Tests were also verified on Wolfram Alpha
	mut o := stats.min_index(positive_sample)
	assert o == 3
	o = stats.min_index(mixed_sign_sample)
	assert o == 0
	o = stats.min_index(wide_range_sample)
	assert o == 1

	// test for int, i64, f32 array
	assert stats.min_index[int](int_sample) == 0
	assert stats.min_index[i64](i64_sample) == 0
	assert stats.min_index[f32](f32_sample) == 0
}

fn test_max_index() {
	// Tests were also verified on Wolfram Alpha
	mut o := stats.max_index(positive_sample)
	assert o == 0
	o = stats.max_index(mixed_sign_sample)
	assert o == 1
	o = stats.max_index(wide_range_sample)
	assert o == 2

	// test for int, i64, f32 array
	assert stats.max_index[int](int_sample) == 2
	assert stats.max_index[i64](i64_sample) == 2
	assert stats.max_index[f32](f32_sample) == 3
}

fn test_minmax_index() {
	// Tests were also verified on Wolfram Alpha
	mut o_min, mut o_max := stats.minmax_index(positive_sample)
	assert o_min == 3 && o_max == 0
	o_min, o_max = stats.minmax_index(mixed_sign_sample)
	assert o_min == 0 && o_max == 1
	o_min, o_max = stats.minmax_index(wide_range_sample)
	assert o_min == 1 && o_max == 2

	// test for int, i64, f32 array
	o_min, o_max = stats.minmax_index[int](int_sample)
	assert o_min == 0 && o_max == 2
	o_min, o_max = stats.minmax_index[i64](i64_sample)
	assert o_min == 0 && o_max == 2
	o_min, o_max = stats.minmax_index[f32](f32_sample)
	assert o_min == 0 && o_max == 3
}

fn test_range() {
	// Tests were also verified on Wolfram Alpha
	mut o := stats.range(positive_sample)
	assert math.alike(o, 7.3)
	o = stats.range(mixed_sign_sample)
	assert math.alike(o, 70.31)
	o = stats.range(wide_range_sample)
	assert math.alike(o, 68.242)

	// test for int, i64, f32 array
	assert stats.range[int](int_sample) == 2
	assert stats.range[i64](i64_sample) == 2
	assert stats.range[f32](f32_sample) == 6.0
}

fn test_covariance() {
	mut data1 := [5.0, 14.45, -15.9, 22.7]
	mut o := stats.covariance(positive_sample, data1)
	assert math.alike(o, -17.37078125)
	data1 = [5.0, 77.31, 44.4, 11.89]
	o = stats.covariance(mixed_sign_sample, data1)
	assert math.alike(o, 740.06955)
	data1 = [2.0, 5.88, 7.122, 5.83]
	o = stats.covariance(wide_range_sample, data1)
	assert math.alike(o, 36.650282000000004)

	// test for int, i64, f32 array
	data1_int := [11, 22, 33, 11]
	o_int := stats.covariance[int](int_sample, data1_int)
	assert o_int == 8
	data1_i64 := [i64(11), 22, 33, 11]
	o_i64 := stats.covariance[i64](i64_sample, data1_i64)
	assert o_i64 == 8
	data0_f32 := [f32(1.0), 2, 3, 1]
	data1_f32 := [f32(11.0), 22, 33, 11]
	o_f32 := stats.covariance[f32](data0_f32, data1_f32)
	assert math.alike(o_f32, 7.562500476837158)
}

fn test_covariance_ignores_unpaired_observations() {
	x := [1.0, 3.0]
	y := [2.0, 6.0]
	assert stats.covariance(x, y) == 2.0
	assert stats.covariance([1.0, 3.0, 1e20], y) == 2.0
	assert stats.covariance(x, [2.0, 6.0, -1e20]) == 2.0
	assert stats.covariance([]f64{}, y) == 0.0
	assert stats.covariance(x, []f64{}) == 0.0
}

fn test_lag1_autocorrelation() {
	// Adjacent deviations have product sum 1.25, and all squared deviations sum to 5.
	assert stats.lag1_autocorrelation([1.0, 2, 3, 4]) == 0.25
	assert stats.lag1_autocorrelation_mean([4.0, 3, 2, 1], 2.5) == 0.25
	mut o := stats.lag1_autocorrelation(positive_sample)
	mut e := 0.0
	assert math.alike(o, -0.2119650495453862)
	o = stats.lag1_autocorrelation(mixed_sign_sample)
	assert math.alike(o, -0.4446445630186865)
	o = stats.lag1_autocorrelation(wide_range_sample)
	e = 0.0839697455938309
	assert math.alike(o, e), diff(o, e)

	// test for int, i64, f32 array
	assert stats.lag1_autocorrelation[int](int_sample) == 0
	assert stats.lag1_autocorrelation[i64](i64_sample) == 0
	o = stats.lag1_autocorrelation[f32](f32_sample)
	assert math.abs(o - 8.0 / 65.0) < 1e-7
}

fn diff(actual f64, expected f64) string {
	return '\n  actual:${actual:40.35f}\nexpected:${expected:40.35f}\n    diff:${actual - expected:40.35f}'
}

fn test_kurtosis() {
	mut o := stats.kurtosis(positive_sample)
	mut e := -1.0443212849233845
	assert math.close(o, e), diff(o, e)
	o = stats.kurtosis(mixed_sign_sample)
	e = -0.6884953374814851
	assert math.close(o, e), diff(o, e)
	o = stats.kurtosis(wide_range_sample)
	assert math.alike(o, -1.7323772836921467)

	// test for int, i64, f32 array
	assert stats.kurtosis[int](int_sample) == 1
	assert stats.kurtosis[i64](i64_sample) == 1
	o = stats.kurtosis[f32](f32_sample)
	e = -1.044378399848938
	assert math.alike(o, e), diff(o, e)
}

fn test_skew() {
	mut o := stats.skew(positive_sample)
	mut e := 0.5754021106320453
	assert math.veryclose(o, e), diff(o, e)
	o = stats.skew(mixed_sign_sample)
	e = 1.1248733711136492
	assert math.veryclose(o, e), diff(o, e)
	o = stats.skew(wide_range_sample)
	e = 0.19007911706827735
	assert math.alike(o, e), diff(o, e)

	// test for int, i64, f32 array
	assert stats.skew[int](int_sample) == 2
	assert stats.skew[i64](i64_sample) == 2
	o = stats.skew[f32](f32_sample)
	e = 0.27154541015625
	assert math.alike(o, e), diff(o, e)
}

fn test_quantile() {
	// Assumes sorted array

	mut data := [2.7, 4.45, 5.9, 10.0]
	mut o := stats.quantile(data, 0.1)!
	assert math.alike(o, 3.225)
	data = [-3.0, 1.89, 4.4, 67.31]
	o = stats.quantile(data, 0.2)!
	assert math.alike(o, -0.06599999999999961)
	data = [7.88, 12.0, 54.83, 76.122]
	o = stats.quantile(data, 0.3)!
	assert math.alike(o, 11.588)

	stats.quantile(data, -0.3) or { assert err.msg() == 'index out of range' }

	stats.quantile(data, 2) or { assert err.msg() == 'index out of range' }

	// test for int, i64, f32 array
	assert stats.quantile[int](int_sample[..3], 1)! == 3
	assert stats.quantile[i64](i64_sample[..3], 1)! == 3
	o = stats.quantile[f32](odd_numbers_f32, 0.22)!
	assert math.alike(o, 2.319999933242798)
}

fn test_quantile_rejects_invalid_fractions() {
	data := [10.0, 20.0]
	for f in [-0.1, 1.1, math.nan(), math.inf(-1), math.inf(1)]! {
		if value := stats.quantile(data, f) {
			assert false, 'expected an error for fraction ${f}, got ${value}'
		} else {
			assert err.msg() == 'index out of range'
		}
	}
	assert stats.quantile(data, 0.0)! == 10.0
	assert stats.quantile(data, 1.0)! == 20.0
}

fn test_passing_empty() {
	data := []f64{}
	assert stats.freq(data, 0) == 0
	assert stats.mean(data) == 0
	assert stats.geometric_mean(data) == 0
	assert stats.harmonic_mean(data) == 0
	assert stats.median(data) == 0
	assert stats.mode(data) == 0
	assert stats.rms(data) == 0
	assert stats.population_variance(data) == 0
	assert stats.sample_variance(data) == 0
	assert stats.population_stddev(data) == 0
	assert stats.sample_stddev(data) == 0
	assert stats.absdev(data) == 0
	assert stats.min(data) == 0
	assert stats.max(data) == 0
	o_min, o_max := stats.minmax(data)
	assert [o_min, o_max] == [f64(0), 0]
	assert stats.min_index(data) == 0
	assert stats.max_index(data) == 0
	o_min_index, o_max_index := stats.minmax_index(data)
	assert [o_min_index, o_max_index] == [0, 0]
	assert stats.range(data) == 0
	assert stats.covariance(data, data) == 0
	assert stats.lag1_autocorrelation(data) == 0
	assert stats.kurtosis(data) == 0
	assert stats.skew(data) == 0
	assert stats.quantile(data, 0)! == 0
}

fn test_passing_one() {
	data := [100.0]
	assert stats.freq(data, 100.0) == 1
	assert stats.mean(data) == 100.0
	assert stats.geometric_mean(data) == 100.0
	assert stats.harmonic_mean(data) == 100.0
	assert stats.median(data) == 100.0
	assert stats.mode(data) == 100.0
	assert stats.rms(data) == 100.0
	assert stats.population_variance(data) == 0.0
	assert math.is_nan(stats.sample_variance(data))
	assert stats.population_stddev(data) == 0.0
	assert math.is_nan(stats.sample_stddev(data))
	assert stats.absdev(data) == 0.0
	assert stats.min(data) == 100.0
	assert stats.max(data) == 100.0
	o_min, o_max := stats.minmax(data)
	assert [o_min, o_max] == [f64(100), 100]
	assert stats.min_index(data) == 0
	assert stats.max_index(data) == 0
	o_min_index, o_max_index := stats.minmax_index(data)
	assert [o_min_index, o_max_index] == [0, 0]
	assert stats.range(data) == 0
	assert stats.covariance(data, data) == 0
	assert math.is_nan(stats.lag1_autocorrelation(data))
	assert math.is_nan(stats.kurtosis(data))
	assert math.is_nan(stats.skew(data))
	assert stats.quantile(data, 0)! == 100
}

const nums = [f64(1.0), 2.0, 3.0, 4.0, 5.0]

fn test_variance_mean_variants_match_the_short_forms() {
	m := stats.mean[f64](nums)
	assert stats.population_variance_mean[f64](nums, m) == stats.population_variance[f64](nums)
	assert stats.sample_variance_mean[f64](nums, m) == stats.sample_variance[f64](nums)
}

fn test_stddev_mean_variants_match_the_short_forms() {
	m := stats.mean[f64](nums)
	assert stats.population_stddev_mean[f64](nums, m) == stats.population_stddev[f64](nums)
	assert stats.sample_stddev_mean[f64](nums, m) == stats.sample_stddev[f64](nums)
}

fn test_absdev_and_tss_mean_variants_match_the_short_forms() {
	m := stats.mean[f64](nums)
	assert stats.absdev_mean[f64](nums, m) == stats.absdev[f64](nums)
	assert stats.tss_mean[f64](nums, m) == stats.tss[f64](nums)
}

fn test_covariance_mean_variant_matches_the_short_form() {
	xs := [f64(1.0), 2.0, 3.0]
	ys := [f64(2.0), 4.0, 6.0]
	assert stats.covariance_mean[f64](xs, ys, stats.mean[f64](xs), stats.mean[f64](ys)) == stats.covariance[f64](xs, ys)
}

fn test_lag1_autocorrelation_mean_variant_matches_the_short_form() {
	m := stats.mean[f64](nums)
	assert stats.lag1_autocorrelation_mean[f64](nums, m) == stats.lag1_autocorrelation[f64](nums)
}

fn test_kurtosis_and_skew_mean_stddev_variants_match_the_short_forms() {
	m := stats.mean[f64](nums)
	sd := stats.population_stddev[f64](nums)
	assert stats.kurtosis_mean_stddev[f64](nums, m, sd) == stats.kurtosis[f64](nums)
	assert stats.skew_mean_stddev[f64](nums, m, sd) == stats.skew[f64](nums)
}

fn test_mean_variants_reference_values() {
	m := stats.mean[f64](nums)
	assert m == 3.0
	assert stats.population_variance[f64](nums) == 2.0
	assert stats.sample_variance[f64](nums) == 2.5
	assert stats.population_stddev[f64](nums) == math.sqrt(2.0)
	assert stats.sample_stddev[f64](nums) == 1.5811388300841898
	assert stats.absdev[f64](nums) == 1.2
	assert stats.tss[f64](nums) == 10.0
}

fn test_mean_variants_sample_is_n_over_n_minus_one_times_population() {
	n := f64(nums.len)
	pv := stats.population_variance[f64](nums)
	assert math.abs(stats.sample_variance[f64](nums) - pv * n / (n - 1)) < 1e-12
	assert math.abs(stats.sample_stddev[f64](nums) - math.sqrt(pv * n / (n - 1))) < 1e-12
}

fn test_mean_variants_on_empty_input() {
	empty := []f64{}
	assert stats.population_variance_mean[f64](empty, 0.0) == 0.0
	assert stats.sample_variance_mean[f64](empty, 0.0) == 0.0
	assert stats.population_stddev_mean[f64](empty, 0.0) == 0.0
	assert stats.sample_stddev_mean[f64](empty, 0.0) == 0.0
	assert stats.absdev_mean[f64](empty, 0.0) == 0.0
	assert stats.tss_mean[f64](empty, 0.0) == 0.0
}

// NOTE: sample variance divides by n-1, so a single sample gives 0/0 == nan.
// This is the current behaviour, asserted rather than corrected.
fn test_mean_variants_single_sample_is_nan() {
	assert stats.sample_variance_mean[f64]([f64(7.0)], 7.0) != stats.sample_variance_mean[f64]([f64(7.0)],
		7.0)
	assert stats.population_variance_mean[f64]([f64(7.0)], 7.0) == 0.0
}

fn test_correlation() {
	assert math.abs(correlation([1.0, 2.0, 3.0], [2.0, 4.0, 6.0]) - 1.0) < 1e-15
	assert math.abs(correlation([1.0, 2.0, 3.0], [6.0, 4.0, 2.0]) + 1.0) < 1e-15
	assert correlation([1.0, 2.0, 3.0], [1.0, 1.0, 1.0]) != correlation([1.0, 2.0, 3.0],
		[1.0, 1.0, 1.0]), 'zero variance is nan'
	assert math.abs(correlation([1.0, 2.0, 3.0, 4.0], [2.0, 1.0, 4.0, 3.0]) - 0.6) < 1e-12
}

fn test_linear_regression() {
	lr := linear_regression([1.0, 2.0, 3.0, 4.0], [3.0, 5.0, 7.0, 9.0])!
	assert lr.slope == 2.0
	assert lr.intercept == 1.0
	assert lr.predict(5.0) == 11.0
	lr2 := linear_regression([1.0, 1.0], [2.0, 3.0]) or {
		assert err.msg().contains('slope is undefined')
		return
	}
	assert false, 'identical x must error'
}

fn test_quantiles() {
	q := quantiles([1.0, 2.0, 3.0, 4.0], 4)!
	assert q.len == 3
	assert q[0] == 1.75
	assert q[1] == 2.5
	assert q[2] == 3.25
	quartiles := quantiles([1.0, 2.0, 3.0], 2)!
	assert quartiles == [2.0]
	quantiles([1.0], 4) or {
		assert err.msg().contains('at least 2 data points')
		return
	}
	assert false, 'too few points must error'
}

fn test_multimode() {
	assert multimode([1, 1, 2, 2, 3]) == [1, 2]
	assert multimode(['a', 'b', 'a', 'b', 'c']) == ['a', 'b']
	assert multimode([5]) == [5]
	assert multimode([]int{}).len == 0
}

fn test_normal_dist() {
	nd := new_normal_dist(0.0, 1.0)!
	assert nd.pdf(0.0) == 0.3989422804014327
	assert nd.cdf(0.0) == 0.5
	assert math.abs(nd.cdf(1.959963984540054) - 0.975) < 1e-15
	assert math.abs(nd.inv_cdf(0.975)! - 1.959963984540054) < 1e-12
	assert nd.inv_cdf(0.5)! == 0.0
	nd2 := new_normal_dist(10.0, 2.0)!
	assert nd2.cdf(10.0) == 0.5
	assert nd2.inv_cdf(0.5)! == 10.0
	nd.inv_cdf(0.0) or {
		assert err.msg().contains('inv_cdf needs 0 < p < 1')
		return
	}
	assert false, 'p out of range must error'
}

fn test_stats_integer_samples_and_centered_offsets() {
	assert math.abs(correlation([1, 2, 3], [2, 4, 6]) - 1.0) < 1e-15
	assert math.is_nan(correlation([]int{}, []int{}))
	assert math.is_nan(correlation([1, 1], [2, 3]))
	lr := linear_regression([1, 2, 3], [1, 2, 2])!
	assert math.abs(lr.slope - 0.5) < 1e-15
	assert math.abs(lr.intercept - (2.0 / 3.0)) < 1e-15
	assert math.abs(lr.predict(4) - (8.0 / 3.0)) < 1e-15
	shifted := linear_regression([1e12, 1e12 + 1, 1e12 + 2], [1.0, 3.0, 5.0])!
	assert shifted.slope == 2.0
	assert shifted.intercept == 1.0 - 2e12
	assert shifted.predict(1e12 + 3) == 7.0
	assert math.abs(correlation([1e12, 1e12 + 1, 1e12 + 2], [1.0, 3.0, 5.0]) - 1.0) < 1e-15
	assert quantiles([1, 2, 3, 4], 4)! == [1.75, 2.5, 3.25]
	assert quantiles([1, 2], 1)! == []f64{}
}

fn test_multimode_uses_value_equality_and_first_seen_order() {
	a := 1.00000000001
	b := 1.00000000002
	assert a != b
	assert multimode([a, b, b]) == [b]
	assert multimode([3, 1, 3, 1, 2]) == [3, 1]
	assert multimode([0.0, -0.0, 1.0]) == [0.0]
	assert multimode(['b', 'a', 'b', 'a']) == ['b', 'a']
}

fn test_normal_dist_invalid_and_extreme_tail_inputs() {
	for std in [-1.0, math.nan(), math.inf(1)]! {
		if _ := new_normal_dist(0.0, std) {
			assert false
		} else {
			assert err.msg().contains('finite mean')
		}
	}
	if _ := new_normal_dist(math.nan(), 1.0) {
		assert false
	} else {
		assert err.msg().contains('finite mean')
	}
	nd := new_normal_dist(0.0, 1.0)!
	if _ := nd.inv_cdf(math.nan()) {
		assert false
	} else {
		assert err.msg().contains('0 < p < 1')
	}
	tail := nd.inv_cdf(1e-300)!
	assert !math.is_nan(tail) && !math.is_inf(tail, 0)
	assert tail < -37.0 && tail > -37.1
	assert nd.cdf(-10.0) > 0.0
	assert math.abs(nd.cdf(-10.0) / 7.61985302416047e-24 - 1.0) < 1e-13
	point := new_normal_dist(5.0, 0.0)!
	assert point.inv_cdf(0.1)! == 5.0
	assert point.pdf(5.0) == math.inf(1)
	assert point.cdf(4.0) == 0.0 && point.cdf(5.0) == 1.0
	assert math.is_nan(point.pdf(math.nan()))
	assert math.is_nan(point.cdf(math.nan()))
}

fn test_correlation_avoids_square_overflow_and_underflow() {
	assert math.abs(correlation([1e200, 2e200, 3e200], [2e200, 4e200, 6e200]) - 1.0) < 1e-15
	assert math.abs(correlation([1e-200, 2e-200, 3e-200], [2e-200, 4e-200, 6e-200]) - 1.0) < 1e-15
	assert math.abs(correlation([-math.max_f64, math.max_f64], [-1.0, 1.0]) - 1.0) < 1e-15
	huge := linear_regression([1e200, 2e200, 3e200], [2e200, 4e200, 6e200])!
	assert math.abs(huge.slope - 2.0) < 1e-15
	assert math.abs(huge.predict(4e200) / 8e200 - 1.0) < 1e-15
}

fn test_normal_dist_finite_parameter_overflow_and_density_underflow() {
	wide := new_normal_dist(0.0, math.max_f64)!
	assert math.abs(wide.cdf(math.max_f64) - 0.8413447460685429) < 1e-15
	assert wide.cdf(math.inf(1)) == 1.0
	assert wide.cdf(math.inf(-1)) == 0.0
	assert wide.pdf(0.0) > 0.0
	assert math.abs(wide.pdf(0.0) * math.max_f64 - 0.3989422804014327) < 1e-14
	assert math.abs(wide.pdf(math.max_f64) * math.max_f64 - 0.24197072451914337) < 1e-14
	opposite := new_normal_dist(-math.max_f64, math.max_f64)!
	assert math.abs(opposite.cdf(math.max_f64) - 0.9772498680518208) < 1e-15
	inverse := opposite.inv_cdf(0.975)!
	assert !math.is_inf(inverse, 0) && !math.is_nan(inverse)
	assert math.abs(inverse / math.max_f64 - 0.959963984540054) < 1e-13
	tiny := new_normal_dist(0.0, 1e-300)!
	assert tiny.pdf(3.86e-299) > 0.0
	assert math.abs(tiny.pdf(3.86e-299) / 1.1487008370544425e-24 - 1.0) < 1e-12
	assert tiny.pdf(4e-299) > 0.0
	assert math.abs(tiny.pdf(4e-299) / 1.4632702508383032e-48 - 1.0) < 1e-12
}
