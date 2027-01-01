module stats

import math

// freq calculates the Measure of Occurrence
// Frequency of a given number
// Based on
// https://www.mathsisfun.com/data/frequency-distribution.html
pub fn freq[T](data []T, val T) int {
	if data.len == 0 {
		return 0
	}
	mut count := 0
	for v in data {
		if v == val {
			count++
		}
	}
	return count
}

// mean calculates the average
// of the given input array, sum(data)/data.len
// Based on
// https://www.mathsisfun.com/data/central-measures.html
pub fn mean[T](data []T) T {
	if data.len == 0 {
		return T(0)
	}
	mut sum := T(0)
	for v in data {
		sum += v
	}
	return T(sum / data.len)
}

// geometric_mean calculates the central tendency
// of the given input array, product(data)**1/data.len
// Based on
// https://www.mathsisfun.com/numbers/geometric-mean.html
pub fn geometric_mean[T](data []T) T {
	if data.len == 0 {
		return T(0)
	}
	if data.len == 1 {
		return data[0]
	}
	mut mantissa := f64(1.0)
	mut exp_sum := i64(0)
	mut has_zero := false
	mut has_inf := false
	mut has_nan := false
	mut neg_count := 0
	for v in data {
		val := f64(v)
		if math.is_nan(val) {
			has_nan = true
		} else if val == 0 {
			has_zero = true
		} else if math.is_inf(val, 0) {
			has_inf = true
			if val < 0 {
				neg_count++
			}
		} else {
			abs_val := if val < 0 {
				neg_count++
				-val
			} else {
				val
			}
			m, e := math.frexp(abs_val)
			mantissa *= m
			exp_sum += i64(e)
			if mantissa < 0.5 {
				mantissa *= 2.0
				exp_sum--
			}
		}
	}
	if has_nan || (has_zero && has_inf) {
		return T(math.nan())
	}
	if has_zero {
		return T(0)
	}
	if has_inf {
		if neg_count % 2 == 1 {
			return T(math.pow(math.inf(-1), f64(1.0) / data.len))
		}
		return T(math.inf(1))
	}
	if neg_count % 2 == 1 {
		return T(math.nan())
	}
	n := f64(data.len)
	q := exp_sum / i64(data.len)
	r := exp_sum % i64(data.len)
	return T(math.ldexp(math.pow(mantissa, 1.0 / n) * math.pow(2.0, f64(r) / n), int(q)))
}

// harmonic_mean calculates the reciprocal of the average of reciprocals
// of the given input array. It scales positive floating-point inputs if
// the reciprocal sum or the mean overflows.
// Based on
// https://www.mathsisfun.com/numbers/harmonic-mean.html
pub fn harmonic_mean[T](data []T) T {
	if data.len == 0 {
		return T(0)
	}
	$if T is f64 {
		mut sum := f64(0)
		for v in data {
			sum += f64(1.0) / v
		}
		result := f64(data.len) / sum
		$if T !is $alias {
			if math.is_inf(sum, 1) || math.is_inf(result, 1) {
				return scaled_positive_harmonic_mean(data, result)
			}
		}
		return result
	} $else {
		// use f32 for f32/int/...
		mut sum := f32(0)
		for v in data {
			sum += f32(1.0) / f32(v)
		}
		result := f32(data.len) / sum
		$if T is f32 && T !is $alias {
			if math.is_inf(sum, 1) || math.is_inf(result, 1) {
				return scaled_positive_harmonic_mean(data, result)
			}
		}
		return T(result)
	}
}

fn scaled_positive_harmonic_mean[T](data []T, fallback T) T {
	mut smallest := f64(data[0])
	mut largest := smallest
	for raw in data {
		value := f64(raw)
		if value <= 0 || !math.is_finite(value) {
			return fallback
		}
		smallest = math.min(smallest, value)
		largest = math.max(largest, value)
	}
	mut sum := f64(0)
	for raw in data {
		sum += smallest / f64(raw)
	}
	// Roundoff can cause the computed mean to exceed the largest input.
	return T(math.min(largest, smallest * (f64(data.len) / sum)))
}

// median returns the middle value of a sorted array or the average of its two middle values.
// For integer inputs, the average is rounded toward zero.
// Based on
// https://www.mathsisfun.com/data/central-measures.html
pub fn median[T](sorted_data []T) T {
	if sorted_data.len == 0 {
		return T(0)
	}
	mid := sorted_data.len / 2
	if sorted_data.len % 2 == 1 {
		return sorted_data[mid]
	}

	lower := sorted_data[mid - 1]
	upper := sorted_data[mid]
	$if T is $int {
		if lower < T(0) && upper >= T(0) {
			// Opposite signs allow adding first to round the final result toward zero.
			return (lower + upper) / T(2)
		}
		return lower / T(2) + upper / T(2) + (lower % T(2) + upper % T(2)) / T(2)
	} $else {
		sum := lower + upper
		$if T is $float {
			if math.is_inf(f64(sum), 0) {
				return lower / T(2) + upper / T(2)
			}
		}
		return sum / T(2)
	}
}

// mode returns the most frequent value, taking the first occurrence if values tie.
// Based on
// https://www.mathsisfun.com/data/central-measures.html
pub fn mode[T](data []T) T {
	if data.len == 0 {
		return T(0)
	}
	$if !wasm32 {
		$if T is $int && T !is $alias {
			// Small inputs are cheaper to scan than to build a frequency map for.
			if data.len >= 256 {
				return mode_integer(data)
			}
		}
	}
	mut most_frequent := data[0]
	mut best_count := 0
	for value in data {
		count := freq(data, value)
		if count > best_count {
			most_frequent = value
			best_count = count
		}
	}
	return most_frequent
}

fn mode_integer[T](data []T) T {
	mut counts := map[T]int{}
	mut best_count := 0
	for value in data {
		count := counts[value] + 1
		counts[value] = count
		if count > best_count {
			best_count = count
		}
	}
	for value in data {
		if counts[value] == best_count {
			return value
		}
	}
	return data[0]
}

// rms returns the root mean square of the data. Empty data returns zero.
// Floating-point inputs are scaled before squaring to handle extreme magnitudes.
pub fn rms[T](data []T) T {
	if data.len == 0 {
		return T(0)
	}

	$if T is $float {
		mut scale := f64(0)
		for value in data {
			magnitude := math.abs(f64(value))
			if math.is_nan(magnitude) {
				return T(magnitude)
			}
			if magnitude > scale {
				scale = magnitude
			}
		}
		if scale == 0 || math.is_inf(scale, 1) {
			return T(scale)
		}
		mut sum := f64(0)
		for value in data {
			scaled := f64(value) / scale
			sum += scaled * scaled
		}
		return T(scale * math.sqrt(sum / data.len))
	} $else {
		// Preserve the conversion and rounding for integer inputs.
		mut sum := f32(0)
		for v in data {
			sum += math.powf(f32(v), 2)
		}
		return T(math.sqrtf(sum / data.len))
	}
}

// population_variance is the Measure of Dispersion / Spread
// of the given input array
// Based on
// https://www.mathsisfun.com/data/standard-deviation.html
@[inline]
pub fn population_variance[T](data []T) T {
	if data.len == 0 {
		return T(0)
	}
	data_mean := mean[T](data)
	return population_variance_mean[T](data, data_mean)
}

// population_variance_mean is the Measure of Dispersion / Spread
// of the given input array, with the provided mean
// Based on
// https://www.mathsisfun.com/data/standard-deviation.html
pub fn population_variance_mean[T](data []T, mean T) T {
	if data.len == 0 {
		return T(0)
	}

	mut sum := T(0)
	for v in data {
		sum += T((v - mean) * (v - mean))
	}
	return T(sum / data.len)
}

// sample_variance calculates the spread of dataset around the mean
// Based on
// https://www.mathsisfun.com/data/standard-deviation.html
@[inline]
pub fn sample_variance[T](data []T) T {
	if data.len == 0 {
		return T(0)
	}
	data_mean := mean[T](data)
	return sample_variance_mean[T](data, data_mean)
}

// sample_variance calculates the spread of dataset around the provided mean
// Based on
// https://www.mathsisfun.com/data/standard-deviation.html
pub fn sample_variance_mean[T](data []T, mean T) T {
	if data.len == 0 {
		return T(0)
	}
	mut sum := T(0)
	for v in data {
		sum += T((v - mean) * (v - mean))
	}
	return T(sum / (data.len - 1))
}

// population_stddev calculates how spread out the dataset is
// Based on
// https://www.mathsisfun.com/data/standard-deviation.html
@[inline]
pub fn population_stddev[T](data []T) T {
	if data.len == 0 {
		return T(0)
	}
	$if T is f64 {
		return math.sqrt(population_variance[T](data))
	} $else {
		return T(math.sqrtf(f32(population_variance[T](data))))
	}
}

// population_stddev_mean calculates how spread out the dataset is, with the provide mean
// Based on
// https://www.mathsisfun.com/data/standard-deviation.html
@[inline]
pub fn population_stddev_mean[T](data []T, mean T) T {
	if data.len == 0 {
		return T(0)
	}
	$if T is f64 {
		return math.sqrt(population_variance_mean[T](data, mean))
	} $else {
		return T(math.sqrtf(f32(population_variance_mean[T](data, mean))))
	}
}

// Measure of Dispersion / Spread
// Sample Standard Deviation of the given input array
// Based on
// https://www.mathsisfun.com/data/standard-deviation.html
@[inline]
pub fn sample_stddev[T](data []T) T {
	if data.len == 0 {
		return T(0)
	}
	$if T is f64 {
		return math.sqrt(sample_variance[T](data))
	} $else {
		return T(math.sqrtf(f32(sample_variance[T](data))))
	}
}

// Measure of Dispersion / Spread
// Sample Standard Deviation of the given input array
// Based on
// https://www.mathsisfun.com/data/standard-deviation.html
@[inline]
pub fn sample_stddev_mean[T](data []T, mean T) T {
	if data.len == 0 {
		return T(0)
	}
	$if T is f64 {
		return math.sqrt(sample_variance_mean[T](data, mean))
	} $else {
		return T(math.sqrtf(sample_variance_mean[T](data, mean)))
	}
}

// absdev calculates the average distance between each data point and the mean
// Based on
// https://en.wikipedia.org/wiki/Average_absolute_deviation
@[inline]
pub fn absdev[T](data []T) T {
	if data.len == 0 {
		return T(0)
	}
	data_mean := mean[T](data)
	return absdev_mean[T](data, data_mean)
}

// absdev_mean calculates the average distance between each data point and the provided mean
// Based on
// https://en.wikipedia.org/wiki/Average_absolute_deviation
pub fn absdev_mean[T](data []T, mean T) T {
	if data.len == 0 {
		return T(0)
	}
	mut sum := T(0)
	for v in data {
		sum += math.abs(v - mean)
	}
	return T(sum / data.len)
}

// tts, Sum of squares, calculates the sum over all squared differences between values and overall mean
@[inline]
pub fn tss[T](data []T) T {
	if data.len == 0 {
		return T(0)
	}
	data_mean := mean[T](data)
	return tss_mean[T](data, data_mean)
}

// tts_mean, Sum of squares, calculates the sum over all squared differences between values and the provided mean
pub fn tss_mean[T](data []T, mean T) T {
	if data.len == 0 {
		return T(0)
	}
	mut sum_sq := T(0)
	for v in data {
		sum_sq += T((v - mean) * (v - mean))
	}
	return sum_sq
}

// min finds the minimum value from the dataset
pub fn min[T](data []T) T {
	if data.len == 0 {
		return T(0)
	}
	mut lo := data[0]
	for v in data {
		if v < lo {
			lo = v
		}
	}
	return lo
}

// max finds the maximum value from the dataset
pub fn max[T](data []T) T {
	if data.len == 0 {
		return T(0)
	}
	mut hi := data[0]
	for v in data {
		if v > hi {
			hi = v
		}
	}
	return hi
}

// minmax finds the minimum and maximum value from the dataset
pub fn minmax[T](data []T) (T, T) {
	if data.len == 0 {
		return T(0), T(0)
	}
	mut hi := data[0]
	mut lo := data[0]
	for v in data[1..] {
		if v > hi {
			hi = v
		}
		if v < lo {
			lo = v
		}
	}
	return lo, hi
}

// min_index finds the first index of the minimum value
pub fn min_index[T](data []T) int {
	if data.len == 0 {
		return 0
	}
	mut lo := data[0]
	mut lo_idx := 0
	for i, v in data {
		if v < lo {
			lo = v
			lo_idx = i
		}
	}
	return lo_idx
}

// max_index finds the first index of the maximum value
pub fn max_index[T](data []T) int {
	if data.len == 0 {
		return 0
	}
	mut hi := data[0]
	mut hi_idx := 0
	for i, v in data {
		if v > hi {
			hi = v
			hi_idx = i
		}
	}
	return hi_idx
}

// minmax_index finds the first index of the minimum and maximum value
pub fn minmax_index[T](data []T) (int, int) {
	if data.len == 0 {
		return 0, 0
	}
	mut lo := data[0]
	mut hi := data[0]
	mut lo_idx := 0
	mut hi_idx := 0
	for i, v in data {
		if v < lo {
			lo = v
			lo_idx = i
		}
		if v > hi {
			hi = v
			hi_idx = i
		}
	}
	return lo_idx, hi_idx
}

// range calculates the difference between the min and max
// Range ( Maximum - Minimum ) of the given input array
// Based on
// https://www.mathsisfun.com/data/range.html
pub fn range[T](data []T) T {
	if data.len == 0 {
		return T(0)
	}
	lo, hi := minmax[T](data)
	return hi - lo
}

// covariance calculates the population covariance of paired observations.
// If the datasets differ in length, only the entries paired by index are used.
// It returns zero when there are no pairs.
@[inline]
pub fn covariance[T](data1 []T, data2 []T) T {
	count := math.min(data1.len, data2.len)
	paired1 := data1[..count]
	paired2 := data2[..count]
	return covariance_mean[T](paired1, paired2, mean[T](paired1), mean[T](paired2))
}

// covariance_mean computes the covariance of a dataset with means provided
// the recurrence relation
pub fn covariance_mean[T](data1 []T, data2 []T, mean1 T, mean2 T) T {
	n := int(math.min(data1.len, data2.len))
	if n == 0 {
		return T(0)
	}
	mut cov := T(0)
	for i in 0 .. n {
		delta1 := data1[i] - mean1
		delta2 := data2[i] - mean2
		cov += T((delta1 * delta2 - cov) / (T(i) + T(1)))
	}
	return cov
}

// lag1_autocorrelation computes the lag-one autocorrelation using the sample mean.
@[inline]
pub fn lag1_autocorrelation[T](data []T) T {
	data_mean := mean[T](data)
	return lag1_autocorrelation_mean[T](data, data_mean)
}

// lag1_autocorrelation_mean computes the lag-one autocorrelation using the supplied mean.
pub fn lag1_autocorrelation_mean[T](data []T, mean T) T {
	if data.len == 0 {
		return T(0)
	}
	mut q := T(0)
	first := data[0] - mean
	mut v := first * first
	for i := 1; i < data.len; i++ {
		delta0 := data[i - 1] - mean
		delta1 := data[i] - mean
		d01 := delta0 * delta1
		d11 := delta1 * delta1
		ti1 := T(i) + T(1)
		q += T((d01 - q) / ti1)
		v += T((d11 - v) / ti1)
	}
	return T(q / v)
}

// kurtosis calculates the measure of the 'tailedness' of the data by finding mean and standard of deviation
@[inline]
pub fn kurtosis[T](data []T) T {
	data_mean := mean[T](data)
	sd := population_stddev_mean[T](data, data_mean)
	return kurtosis_mean_stddev[T](data, data_mean, sd)
}

// kurtosis_mean_stddev calculates the measure of the 'tailedness' of the data
// using the fourth moment the deviations, normalized by the sd
pub fn kurtosis_mean_stddev[T](data []T, mean T, sd T) T {
	if data.len == 0 {
		return T(0)
	}
	mut avg := T(0) // find the fourth moment the deviations, normalized by the sd
	/*
	we use a recurrence relation to stably update a running value so
         * there aren't any large sums that can overflow
	*/
	for i, v in data {
		x := (v - mean) / sd
		x4 := x * x * x * x
		ti1 := (T(i) + T(1))
		avg += T((x4 - avg) / ti1)
	}
	return avg - T(3)
}

// skew calculates the mean and standard of deviation to find the skew from the data
@[inline]
pub fn skew[T](data []T) T {
	data_mean := mean[T](data)
	sd := population_stddev_mean[T](data, data_mean)
	return skew_mean_stddev[T](data, data_mean, sd)
}

// skew_mean_stddev calculates the skewness of data
pub fn skew_mean_stddev[T](data []T, mean T, sd T) T {
	if data.len == 0 {
		return T(0)
	}
	mut total := T(0) // find the sum of the cubed deviations, normalized by the sd.
	/*
	we use a recurrence relation to stably update a running value so
         * there aren't any large sums that can overflow
	*/
	for i, v in data {
		x := (v - mean) / sd
		x3 := x * x * x
		total += T((x3 - total) / (T(i) + T(1)))
	}
	return total
}

// quantile calculates the quantile at fraction f in ascending sorted data.
// The fraction must be in [0, 1]. For a valid fraction, empty data returns T(0).
// See https://en.wikipedia.org/wiki/Quantile.
pub fn quantile[T](sorted_data []T, f T) !T {
	if !(f >= T(0) && f <= T(1)) {
		return error('index out of range')
	}
	if sorted_data.len == 0 {
		return T(0)
	}
	index := f * (sorted_data.len - 1)
	lhs := int(index)
	if lhs < 0 || lhs >= sorted_data.len {
		return error('index out of range')
	} else if lhs == sorted_data.len - 1 {
		return sorted_data[lhs]
	} else {
		if lhs >= sorted_data.len - 1 {
			return error('index out of range')
		}
		delta := index - T(lhs)
		return T((1 - delta) * sorted_data[lhs] + delta * sorted_data[(lhs + 1)])
	}
}
