module arrays

import math

const unsorted_ints = [1, 5, 5, 1, 5, 2, 1, 1, 9, 2]

const sorted_ints = [1, 1, 1, 1, 2, 2, 5, 5, 5, 9] // unsorted_ints.sorted()

const many_repeats = [1, 1, 1, 1, 2, 2, 5, 5, 5, 9, 1, 1, 9, 5, 5]

const astrings = ['b', 'b', 'a', 'b', 'z', 'a', 'a', 'd']

const sstrings = ['a', 'a', 'a', 'b', 'b', 'b', 'd', 'z'] // astrings.sorted()

fn test_uniq() {
	assert uniq([]int{}) == []
	assert uniq([1, 1]) == [1]
	assert uniq([2, 1]) == [2, 1]
	assert uniq(unsorted_ints) == [1, 5, 1, 5, 2, 1, 9, 2]
	assert uniq(sorted_ints) == [1, 2, 5, 9]
	assert uniq(astrings) == ['b', 'a', 'b', 'z', 'a', 'd']
	assert uniq(sstrings) == ['a', 'b', 'd', 'z']
	assert uniq(many_repeats) == [1, 2, 5, 9, 1, 9, 5]
}

fn test_uniq_nan() {
	single := uniq([math.nan()])
	assert single.len == 1
	assert math.is_nan(single[0])

	values := uniq([math.nan(), 1.0, 1.0, math.nan(), math.nan(), 2.0, 2.0])
	assert values.len == 5
	assert math.is_nan(values[0])
	assert values[1] == 1.0
	assert math.is_nan(values[2])
	assert math.is_nan(values[3])
	assert values[4] == 2.0

	single_f32 := uniq([f32(math.nan())])
	assert single_f32.len == 1
	assert math.is_nan(single_f32[0])
}

fn test_uniq_only() {
	assert uniq_only([]int{}) == []
	assert uniq_only([1, 5]) == [1, 5]
	assert uniq_only([5, 5]) == []
	assert uniq_only([5, 1, 1]) == [5]
	assert uniq_only(unsorted_ints) == [1, 1, 5, 2, 9, 2]
	assert uniq_only(sorted_ints) == [9]
	assert uniq_only(astrings) == ['a', 'b', 'z', 'd']
	assert uniq_only(sstrings) == ['d', 'z']
	assert uniq_only(many_repeats) == [9, 9]
}

fn test_uniq_only_repeated() {
	assert uniq_only_repeated([]int{}) == []
	assert uniq_only_repeated([1, 5]) == []
	assert uniq_only_repeated([5, 5]) == [5]
	assert uniq_only_repeated([5, 5, 5]) == [5]
	assert uniq_only_repeated([5, 1, 1]) == [1]
	assert uniq_only_repeated([1, 1, 5]) == [1]
	assert uniq_only_repeated([1, 5, 1]) == []
	assert uniq_only_repeated([0, 5, 1, 1]) == [1]
	assert uniq_only_repeated([0, 1, 1, 5]) == [1]
	assert uniq_only_repeated([0, 1, 5, 1]) == []
	assert uniq_only_repeated([5, 1, 1, 0]) == [1]
	assert uniq_only_repeated([1, 1, 5, 0]) == [1]
	assert uniq_only_repeated([1, 5, 1, 0]) == []
	assert uniq_only_repeated([5, 5, 5, 5, 1]) == [5]
	assert uniq_only_repeated([1, 5, 5, 5, 5, 1]) == [5]
	assert uniq_only_repeated([1, 5, 5, 2, 5, 5, 3]) == [5, 5]
	assert uniq_only_repeated([1, 5, 5, 2, 5, 5, 3, 5]) == [5, 5]
	assert uniq_only_repeated([1, 5, 5, 2, 5, 5, 3, 5, 5]) == [5, 5, 5]
	assert uniq_only_repeated([5, 1, 5, 5, 2, 5, 5, 3, 5, 5]) == [5, 5, 5]
	assert uniq_only_repeated([5, 5, 1, 5, 5, 2, 5, 5, 3, 5, 5]) == [5, 5, 5, 5]
	assert uniq_only_repeated([5, 5, 5, 1, 5, 5, 2, 5, 5, 3, 5, 5]) == [5, 5, 5, 5]
	assert uniq_only_repeated(unsorted_ints) == [5, 1]
	assert uniq_only_repeated(sorted_ints) == [1, 2, 5]
	assert uniq_only_repeated(many_repeats) == [1, 2, 5, 1, 5]
}

fn test_uniq_all_repeated() {
	assert uniq_all_repeated([]int{}) == []
	assert uniq_all_repeated([1, 5]) == []
	assert uniq_all_repeated([5, 5]) == [5, 5]
	assert uniq_all_repeated([5, 5, 5]) == [5, 5, 5]
	assert uniq_all_repeated([5, 1, 1]) == [1, 1]
	assert uniq_all_repeated([1, 1, 5]) == [1, 1]
	assert uniq_all_repeated([1, 5, 1]) == []
	assert uniq_all_repeated([0, 5, 1, 1]) == [1, 1]
	assert uniq_all_repeated([0, 1, 1, 5]) == [1, 1]
	assert uniq_all_repeated([0, 1, 5, 1]) == []
	assert uniq_all_repeated([5, 1, 1, 0]) == [1, 1]
	assert uniq_all_repeated([1, 1, 5, 0]) == [1, 1]
	assert uniq_all_repeated([1, 5, 1, 0]) == []
	assert uniq_all_repeated([5, 5, 5, 5, 1]) == [5, 5, 5, 5]
	assert uniq_all_repeated([1, 5, 5, 5, 5, 1]) == [5, 5, 5, 5]
	assert uniq_all_repeated([1, 5, 5, 2, 5, 5, 3]) == [5, 5, 5, 5]
	assert uniq_all_repeated([1, 5, 5, 2, 5, 5, 3, 5]) == [5, 5, 5, 5]
	assert uniq_all_repeated([1, 5, 5, 2, 5, 5, 3, 5, 5]) == [5, 5, 5, 5, 5, 5]
	assert uniq_all_repeated([5, 1, 5, 5, 2, 5, 5, 3, 5, 5]) == [5, 5, 5, 5, 5, 5]
	assert uniq_all_repeated([5, 5, 1, 5, 5, 2, 5, 5, 3, 5, 5]) == [5, 5, 5, 5, 5, 5, 5, 5]
	assert uniq_all_repeated([5, 5, 5, 1, 5, 5, 2, 5, 5, 3, 5, 5]) == [5, 5, 5, 5, 5, 5, 5, 5,
		5]
	assert uniq_all_repeated(unsorted_ints) == [5, 5, 1, 1]
	assert uniq_all_repeated(sorted_ints) == [1, 1, 1, 1, 2, 2, 5, 5, 5]
	assert uniq_all_repeated(many_repeats) == [1, 1, 1, 1, 2, 2, 5, 5, 5, 1, 1, 5, 5]
}

fn test_distinct() {
	assert distinct(unsorted_ints) == distinct(sorted_ints)
	assert distinct(unsorted_ints) == [1, 2, 5, 9]
	assert distinct(many_repeats) == [1, 2, 5, 9]
}
