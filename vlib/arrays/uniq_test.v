module arrays

import math

const unsorted_ints = [1, 5, 5, 1, 5, 2, 1, 1, 9, 2]

const sorted_ints = [1, 1, 1, 1, 2, 2, 5, 5, 5, 9] // unsorted_ints.sorted()

const many_repeats = [1, 1, 1, 1, 2, 2, 5, 5, 5, 9, 1, 1, 9, 5, 5]

const astrings = ['b', 'b', 'a', 'b', 'z', 'a', 'a', 'd']

const sstrings = ['a', 'a', 'a', 'b', 'b', 'b', 'd', 'z'] // astrings.sorted()

const distinct_ints = [1, 2, 5, 9]
const unequal_pair = [1, 5]
const equal_pair = [5, 5]
const one_to_four = [1, 2, 3, 4]

fn test_uniq() {
	assert uniq([]int{}) == []
	assert uniq([1, 1]) == [1]
	assert uniq([2, 1]) == [2, 1]
	assert uniq(unsorted_ints) == [1, 5, 1, 5, 2, 1, 9, 2]
	assert uniq(sorted_ints) == distinct_ints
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
	assert uniq_only(unequal_pair) == [1, 5]
	assert uniq_only(equal_pair) == []
	assert uniq_only([5, 1, 1]) == [5]
	assert uniq_only(unsorted_ints) == [1, 1, 5, 2, 9, 2]
	assert uniq_only(sorted_ints) == [9]
	assert uniq_only(astrings) == ['a', 'b', 'z', 'd']
	assert uniq_only(sstrings) == ['d', 'z']
	assert uniq_only(many_repeats) == [9, 9]
}

fn test_uniq_only_repeated() {
	assert uniq_only_repeated([]int{}) == []
	assert uniq_only_repeated(unequal_pair) == []
	assert uniq_only_repeated(equal_pair) == [5]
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
	assert uniq_all_repeated(unequal_pair) == []
	assert uniq_all_repeated(equal_pair) == [5, 5]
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
	assert distinct(unsorted_ints) == distinct_ints
	assert distinct(many_repeats) == distinct_ints
}

struct Pair {
	key int
	val int
}

fn test_stable_sort_basic() {
	mut a := [3, 1, 2]
	stable_sort(mut a, fn (x int, y int) bool { return x < y })
	assert a == [1, 2, 3]
}

fn test_stable_sort_empty() {
	mut a := []int{}
	stable_sort(mut a, fn (x int, y int) bool { return x < y })
	assert a == []
}

fn test_stable_sort_stability() {
	mut a := [Pair{2, 1}, Pair{1, 2}, Pair{2, 3}, Pair{1, 4}]
	stable_sort(mut a, fn (x Pair, y Pair) bool { return x.key < y.key })
	assert a[0].val == 2
	assert a[1].val == 4
	assert a[2].val == 1
	assert a[3].val == 3
}

fn test_stable_sort_descending() {
	mut a := [1, 2, 3, 4]
	stable_sort(mut a, fn (x int, y int) bool { return x > y })
	assert a == [4, 3, 2, 1]
}

fn test_stable_sort_small_arrays_do_not_call_comparator() {
	mut empty := []int{}
	mut singleton := [42]
	never := fn (x int, y int) bool {
		panic('no comparison is needed for fewer than two elements')
	}
	stable_sort(mut empty, never)
	stable_sort(mut singleton, never)
	assert empty == []
	assert singleton == [42]
}

fn test_stable_sort_equal_elements_keep_input_order() {
	mut a := [Pair{1, 10}, Pair{1, 20}, Pair{1, 30}, Pair{1, 40}, Pair{1, 50}]
	expected := a.clone()
	stable_sort(mut a, fn (x Pair, y Pair) bool { return x.key < y.key })
	assert a == expected
}

fn test_stable_sort_duplicate_keys_across_merge_boundaries() {
	mut a := []Pair{len: 257, init: Pair{(index * 17) % 13, index}}
	mut expected := []Pair{cap: a.len}
	for key in 0 .. 13 {
		for value in a {
			if value.key == key {
				expected << value
			}
		}
	}
	stable_sort(mut a, fn (x Pair, y Pair) bool { return x.key < y.key })
	assert a == expected
}

fn test_stable_sort_descending_stability() {
	mut a := [Pair{2, 0}, Pair{1, 1}, Pair{3, 2}, Pair{2, 3}, Pair{3, 4}]
	stable_sort(mut a, fn (x Pair, y Pair) bool { return x.key > y.key })
	assert a == [Pair{3, 2}, Pair{3, 4}, Pair{2, 0}, Pair{2, 3}, Pair{1, 1}]
}

fn test_stable_sort_slice_changes_only_its_range() {
	mut a := [99, 4, 1, 3, 2, 88]
	// Keep the slice aliased so mutations must remain within its range in the parent.
	mut part := unsafe { a[1..5] }
	stable_sort(mut part, fn (x int, y int) bool { return x < y })
	assert part == one_to_four
	assert a == [99, 1, 2, 3, 4, 88]
}

fn test_stable_sort_nested_arrays() {
	mut a := [[3, 4, 5], [1, 2], [4], [7, 8]]
	stable_sort(mut a, fn (x []int, y []int) bool { return x.len < y.len })
	assert a == [[4], [1, 2], [7, 8], [3, 4, 5]]
}

fn test_stable_sort_references() {
	first := &Pair{2, 10}
	second := &Pair{1, 20}
	third := &Pair{2, 30}
	mut a := [first, second, third]
	stable_sort(mut a, fn (x &Pair, y &Pair) bool { return x.key < y.key })
	assert a == [second, first, third]
}

fn test_stable_sort_strings_by_length() {
	mut a := ['apple', 'cat', 'a', 'pear', 'dog', 'b']
	stable_sort(mut a, fn (x string, y string) bool { return x.len < y.len })
	assert a == ['a', 'b', 'cat', 'dog', 'pear', 'apple']
}

struct TimPair {
	key int
	val int
}

fn test_timsort_basic() {
	mut a := [5, 2, 1, 10, 3]
	timsort(mut a, fn (x int, y int) bool { return x < y })
	assert a == [1, 2, 3, 5, 10]
}

fn test_timsort_empty() {
	mut a := []int{}
	timsort(mut a, fn (x int, y int) bool { return x < y })
	assert a == []
}

fn test_timsort_singleton() {
	mut a := [42]
	timsort(mut a, fn (x int, y int) bool { return x < y })
	assert a == [42]
}

fn test_timsort_stability() {
	mut a := [TimPair{2, 1}, TimPair{1, 2}, TimPair{2, 3}, TimPair{1, 4}]
	timsort(mut a, fn (x TimPair, y TimPair) bool { return x.key < y.key })
	assert a[0].val == 2
	assert a[1].val == 4
	assert a[2].val == 1
	assert a[3].val == 3
}

fn test_timsort_merges_runs_stably() {
	mut a := []TimPair{len: 300, init: TimPair{(index * 7) % 11, index}}
	mut expected := []TimPair{cap: a.len}
	for key in 0 .. 11 {
		for pair in a {
			if pair.key == key {
				expected << pair
			}
		}
	}
	timsort(mut a, fn (x TimPair, y TimPair) bool {
		return x.key < y.key
	})
	assert a == expected
}

fn test_timsort_matches_merge_sort() {
	max_len := 300
	mut aux := []int{len: max_len}
	for seed in 0 .. max_len {
		n := 1 + (seed * 37) % max_len
		mut a := []int{len: n}
		mut b := []int{len: n}
		for i in 0 .. n {
			v := (i * 97 + seed * 13) % 50
			a[i] = v
			b[i] = v
		}
		timsort(mut a, fn (x int, y int) bool { return x < y })
		merge_sort(mut b, mut aux, 0, n, fn (x int, y int) bool { return x < y })
		assert a == b
	}
}

fn test_timsort_rechecks_fourth_run_after_merge() {
	// Merging 25 and 20 leaves 120 <= 80 + 45 below the top three runs.
	mut starts := [0, 120, 200, 225, 245]
	mut lens := [120, 80, 25, 20, 30]
	mut values := []int{len: 275, init: index}
	mut aux := []int{len: values.len}
	merge_collapse(mut values, mut aux, mut starts, mut lens, fn (a int, b int) bool {
		return a < b
	})
	assert lens == [275]
	assert starts == [0]
}

fn test_is_sorted() {
	assert is_sorted([1, 2, 2, 3])
	assert !is_sorted([3, 1])
	assert is_sorted([]int{})
	assert is_sorted([42])
	assert is_sorted(['a', 'b', 'c'])
	assert !is_sorted(['b', 'a'])
	assert is_sorted([1.5, 2.5, 2.5])
	assert !is_sorted([2.5, 1.5])
	mut v := [5, 3, 4]
	v.sort()
	assert is_sorted(v)
}

fn test_bisect_with_duplicates() {
	a := [1, 2, 2, 2, 3]
	assert bisect_left(a, 2) == 1 && bisect_right(a, 2) == 4
}

fn test_bisect_floats() {
	f := [1.5, 2.5, 2.5, 3.5]
	assert bisect_left(f, 2.5) == 1
	assert bisect_right(f, 2.5) == 3
	assert bisect_left(f, 2.75) == 3
	assert bisect_right(f, 2.75) == 3
}

fn test_bisect_bounds() {
	empty := []int{}
	assert bisect_left(empty, 5) == 0
	assert bisect_right(empty, 5) == 0
	a := [10, 20, 30]
	assert bisect_left(a, 5) == 0, 'before first'
	assert bisect_right(a, 5) == 0
	assert bisect_left(a, 35) == 3, 'after last'
	assert bisect_right(a, 35) == 3
	assert bisect_left(a, 10) == 0
	assert bisect_right(a, 10) == 1
	assert bisect_left(a, 30) == 2
	assert bisect_right(a, 30) == 3
	single := [7]
	assert bisect_left(single, 7) == 0
	assert bisect_right(single, 7) == 1
	assert bisect_left(single, 6) == 0
	assert bisect_right(single, 8) == 1
}

fn test_bisect_left_right_differ_only_on_hits() {
	a := [1, 3, 3, 5]
	for v in [1, 3, 5] {
		assert bisect_left(a, v) < bisect_right(a, v), 'present values must differ'
	}
	for v in [0, 2, 4, 6] {
		assert bisect_left(a, v) == bisect_right(a, v), 'absent values must agree'
	}
}

fn test_bisect_strings() {
	mut a := ['apple', 'banana', 'cherry']
	assert bisect_left(a, 'banana') == 1
	assert bisect_right(a, 'banana') == 2
	assert bisect_left(a, 'blueberry') == 2, 'between banana and cherry'
	insort_right(mut a, 'blueberry')
	assert a == ['apple', 'banana', 'blueberry', 'cherry']
}

fn test_insort_keeps_order() {
	values := [5, 3, 9, 1, 7, 3]!
	mut v := []int{cap: values.len}
	for x in values {
		insort_left(mut v, x)
	}
	assert v == [1, 3, 3, 5, 7, 9]
	mut w := []int{cap: values.len}
	for x in values {
		insort_right(mut w, x)
	}
	assert w == [1, 3, 3, 5, 7, 9]
	assert bisect_left(w, 3) == 1 && bisect_right(w, 3) == 3
}

// `carray_to_varray` reinterprets a raw pointer, so each call is wrapped in the
// smallest block that needs it.
fn copied_u8(data []u8, items int) []u8 {
	return unsafe { carray_to_varray[u8](&data[0], items) }
}

fn test_carray_to_varray_copies_u8_elements() {
	source := [u8(1), 2, 3, 4, 5]
	result := copied_u8(source, source.len)
	assert result == [u8(1), 2, 3, 4, 5]
}

fn test_carray_to_varray_copies_i32_elements() {
	source := [i32(-7), 0, 13, 1_000_000]
	result := unsafe { carray_to_varray[i32](&source[0], source.len) }
	assert result == [i32(-7), 0, 13, 1_000_000]
}

fn test_carray_to_varray_copies_f64_elements() {
	source := [f64(1.5), -2.25, 0.0]
	result := unsafe { carray_to_varray[f64](&source[0], source.len) }
	assert result == [f64(1.5), -2.25, 0.0]
}

fn test_carray_to_varray_with_zero_items_is_empty() {
	source := [u8(1), 2, 3]
	result := copied_u8(source, 0)
	assert result.len == 0
}

fn test_carray_to_varray_only_copies_the_requested_count() {
	source := [u8(1), 2, 3, 4, 5, 6]
	result := copied_u8(source[2..], 3)
	assert result == [u8(3), 4, 5]
}

fn test_carray_to_varray_preserves_repeated_bytes() {
	source := [u8(9), 9, 9, 9]
	result := copied_u8(source, source.len)
	assert result == [u8(9), 9, 9, 9]
}

type MyInt = int

interface FoldCyclable {
	id() int
}

struct FoldWheel {
	v int
}

fn (w FoldWheel) id() int {
	return w.v
}

fn test_main() {
	assert fold[int, []int](one_to_four, []int{}, fn (r []int, t int) []int {
		return merge(r, [t])
	}) == [1, 2, 3, 4]
	assert fold[string, []string](['a', 'b', 'c', 'd'], []string{}, fn (r []string, t string) []string {
		return merge(r, [t])
	}) == ['a', 'b', 'c', 'd']
	assert fold[bool, []bool]([true, false], []bool{}, fn (r []bool, t bool) []bool {
		return merge(r, [t])
	}) == [false, true]
	assert fold[MyInt, []MyInt]([MyInt(0), 1], []MyInt{}, fn (r []MyInt, t MyInt) []MyInt {
		return merge(r, [t])
	}) == [MyInt(0), 1]
	assert fold(one_to_four, [5, 6, 7], fn (r []int, t int) []int {
		return r.map(it * t)
	}) == [120, 144, 168]
}

fn test_fold_with_interface_accumulator() {
	items := [FoldWheel{1}, FoldWheel{2}]
	result := fold[FoldWheel, FoldCyclable](items, FoldCyclable(FoldWheel{}), fn (_ FoldCyclable, elem FoldWheel) FoldCyclable {
		return elem
	})
	assert result.id() == 2
}

struct Compound {
mut:
	s string
	i int
	u u64
	m map[string]i16
}

fn check[T](original []T) {
	mut result := []T{cap: original.len}
	for x in reverse_iterator(original) {
		result << x
	}
	assert result.len == original.len
	assert result.first() == original.last()
	assert result.reverse() == original
	eprintln('> original: ${original}')
	eprintln('>   result: ${result}')
}

fn test_reverse_iterator_basic() {
	check(['abc', 'def', 'ghi', 'jkl'])
	check([10, 20, 30, 40])
	check([
		Compound{'abc', 123, 444, {
			'aa': i16(12)
			'bb': 31
		}},
		Compound{'def', 456, 555, {
			'bb': i16(22)
			'cc': 32
		}},
		Compound{'xyz', 789, 666, {
			'cc': i16(32)
			'dd': 33
		}},
	])
}

fn test_reverse_iterator_with_mut() {
	mut original := [10, 20]
	mut before := []int{cap: original.len}
	mut after := []int{cap: original.len}
	for mut x in reverse_iterator(original) {
		before << *x
		(*x)++
		after << *x
	}
	assert before == [20, 10]
	assert after == [21, 11]
	assert original == [11, 21]
}

fn test_reverse_iterator_with_mut_compound() {
	mut original := [Compound{
		s: 'abc'
		i: 123
	}, Compound{
		s: 'xyz'
		i: 987
	}]
	mut before := []Compound{cap: original.len}
	mut after := []Compound{cap: original.len}
	for mut x in reverse_iterator(original) {
		before << *x
		x.i++
		x.s += ' tail'
		x.u = 99
		x.m['modified'] = 1
		after << *x
	}
	assert after[0] == Compound{
		s: 'xyz tail'
		i: 988
		u: 99
		m: {
			'modified': i16(1)
		}
	}
	// Appending copies scalar fields while retaining shared map storage.
	assert before[0] == Compound{
		s: 'xyz'
		i: 987
		u: 0
		m: {
			'modified': i16(1)
		}
	}
	assert after.reverse() == original
}
