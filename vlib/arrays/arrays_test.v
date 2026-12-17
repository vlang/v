module arrays

const single_one = [1]
const one_to_two = [1, 2]
const one_to_three = [1, 2, 3]
const one_to_five = [1, 2, 3, 4, 5]
const one_to_six = [1, 2, 3, 4, 5, 6]
const extrema_ints = [8, 2, 6, 4]
const extrema_floats = [f32(5.1), 3.1, 1.1, 9.1]
const extrema_bytes = [u8(4), 9, 3, 1]
const sorted_with_duplicates = [1, 3, 3, 4, 5, 6, 7, 8, 10]
const two_zeros = [4, 5, 0, 7, 0, 9]
const four_to_six = [4, 5, 6]
const merge_left = [1, 3, 5, 5, 7]
const merge_right = [2, 4, 4, 5, 6, 8]
const each_values = [99, 1, 2, 3, 4, 5, 6, 7, 8, 1001]
const repeated_numbers = [1, 2, 3, 4, 4, 2, 1, 4, 4, 999]
const repeated_words = ['abc', 'def', 'abc']

fn test_min() {
	mut ri := min(extrema_ints)!
	assert ri == 2
	ri = min(extrema_ints[2..])!
	assert ri == 4
	mut rf := min(extrema_floats)!
	assert rf == f32(1.1)
	rf = min(extrema_floats[..2])!
	assert rf == f32(3.1)
	mut rb := min(extrema_bytes)!
	assert rb == u8(1)
	rb = min(extrema_bytes[..3])!
	assert rb == u8(3)
}

fn test_max() {
	mut ri := max(extrema_ints)!
	assert ri == 8
	ri = max(extrema_ints[1..])!
	assert ri == 6
	mut rf := max(extrema_floats)!
	assert rf == f32(9.1)
	rf = max(extrema_floats[..3])!
	assert rf == f32(5.1)
	mut rb := max(extrema_bytes)!
	assert rb == u8(9)
	rb = max(extrema_bytes[2..])!
	assert rb == u8(3)
}

fn test_min_max_f64() {
	values := [f64(5.5), -1.25, 9.0, 0.0]
	assert min(values)! == f64(-1.25)
	assert max(values)! == f64(9.0)
	assert min([f64(-3.5)])! == f64(-3.5)
	assert max([f64(-3.5)])! == f64(-3.5)
}

fn test_min_max_empty() {
	if _ := min[int]([]int{}) {
		assert false, 'min of an empty array must fail'
	} else {
		assert err.msg() == '.min called on an empty array'
	}
	if _ := max[int]([]int{}) {
		assert false, 'max of an empty array must fail'
	} else {
		assert err.msg() == '.max called on an empty array'
	}
}

fn test_idx_min() {
	ri := idx_min(extrema_ints)!
	assert ri == 1
	rf := idx_min(extrema_floats)!
	assert rf == 2
	rb := idx_min(extrema_bytes)!
	assert rb == 3
}

fn test_idx_max() {
	ri := idx_max(extrema_ints)!
	assert ri == 0
	rf := idx_max(extrema_floats)!
	assert rf == 3
	rb := idx_max(extrema_bytes)!
	assert rb == 1
}

fn test_merge() {
	c := []int{}
	d := []int{}
	assert merge[int](merge_left, merge_right) == [1, 2, 3, 4, 4, 5, 5, 5, 6, 7, 8]
	assert merge[int](c, d) == []
	assert merge[int](merge_left, c) == merge_left
	assert merge[int](d, merge_right) == merge_right
}

fn test_merge_desc() {
	a := [7, 5, 5, 3, 1]
	b := [8, 6, 5, 4, 2]
	c := []int{}
	d := []int{}
	assert merge_desc[int](a, b) == [8, 7, 6, 5, 5, 5, 4, 3, 2, 1]
	assert merge_desc[int](c, d) == []
	assert merge_desc[int](a, c) == a
	assert merge_desc[int](d, b) == b
}

fn test_append() {
	assert append(merge_left, merge_right) == [1, 3, 5, 5, 7, 2, 4, 4, 5, 6, 8]
	assert append(merge_right, merge_left) == [2, 4, 4, 5, 6, 8, 1, 3, 5, 5, 7]
	assert append(merge_left, []int{}) == merge_left
	assert append([]int{}, merge_right) == merge_right
}

fn test_fixed_array_assignment() {
	mut a := [2]int{}
	a[0] = 111
	a[1] = 222
	b := a
	assert b[0] == a[0]
	assert b[1] == a[1]
	mut c := [2]int{}
	c = a
	assert c[0] == a[0]
	assert c[1] == a[1]
	d := [3]int{init: 333}
	for val in d {
		assert val == 333
	}
	e := [3]string{init: 'vlang'}
	for val in e {
		assert val == 'vlang'
	}
}

fn test_array_flat_map() {
	a := ['Hello V', 'Hello World', 'V Lang']
	assert flat_map[string, string](a, fn (e string) []string {
		return e.split(' ')
	}) == ['Hello', 'V', 'Hello', 'World', 'V', 'Lang']
}

fn test_array_flat_map_indexed() {
	a := ['AB', 'CD', 'EF']
	assert flat_map_indexed[string, string](a, fn (i int, e string) []string {
		mut arr := [i.str()]
		arr << e.split('')
		return arr
	}) == ['0', 'A', 'B', '1', 'C', 'D', '2', 'E', 'F']
}

fn test_map_indexed() {
	assert map_indexed[int, int](one_to_three, fn (i int, e int) int {
		return i + e * e
	}) == [1, 5, 11]
}

fn test_group() {
	y := [2, 1, 3]

	z := group[int](four_to_six, y)
	assert z == [[4, 2], [5, 1], [6, 3]]
	x2 := [8, 9]
	z2 := group[int](x2, y)
	assert z2 == [[8, 2], [9, 1]]
	assert group[int](four_to_six, []int{}) == [][]int{}
}

fn test_group_single_array() {
	assert group[int]([1, 2, 3]) == [[1], [2], [3]]
	assert group[int]([]int{}) == [][]int{}
	assert group[int]([]int{}, [1, 2]) == [][]int{}
}

fn test_chunk() {
	y := ['a', 'b', 'c', 'd', 'e', 'f']

	z1 := chunk[int](one_to_five, 2)
	assert z1 == [one_to_two, [3, 4], [5]]
	z2 := chunk[string](y, 3)
	assert z2 == [['a', 'b', 'c'], ['d', 'e', 'f']]
	assert chunk[int]([]int{}, 2) == [][]int{}
	// a non positive size cannot produce a chunk, like window's attributes
	assert chunk[int](one_to_five, 0) == [][]int{}
	assert chunk[int](one_to_five, -1) == [][]int{}
	assert chunk[int]([]int{}, 0) == [][]int{}
}

fn test_chunk_edges() {
	// a size larger than the input still yields the whole array once
	assert chunk(one_to_two, 5) == [one_to_two]
	assert chunk(single_one, 1) == [single_one]
	assert chunk(one_to_six, 6) == [one_to_six]
}

fn test_chunk_while() {
	assert chunk_while([0, 9, 2, 2, 3, 2, 7, 5, 9, 5], fn (x int, y int) bool {
		return x == y
	}) == [[0], [9], [2, 2], [3], [2], [7], [5], [9], [5]]

	assert chunk_while([0, 9, 2, 2, 3, 2, 7, 5, 9, 5], fn (x int, y int) bool {
		return x <= y
	}) == [[0, 9], [2, 2, 3], [2, 7], [5, 9], [5]]

	assert chunk_while('aaaabbbcca'.runes(), fn (x rune, y rune) bool {
		return x == y
	}).map({
		it[0]: it.len
	}).str() == '[{`a`: 4}, {`b`: 3}, {`c`: 2}, {`a`: 1}]'
}

fn test_chunk_while_empty() {
	assert chunk_while([]int{}, fn (x int, y int) bool {
		return x == y
	}) == [][]int{}
}

fn test_window_with_large_step() {
	assert window(one_to_three, size: 2, step: max_int) == [one_to_two]
	assert window(one_to_six, size: 2, step: 4) == [one_to_two, [5, 6]]
}

fn test_window() {
	assert window[int](one_to_six, size: 3) == [one_to_three, [2, 3, 4], [3, 4, 5], four_to_six]
	assert window[int](one_to_six, size: 3, step: 2) == [one_to_three, [3, 4, 5]]
	assert window[int]([]int{}, size: 2) == [][]int{}
	assert window(one_to_three, size: 2, step: 0) == [][]int{}
	assert window(one_to_three, size: 2, step: -1) == [][]int{}
	assert window(one_to_three, size: 0) == [][]int{}
	assert window(one_to_three, size: 4) == [][]int{}
}

fn test_window_single_and_full_size() {
	assert window(one_to_three, size: 3) == [one_to_three]
	assert window(single_one, size: 1) == [single_one]
	// a step larger than the remaining elements yields just the first window
	assert window(one_to_two, size: 1, step: 2) == [single_one]
}

/////////////////////////////
type MyAlias = i64

fn (a MyAlias) + (b MyAlias) MyAlias {
	return MyAlias(i64(a) * 10 + i64(b) * 10)
}

struct MyStruct {
	x int = 5
}

fn (a MyStruct) + (b MyStruct) MyStruct {
	return MyStruct{
		x: a.x + b.x
	}
}

fn test_sum() {
	assert sum(one_to_five) or { 0 } == 15
	assert sum([1.0, 2.5, 3.5, 4.0]) or { 0.0 } == 11.0
	assert sum([]int{}) or { 0 } == 0
	// test summing of a struct, with an overloaded + operator:
	s := [MyStruct{
		x: 30
	}, MyStruct{
		x: 20
	}, MyStruct{
		x: 10
	}]
	assert sum(s)! == MyStruct{
		x: 60
	}
	// test summing of a number type alias with an overloaded + operator:
	assert sum([MyAlias(5), MyAlias(7), MyAlias(3)])! == MyAlias((5 * 10 + 7 * 10) * 10 + 3 * 10)
}

/////////////////////////////
fn test_reduce() {
	assert reduce[int](one_to_five, fn (t1 int, t2 int) int {
		return t1 + t2
	}) or { 0 } == 15
	assert reduce[string](['H', 'e', 'l', 'l', 'o'], fn (t1 string, t2 string) string {
		return t1 + t2
	}) or { '' } == 'Hello' // For the sake please use array's join instead.
	assert reduce[int]([]int{}, fn (t1 int, t2 int) int {
		return 0
	}) or { -1 } == -1
}

fn test_reduce_indexed() {
	assert reduce_indexed[int](one_to_five, fn (idx int, t1 int, t2 int) int {
		return idx + t1 + t2
	}) or { 0 } == 25
}

fn test_filter_indexed() {
	x := [0, 1, 2, 3, 4, 5]

	assert filter_indexed[int](x, fn (idx int, e int) bool {
		return idx % 2 == 0
	}) == [0, 2, 4]
}

fn test_fold() {
	assert fold[int, int](one_to_five, 5, fn (r int, t int) int {
		return r + t
	}) == 20
	assert fold[string, int](['H', 'e', 'l', 'l', 'l'], 0, fn (r int, t string) int {
		return r + t[0]
	}) == 497
	assert fold[int, int]([]int{}, -1, fn (t1 int, t2 int) int {
		return 0
	}) == -1
}

fn test_fold_indexed() {
	assert fold_indexed[int, int](one_to_five, 5, fn (idx int, r int, t int) int {
		return idx + r + t
	}) == 30
}

fn test_flatten() {
	x := [one_to_three, four_to_six]

	assert flatten[int](x) == one_to_six
	assert flatten[int]([[]int{}]) == []
}

fn test_group_by() {
	x := ['H', 'el', 'l', 'o ']

	assert group_by[int, string](x, fn (v string) int {
		return v.len
	}) == {
		1: ['H', 'l']
		2: ['el', 'o ']
	}
	assert group_by[int, int]([]int{}, fn (v int) int {
		return 0
	}) == map[int][]int{}
}

fn test_concat_int() {
	mut b := [3, 2, 1]

	assert concat(one_to_three, ...b) == [1, 2, 3, 3, 2, 1]
}

fn test_concat_string() {
	mut a := ['1', '2', '3']
	mut b := ['3', '2', '1']

	assert concat(a, ...b) == ['1', '2', '3', '3', '2', '1']
}

fn test_binary_search() {
	assert binary_search(sorted_with_duplicates, 3)! == 1
	if _ := binary_search(sorted_with_duplicates, 0) {
		assert false, '0 is not in the array, binary_search should have failed'
	} else {
		// the message must not be empty, so `or { panic(err.msg()) }` is useful
		assert err.msg() == '.binary_search: target 0 not found'
	}
}

fn test_binary_search_edges() {
	if _ := binary_search([]int{}, 1) {
		assert false, 'binary_search on an empty array must fail'
	} else {
		assert err.msg() == '.binary_search: target 1 not found'
	}
	assert binary_search(single_one, 1)! == 0
	if _ := binary_search(single_one, 2) {
		assert false, 'binary_search must fail for a missing target'
	}
	assert binary_search(one_to_five, 1)! == 0
	assert binary_search(one_to_five, 5)! == 4
}

fn test_bounds_single_element() {
	assert lower_bound(single_one, 1)! == 1
	assert upper_bound(single_one, 1)! == 1
}

fn test_lower_bound() {
	b := []int{}
	assert lower_bound(sorted_with_duplicates, 2)! == 3
	assert lower_bound(one_to_three, 3)! == 3
	if _ := lower_bound(b, 4) {
		assert false, 'lower_bound on an empty array should have failed'
	} else {
		assert err.msg() == '.lower_bound called on an empty array'
	}
	if _ := lower_bound(one_to_three, 4) {
		assert false, 'no element is >= 4 in [1, 2, 3], lower_bound should have failed'
	} else {
		assert err.msg() == '.lower_bound: no element >= 4'
	}
}

fn test_upper_bound() {
	b := []int{}
	assert upper_bound(sorted_with_duplicates, 9)! == 8
	if _ := upper_bound(b, 4) {
		assert false, 'upper_bound on an empty array should have failed'
	} else {
		assert err.msg() == '.upper_bound called on an empty array'
	}
	if _ := upper_bound(one_to_three, 0) {
		assert false, 'no element is <= 0 in [1, 2, 3], upper_bound should have failed'
	} else {
		assert err.msg() == '.upper_bound: no element <= 0'
	}
	assert upper_bound(one_to_three, 2)! == 2
}

fn test_rotate_right() {
	mut x := [1, 2, 3, 4, 5, 6]
	rotate_right(mut x, 2)
	assert x == [5, 6, 1, 2, 3, 4]
}

fn test_rotate_right_long() {
	mut x := []u64{len: 128, init: 255}
	x[0] = 0
	x[1] = 0
	x[2] = 0
	rotate_right(mut x, 64)
	assert x.len == 128
	idx := index_of_first(x, fn (idx int, x u64) bool {
		return x == 0
	})
	assert idx == 64
	assert x[idx - 1] == 255
	assert x[idx] == 0
	assert x[idx + 1] == 0
	assert x[idx + 2] == 0
	assert x[idx + 3] == 255
}

fn test_rotate_left() {
	mut x := [1, 2, 3, 4, 5, 6]
	rotate_left(mut x, 2)
	assert x == [3, 4, 5, 6, 1, 2]
}

struct Abc {
	x u64 = 1
	y u64 = 2
	z u64 = 3
}

fn test_rotate_right_struct() {
	mut x := [Abc{1, 0, 1}, Abc{2, 0, 1}, Abc{3, 0, 1}, Abc{4, 0, 1}, Abc{5, 0, 1}, Abc{6, 0, 1}]
	rotate_right(mut x, 2)
	assert x == [Abc{5, 0, 1}, Abc{6, 0, 1}, Abc{1, 0, 1}, Abc{2, 0, 1}, Abc{3, 0, 1}, Abc{4, 0, 1}]
}

fn test_rotate_left_struct() {
	mut x := [Abc{1, 0, 1}, Abc{2, 0, 1}, Abc{3, 0, 1}, Abc{4, 0, 1}, Abc{5, 0, 1}, Abc{6, 0, 1}]
	rotate_left(mut x, 2)
	assert x == [Abc{3, 0, 1}, Abc{4, 0, 1}, Abc{5, 0, 1}, Abc{6, 0, 1}, Abc{1, 0, 1}, Abc{2, 0, 1}]
}

fn test_rotate_right_string() {
	mut x := ['x1', 'x2', 'x3', 'x4', 'x5', 'x6']
	rotate_right(mut x, 2)
	assert x == ['x5', 'x6', 'x1', 'x2', 'x3', 'x4']
}

fn test_rotate_left_string() {
	mut x := ['x1', 'x2', 'x3', 'x4', 'x5', 'x6']
	rotate_left(mut x, 2)
	assert x == ['x3', 'x4', 'x5', 'x6', 'x1', 'x2']
}

// The rotations below are longer than raw_array_cap, so ptr_rotate has to go
// through swap_nonoverlapping instead of only the final memmove block.
fn test_rotate_right_long_int() {
	mut x := []int{len: 130, init: index}
	rotate_right(mut x, 65)
	assert x[0] == 65
	assert x[64] == 129
	assert x[65] == 0
	assert x[129] == 64
}

fn test_rotate_left_long_string() {
	mut x := []string{cap: 40}
	for i in 0 .. 40 {
		x << 's${i}'
	}
	rotate_left(mut x, 20)
	assert x[0] == 's20'
	assert x[19] == 's39'
	assert x[20] == 's0'
	assert x[39] == 's19'
}

fn test_rotate_right_long_struct() {
	mut x := []Abc{cap: 24}
	for i in 0 .. 24 {
		x << Abc{u64(i), u64(i + 1), u64(i + 2)}
	}
	rotate_right(mut x, 12)
	assert x[0] == Abc{12, 13, 14}
	assert x[11] == Abc{23, 24, 25}
	assert x[12] == Abc{0, 1, 2}
	assert x[23] == Abc{11, 12, 13}
}

fn test_copy() {
	mut a := [1, 2, 3]
	mut b := [4, 5, 6]
	assert copy(mut b, a) == 3
	assert b == one_to_three
	// check independent copies
	b[0] = 99
	assert a[0] == 1
	// check longer src
	b << 7
	assert copy(mut a, b) == 3
	assert a == [99, 2, 3]
	// check longer dst
	assert copy(mut b, [8, 9]) == 2
	assert b == [8, 9, 3, 7]
}

fn test_copy_overlapping_managed_elements() {
	mut right := ['a', 'b', 'c', 'd']
	assert copy(mut right[1..], right[..3]) == 3
	assert right == ['a', 'a', 'b', 'c']

	mut left := ['a', 'b', 'c', 'd']
	assert copy(mut left[..3], left[1..]) == 3
	assert left == ['b', 'c', 'd', 'd']
}

fn test_can_copy_bits() {
	assert can_copy_bits[u8]()
	assert can_copy_bits[int]()
	assert can_copy_bits[voidptr]()
	assert can_copy_bits[&u8]()
	// autofree needs to intercept assign
	assert !can_copy_bits[string]()
	assert !can_copy_bits[[]int]()
	// map not copyable
	assert !can_copy_bits[map[string]int]()
}

type Str = string

fn test_alias_string_contains() {
	names := [Str('')]
	assert (Str('') in names) == true
}

struct XYZ {}

fn test_array_append_empty_struct() {
	mut names := []XYZ{cap: 2}
	names << XYZ{}
	assert (XYZ{} in names) == true

	// test fixed array
	array := [XYZ{}]!
	assert (XYZ{} in array) == true
}

fn test_index_of_first() {
	// vfmt off
	assert index_of_first(single_one, fn (idx int, x int) bool { return x == 0 }) == -1
	assert index_of_first(two_zeros, fn (idx int, x int) bool { return x == 0 }) == 2
	assert index_of_first(two_zeros, fn (idx int, x int) bool { return x == 4 }) == 0
	// vfmt on
}

fn test_index_of_last() {
	// vfmt off
	assert index_of_last(single_one, fn (idx int, x int) bool { return x == 0 }) == -1
	assert index_of_last(two_zeros, fn (idx int, x int) bool { return x == 0 }) == 4
	assert index_of_last(two_zeros, fn (idx int, x int) bool { return x == 4 }) == 0
	// vfmt on
}

fn test_map_of_indexes() {
	// vfmt off
	assert arrays.map_of_indexes([]int{}) == {}
	assert arrays.map_of_indexes(single_one) == {1: [0]}
	assert arrays.map_of_indexes([1, 2, 3, 999]) == {1: [0], 2: [1], 3: [2], 999: [3]}
	assert arrays.map_of_indexes([999, 1, 2, 3]) == {1: [1], 2: [2], 3: [3], 999: [0]}
	assert arrays.map_of_indexes(repeated_numbers) == {1: [0, 6], 2: [1, 5], 3: [2], 4: [3, 4, 7, 8], 999: [9]}

	assert arrays.map_of_indexes([]string{}) == {}
	assert arrays.map_of_indexes(['abc']) == {'abc': [0]}
	assert arrays.map_of_indexes(['abc', 'abc']) == {'abc': [0, 1]}
	assert arrays.map_of_indexes(repeated_words) == {'abc': [0, 2], 'def': [1]}
	// vfmt on
}

fn test_map_of_counts() {
	// vfmt off
	assert map_of_counts([]int{}) == {}
	assert map_of_counts(single_one) == {1: 1}
	assert map_of_counts([1, 2, 3, 999]) == {1: 1, 2: 1, 3: 1, 999: 1}
	assert map_of_counts([999, 1, 2, 3]) == {1: 1, 2: 1, 3: 1, 999: 1}
	assert map_of_counts(repeated_numbers) == {1: 2, 2: 2, 3: 1, 4: 4, 999: 1}

	assert map_of_counts([]string{}) == {}
	assert map_of_counts(['abc']) == {'abc': 1}
	assert map_of_counts(['abc', 'abc']) == {'abc': 2}
	assert map_of_counts(repeated_words) == {'abc': 2, 'def': 1}
	// vfmt on
}

struct FindTest {
	name string
	age  int
}

const test_structs = [FindTest{'one', 1}, FindTest{'two', 2}, FindTest{'three', 3}, FindTest{'one', 4}]

fn test_find_first() {
	// element in array
	assert find_first[int](one_to_five, fn (arr int) bool {
		return arr == 3
	})? == 3, 'find element couldnt find the right element'

	// find struct
	find_by_name := find_first(test_structs, fn (arr FindTest) bool {
		return arr.name == 'one'
	})?
	assert find_by_name == FindTest{'one', 1}

	// not found
	if _ := find_first(test_structs, fn (arr FindTest) bool {
		return arr.name == 'nothing'
	})
	{
		assert false
	} else {
		assert true
	}
}

fn test_find_last() {
	// // element in array
	assert find_last[int](one_to_five, fn (arr int) bool {
		return arr == 3
	})? == 3, 'find element couldnt find the right element'

	// find struct
	find_by_name := find_last(test_structs, fn (arr FindTest) bool {
		return arr.name == 'one'
	})?
	assert find_by_name == FindTest{'one', 4}

	// not found
	if _ := find_last(test_structs, fn (arr FindTest) bool {
		return arr.name == 'nothing'
	})
	{
		assert false
	} else {
		assert true
	}
}

fn test_find_first_last_empty() {
	if _ := find_first[int]([]int{}, fn (x int) bool {
		return true
	}) {
		assert false, 'find_first on an empty array must return none'
	}
	if _ := find_last[int]([]int{}, fn (x int) bool {
		return true
	}) {
		assert false, 'find_last on an empty array must return none'
	}
}

fn test_join_to_string() {
	assert join_to_string[FindTest](test_structs, ':', fn (it FindTest) string {
		return it.name
	}) == 'one:two:three:one'
	assert join_to_string[FindTest](test_structs, '', fn (it FindTest) string {
		return it.name
	}) == 'onetwothreeone'
	assert join_to_string[int]([]int{}, ':', fn (it int) string {
		return '1'
	}) == ''
}

fn test_partition() {
	a := [1, 2, 3, 4, 5, 6, 7, 8]
	lower, upper := partition(a, fn (it int) bool {
		return it < 5
	})
	assert lower.len == 4
	assert upper.len == 4
	assert lower == [1, 2, 3, 4]
	assert upper == [5, 6, 7, 8]

	lower2, upper2 := partition(a, fn (it int) bool {
		return it < 1
	})
	assert lower2.len == 0
	assert upper2.len == 8
}

fn test_each() {
	mut control_sum := 0
	for x in each_values {
		control_sum += x
	}

	each(each_values, fn (x int) {
		println(x)
	})
	mut sum := 0
	mut psum := &sum
	each(each_values, fn [mut psum] (x int) {
		unsafe {
			*psum += x
		}
	})
	assert control_sum == sum
}

fn test_each_indexed() {
	mut control_sum := 0
	f := fn (idx int, x int) int {
		return (idx + 1) * 1000_000 + x
	}
	for idx, x in each_values {
		control_sum += f(idx, x)
	}

	each_indexed(each_values, fn (idx int, x int) {
		println('idx: ${idx}, x: ${x}')
	})
	mut sum := 0
	mut psum := &sum
	each_indexed(each_values, fn [mut psum, f] (idx int, x int) {
		unsafe {
			*psum += f(idx, x)
		}
	})
	assert control_sum == sum
}

fn sorted_copy(values []int) []int {
	mut c := values.clone()
	c.sort()
	return c
}

fn test_permutations_count_and_content() {
	res := permutations(one_to_three)
	assert res.len == 6
	mut seen := map[string]bool{}
	for row in res {
		assert sorted_copy(row) == one_to_three, 'every row must permute the input'
		seen[row.str()] = true
	}
	assert seen.len == 6, 'all permutations must be distinct'
}

fn test_permutations_edge_cases() {
	empty := permutations([]int{})
	assert empty.len == 1 && empty[0].len == 0, 'empty input yields one empty row'
	single := permutations(['x'])
	assert single.len == 1 && single[0] == ['x']
}

fn test_combinations_exact_order() {
	res := combinations([1, 2, 3, 4], 2)
	assert res.len == 6
	assert res[0] == one_to_two
	assert res[2] == [1, 4]
	assert res[5] == [3, 4]
	full := combinations(one_to_two, 2)
	assert full.len == 1 && full[0] == one_to_two
	assert combinations(one_to_three, 0).len == 1
	assert combinations(one_to_two, 3).len == 0
	assert combinations(one_to_two, -1).len == 0
}

fn test_product() {
	res := product(one_to_two, [10, 20])
	assert res.len == 4
	assert res[0] == [1, 10]
	assert res[1] == [1, 20]
	assert res[2] == [2, 10]
	assert res[3] == [2, 20]
	assert product([]int{}, single_one).len == 0
	assert product(single_one, []int{}).len == 0
}
