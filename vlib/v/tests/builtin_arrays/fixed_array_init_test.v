fn test_fixed_array_lit_init() {
	a1 := ['1', '2', '3']!
	assert typeof(a1).name == '[3]string'
	assert '${a1}' == "['1', '2', '3']"
	a2 := ['a', 'b']!
	assert typeof(a2).name == '[2]string'
	assert '${a2}' == "['a', 'b']"
	c1 := [1, 2, 3]!
	assert typeof(c1).name == '[3]int'
	assert '${c1}' == '[1, 2, 3]'
	c2 := [i16(1), 2, 3]!
	assert typeof(c2).name == '[3]i16'
	assert '${c2}' == '[1, 2, 3]'
	mut c3 := [i64(1), 2, 3]!
	assert typeof(c3).name == '[3]i64'
	assert '${c3}' == '[1, 2, 3]'
	mut c4 := [u64(1), 2, 3]!
	assert typeof(c4).name == '[3]u64'
	assert '${c4}' == '[1, 2, 3]'
	mut d1 := [1.1, 2.2, 3.3]!
	assert typeof(d1).name == '[3]f64'
	assert '${d1}' == '[1.1, 2.2, 3.3]'
	mut d2 := [f32(1.1), 2.2, 3.3]!
	assert typeof(d2).name == '[3]f32'
	assert '${d2}' == '[1.1, 2.2, 3.3]'
}

fn test_fixed_type_init() {
	a := [2]int{}
	assert a == [2]int{}
	assert a == [0, 0]!
	assert a == a
	mut c := [3, 3]!
	assert a != c
	assert c == [3, 3]!
	c = [2]int{}
	assert a == c
}

fn test_fixed_custom_init() {
	a := [2]u8{init: 7}
	assert a == [u8(7), 7]!
	mut b := [3]int{}
	assert b == [0, 0, 0]!
	// assign
	b = [3]int{init: 5}
	assert b == [5, 5, 5]!
}

const fixed_array_new_syntax_rows = 2
const fixed_array_new_syntax_cols = 2

fn test_fixed_array_new_syntax_1d() {
	arr1 := [4]f32[1, 2, 3, 4]
	arr2 := [..]f32[1, 2, 3, 4]
	assert arr1 == [f32(1), 2, 3, 4]!
	assert arr2 == arr1
}

fn test_fixed_array_new_syntax_2d() {
	arr1 := [2][2]int[
		[1, 2],
		[3, 4],
	]
	arr2 := [..][..]int[
		[1, 2],
		[3, 4],
	]
	assert arr1[0][0] == 1
	assert arr1[1][1] == 4
	assert arr2 == arr1
}

fn test_fixed_array_new_syntax_with_consts_and_idents() {
	row1 := [..]int[1, 2]
	row2 := [..]int[3, 4]
	arr := [fixed_array_new_syntax_rows][fixed_array_new_syntax_cols]int[
		row1,
		row2,
	]
	assert arr[0] == row1
	assert arr[1] == row2
}

fn test_fixed_array_literal_index() {
	println([1]int{}[0])
	assert [1]int{}[0] == 0

	println([1, 2]![1])
	assert [1, 2]![1] == 2
}

fn test_fixed_array_literal_range_index() {
	arr := [1, 2, 3, 4]![..]
	println(arr)
	println(typeof(arr).name)
	assert typeof(arr).name == '[]int'
	assert '${arr}' == '[1, 2, 3, 4]'
}

fn sum(a ...int) int {
	mut total := 0
	for x in a {
		total += x
	}
	return total
}

fn test_fixed_array_explicit_decompose() {
	arr := [1, 2, 3, 4]!
	assert sum(...arr[..]) == 10
}

fn test_array_of_fixed_array_in_op() {
	mut a := [][2]int{}
	a << [1, 2]!
	println([1, 2]! in a)
	ret := [1, 2]! in a
	println(ret)
	assert ret
}

fn test_fixed_array_of_fixed_array_in_op() {
	mut a := [2][2]int{}
	a[0] = [1, 2]!
	println([1, 2]! in a)
	ret := [1, 2]! in a
	println(ret)
	assert ret
}

fn test_array_of_fixed_array_index() {
	mut a := [][2]int{}
	a << [1, 2]!
	println(a.index([1, 2]!))
	ret := a.index([1, 2]!)
	println(ret)
	assert ret == 0
}

fn test_fixed_array_of_fixed_array_index() {
	mut a := [2][2]int{}
	a[0] = [1, 2]!
	println(a.index([1, 2]!))
	ret := a.index([1, 2]!)
	println(ret)
	assert ret == 0
}

fn test_fixed_array_unsafe_elements_keep_prior_temporaries() {
	mut pointers := unsafe { [3]&u8{} }
	pointers = [c'first', unsafe { nil }, unsafe { nil }]!
	assert unsafe { pointers[0].vstring() } == 'first'
	assert pointers[1] == unsafe { nil }
	assert pointers[2] == unsafe { nil }
	pointers = [c'next', c'last', unsafe { nil }]!
	assert unsafe { pointers[0].vstring() } == 'next'
	assert unsafe { pointers[1].vstring() } == 'last'
	assert pointers[2] == unsafe { nil }
}

struct ArrayElementCounter {
mut:
	value int
}

fn next_array_value(mut count ArrayElementCounter) int {
	count.value++
	return count.value
}

fn test_fixed_array_block_elements_preserve_evaluation_order() {
	mut count := ArrayElementCounter{}
	values := [next_array_value(mut count), unsafe { next_array_value(mut count) },
		unsafe { next_array_value(mut count) }]!
	assert values == [1, 2, 3]!
	assert count.value == 3
}
