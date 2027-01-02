import os

fn test_pointer() {
	mut arr := []&int{}
	a := 1
	b := 2
	c := 3
	arr << &a
	arr << &b
	arr << &c
	assert *arr[0] == 1
	arr[1] = &c
	assert *arr[1] == 3
	mut d_arr := [arr] // [][]&int
	d_arr << arr
	assert *d_arr[0][1] == 3
	println(*d_arr[0][1])
	assert *d_arr[1][0] == 1
}

fn test_assign() {
	mut arr := [2, 4, 8, 16, 32, 64, 128]
	arr[0] = 2
	arr[1] &= 255
	arr[2] |= 255
	arr[3] <<= 4
	arr[4] >>= 4
	arr[5] %= 5
	arr[6] ^= 3
	assert arr[0] == 2
	assert arr[1] == 4 & 255
	assert arr[2] == 8 | 255
	assert arr[3] == 16 << 4
	assert arr[4] == 32 >> 4
	assert arr[5] == 64 % 5
	assert arr[6] == 128 ^ 3
}

fn test_ints() {
	mut a := [1, 5, 2, 3]
	assert a.len == 4
	assert a[0] == 1
	assert a[2] == 2
	assert a.last() == 3
	a << 4
	assert a.len == 5
	assert a[4] == 4
	assert a.last() == 4
	s := a.str()
	assert s == '[1, 5, 2, 3, 4]'
	assert a[1] == 5
	assert a.last() == 4
}

fn test_deleting() {
	mut a := [1, 5, 2, 3, 4]
	assert a.len == 5
	assert a.str() == '[1, 5, 2, 3, 4]'
	a.delete(0)
	assert a.str() == '[5, 2, 3, 4]'
	assert a.len == 4
	a.delete(1)
	assert a.str() == '[5, 3, 4]'
	assert a.len == 3
	a.delete(a.len - 1)
	assert a.str() == '[5, 3]'
	assert a.len == 2
}

fn test_slice_delete() {
	mut a := [1.5, 2.5, 3.25, 4.5, 5.75]
	b := unsafe { a[2..4] }
	a.delete(0)
	assert a == [2.5, 3.25, 4.5, 5.75]
	assert b == [3.25, 4.5]
	a = [3.75, 4.25, -1.5, 2.25, 6.0]
	c := unsafe { a[..3] }
	a.delete(2)
	assert a == [3.75, 4.25, 2.25, 6.0]
	assert c == [3.75, 4.25, -1.5]
}

const one_to_three = [1, 2, 3]
const one_to_four = [1, 2, 3, 4]
const one_to_five = [1, 2, 3, 4, 5]
const three_to_one = [3, 2, 1]

fn test_delete_last_uses_in_place_fast_path_for_unique_arrays() {
	mut a := [1, 2, 3, 4]
	old_data := a.data
	a.delete(a.len - 1)
	assert a == one_to_three
	assert a.data == old_data
	assert a.cap == 4
	unsafe {
		assert (&int(a.data))[a.len] == 0
	}
}

fn test_delete_last_detaches_when_a_slice_exists() {
	mut a := [1, 2, 3, 4]
	b := unsafe { a[..a.len] }
	old_data := a.data
	a.delete(a.len - 1)
	assert a == one_to_three
	assert b == one_to_four
	assert a.data != old_data
}

fn test_delete_last_clears_removed_slot_for_unique_arrays() {
	mut a := [1, 2, 3, 4]
	old_data := a.data
	a.delete_last()
	assert a == one_to_three
	assert a.data == old_data
	assert a.cap == 4
	unsafe {
		assert (&int(a.data))[a.len] == 0
	}
}

fn test_delete_many() {
	mut a := [1, 2, 3, 4, 5, 6, 7, 8, 9]
	b := unsafe { a[2..6] }
	a.delete_many(4, 3)
	assert a == [1, 2, 3, 4, 8, 9]
	assert b == [3, 4, 5, 6]
	c := unsafe { a[..a.len] }
	a.delete_many(2, 0) // this should just clone
	a[1] = 17
	assert a == [1, 17, 3, 4, 8, 9]
	assert c == [1, 2, 3, 4, 8, 9]
	a.delete_many(0, a.len)
	assert a == []int{}
}

fn int_array_with_spare_cap() []int {
	mut a := []int{len: 5, cap: 8}
	for i in 0 .. a.len {
		a[i] = i + 1
	}
	return a
}

fn test_delete_many_unique_arrays_use_in_place_fast_path() {
	mut a := int_array_with_spare_cap()
	old_data := a.data
	a.delete_many(1, 2)
	assert a == [1, 4, 5]
	assert a.data == old_data
	assert a.cap == 8
	unsafe {
		assert (&int(a.data))[a.len] == 0
		assert (&int(a.data))[a.len + 1] == 0
	}
}

fn test_insert_detaches_parent_with_existing_slice() {
	mut a := int_array_with_spare_cap()
	mut b := unsafe { a[1..4] }
	a.insert(0, 99)
	assert a == [99, 1, 2, 3, 4, 5]
	assert b == [2, 3, 4]
	b[0] = 42
	assert a == [99, 1, 2, 3, 4, 5]
}

fn test_slice_pop_detaches_immediately() {
	mut a := int_array_with_spare_cap()
	mut b := unsafe { a[1..4] }
	last := b.pop()
	b[0] = 20
	b << 99
	assert last == 4
	assert a == one_to_five
	assert b == [20, 3, 99]
}

fn test_slice_trim_detaches_immediately() {
	mut a := int_array_with_spare_cap()
	mut b := unsafe { a[1..4] }
	b.trim(1)
	b[0] = 20
	b << 99
	assert a == one_to_five
	assert b == [20, 99]
}

fn test_slice_clear_detaches_immediately() {
	mut a := int_array_with_spare_cap()
	mut b := unsafe { a[1..4] }
	b.clear()
	b << 77
	assert a == one_to_five
	assert b == [77]
}

fn test_short() {
	a := [1, 2, 3]
	assert a.len == 3
	assert a.cap == 3
	assert a[0] == 1
	assert a[1] == 2
	assert a[2] == 3
}

fn test_large() {
	mut a := [0].repeat(0)
	for i in 0 .. 10000 {
		a << i
	}
	assert a.len == 10000
	assert a[234] == 234
}

struct Chunk {
	val string
}

struct Kkk {
	q []Chunk
}

fn test_empty() {
	mut chunks := []Chunk{}
	a := Chunk{}
	assert chunks.len == 0
	chunks << a
	assert chunks.len == 1
	chunks = []
	assert chunks.len == 0
	chunks << a
	assert chunks.len == 1
}

fn test_push() {
	mut a := []int{}
	a << 1
	a << 3
	assert a[1] == 3
	assert a.str() == '[1, 3]'
}

fn test_insert() {
	mut a := [1, 2]
	a.insert(0, 3)
	assert a[0] == 3
	assert a[2] == 2
	assert a.len == 3
	a.insert(1, 4)
	assert a[1] == 4
	assert a[2] == 1
	assert a.len == 4
	a.insert(4, 5)
	assert a[4] == 5
	assert a[3] == 2
	assert a.len == 5
	mut b := []f64{}
	assert b.len == 0
	b.insert(0, f64(1.1))
	assert b.len == 1
	assert b[0] == f64(1.1)
}

fn test_insert_many() {
	mut a := [3, 4]
	a.insert(0, [1, 2])
	assert a == one_to_four
	b := [5, 6]
	a.insert(1, b)
	assert a == [1, 5, 6, 2, 3, 4]
}

fn test_prepend() {
	mut a := []int{}
	assert a.len == 0
	a.prepend(1)
	assert a.len == 1
	assert a[0] == 1
	mut b := []f64{}
	assert b.len == 0
	b.prepend(f64(1.1))
	assert b.len == 1
	assert b[0] == f64(1.1)
}

fn test_prepend_many() {
	mut a := [3, 4]
	a.prepend([1, 2])
	assert a == one_to_four
	b := [5, 6]
	a.prepend(b)
	assert a == [5, 6, 1, 2, 3, 4]
}

type Strings = []string

fn test_aliases_of_array_insert() {
	mut strs := Strings(['hi'])
	strs.insert(0, '22')
	assert strs == ['22', 'hi']
	strs.insert(1, ['11'])
	assert strs == ['22', '11', 'hi']
}

fn test_aliases_of_array_prepend() {
	mut strs := Strings(['hi'])
	strs.prepend('22')
	assert strs == ['22', 'hi']
	strs.prepend(['44', '33'])
	assert strs == ['44', '33', '22', 'hi']
}

fn test_strings() {
	a := ['a', 'b', 'c']
	assert a.str() == "['a', 'b', 'c']"
}

/*
fn test_compare_ints() {
    assert compare_ints(1, 2) == -1
    assert compare_ints(2, 1) == 1
    assert compare_ints(0, 0) == 0

    a := 1
    b := 2
    assert compare_ints(a, b) == -1
    assert compare_ints(b, a) == 1
    assert compare_ints(a, a) == 0
}
*/

fn test_repeat_int() {
	a := [1234].repeat(5)
	// dump(a)
	assert a.len == 5
	for x in a {
		assert x == 1234
	}
}

fn test_repeat_f64() {
	a := [1.1].repeat(10)
	// dump(a)
	assert a.len == 10
	assert a[0] == 1.1
	assert a[5] == 1.1
	assert a[9] == 1.1
}

fn test_repeat_f32() {
	a := [f32(1.1)].repeat(10)
	// dump(a)
	assert a.len == 10
	assert a[0] == f32(1.1)
	assert a[5] == f32(1.1)
	assert a[9] == f32(1.1)
}

fn test_repeat_i64() {
	a := [i64(-123)].repeat(10)
	// dump(a)
	assert a.len == 10
	assert a[0] == -123
	assert a[5] == -123
	assert a[9] == -123
}

fn test_repeat_u64() {
	a := [u64(123)].repeat(10)
	assert a[0] == 123
	assert a[5] == 123
	assert a[9] == 123
}

fn test_repeat_several_ints() {
	a := [1, 2].repeat(2)
	// dump(a)
	assert a.len == 4
	assert a[0] == 1
	assert a[1] == 2
	assert a[2] == 1
	assert a[3] == 2
}

fn test_repeat_several_strings_2() {
	a := ['1', 'abc'].repeat(2)
	// dump(a)
	assert a.len == 4
	assert a[0] == '1'
	assert a[1] == 'abc'
	assert a[2] == '1'
	assert a[3] == 'abc'
}

fn test_repeat_several_strings_0() {
	mut a := ['1', 'abc'].repeat(0)
	// dump(a)
	assert a.len == 0
	a << 'abc'
	assert a[0] == 'abc'
}

fn test_deep_repeat() {
	mut a3 := [[[1, 1], [2, 2], [3, 3]], [[4, 4], [5, 5], [6, 6]]]
	r := a3.repeat(3)
	// dump(r)
	a3[1][1][0] = 17
	assert r == [
		[[1, 1], [2, 2], [3, 3]],
		[[4, 4], [5, 5], [6, 6]],
		[[1, 1], [2, 2], [3, 3]],
		[[4, 4], [5, 5], [6, 6]],
		[[1, 1], [2, 2], [3, 3]],
		[[4, 4], [5, 5], [6, 6]],
	]
	assert a3 == [[[1, 1], [2, 2], [3, 3]], [[4, 4], [17, 5], [6, 6]]]
}

interface RepeatClonedInterfaceValue {
	get_value() int
mut:
	change()
}

struct RepeatClonedStructValue {
mut:
	value int
}

fn (sample RepeatClonedStructValue) get_value() int {
	return sample.value
}

fn (mut sample RepeatClonedStructValue) change() {
	sample.value += 2
}

fn test_repeat_clones_interface_elements() {
	mut samples := [
		RepeatClonedInterfaceValue(RepeatClonedStructValue{
			value: 1
		}),
		RepeatClonedInterfaceValue(RepeatClonedStructValue{
			value: 2
		}),
	].repeat(2)
	samples[0].change()
	samples[1].change()
	samples[1].change()
	assert samples[0].get_value() == 3
	assert samples[1].get_value() == 6
	assert samples[2].get_value() == 1
	assert samples[3].get_value() == 2
}

fn test_right() {
	a := [1, 2, 3, 4]
	c := a[1..a.len]
	d := a[1..]
	assert c[0] == 2
	assert c[1] == 3
	assert d[0] == 2
	assert d[1] == 3
}

fn test_left() {
	a := [1, 2, 3]
	c := a[0..2]
	d := a[..2]
	assert c[0] == 1
	assert c[1] == 2
	assert d[0] == 1
	assert d[1] == 2
}

fn test_slice() {
	a := [1, 2, 3, 4]
	b := a[2..4]
	assert b.len == 2
	assert a[1..2].len == 1
	assert a.len == 4
}

fn test_push_many() {
	mut a := [1, 2, 3]
	b := [4, 5, 6]
	a << b
	assert a.len == 6
	assert a[0] == 1
	assert a[3] == 4
	assert a[5] == 6
}

fn test_push_many_self_append_with_growth() {
	mut a := [u8(`a`), `b`, `c`]
	a << a
	assert a.bytestr() == 'abcabc'
	a << a
	assert a.bytestr() == 'abcabcabcabc'
}

fn test_reverse() {
	a := [1, 2, 3, 4]
	b := ['test', 'array', 'reverse']
	c := a.reverse()
	println(c)
	d := b.reverse()
	for i, _ in c {
		assert c[i] == a[a.len - i - 1]
	}
	for i, _ in d {
		assert d[i] == b[b.len - i - 1]
	}
	e := []int{}
	f := e.reverse()
	assert f.len == 0
}

fn test_reverse_single_element_does_not_alias() {
	a := [1]
	mut b := a.reverse()
	b[0] = 5
	assert a == [1]
}

const c_n = 5

struct Foooj {
	a [5]int // c_n
}

fn test_fixed() {
	mut nums := [4]int{}
	// x := nums[1..3]
	// assert x.len == 2
	assert nums[0] == 0
	assert nums[1] == 0
	assert nums[2] == 0
	assert nums[3] == 0
	nums[1] = 7
	assert nums[1] == 7
	nums2 := [5]int{} // c_n
	assert nums2[c_n - 1] == 0
}

fn modify(mut numbers []int) {
	numbers[0] = 777
}

fn test_mut_slice() {
	mut n := [1, 2, 3]
	// modify(mut n)
	modify(mut n[..2])
	assert n[0] == 777
	modify(mut n[2..])
	assert n[2] == 777
	println(n)
}

fn double_up(mut a []int) {
	for i := 0; i < a.len; i++ {
		a[i] = a[i] * 2
	}
}

fn double_up_v2(mut a []int) {
	for i, _ in a {
		a[i] = a[i] * 2 // or val*2, doesn't matter
	}
}

fn test_mut_arg() {
	mut arr := [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
	double_up(mut arr)
	assert arr.str() == '[2, 4, 6, 8, 10, 12, 14, 16, 18, 20]'
	arr = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
	double_up_v2(mut arr)
	assert arr.str() == '[2, 4, 6, 8, 10, 12, 14, 16, 18, 20]'
}

fn test_clone() {
	nums := [1, 2, 3, 4, 100]
	_ = nums
	nums2 := nums.clone()
	assert nums2.len == 5
	assert nums.str() == '[1, 2, 3, 4, 100]'
	assert nums2.str() == '[1, 2, 3, 4, 100]'
	assert nums[1..3].str() == '[2, 3]'
}

/*
fn test_copy() {
	a := [1, 2, 3]
	b := a
	assert b[0] == 1
	assert b[1] == 2
	assert b[2] == 3
}
*/
fn test_multi_array_clone() {
	// 2d array_int
	mut a2_1 := [[1, 2, 3], [4, 5, 6]]
	mut a2_2 := a2_1.clone()
	a2_1[0][1] = 0
	a2_2[1][0] = 0
	assert a2_1 == [[1, 0, 3], [4, 5, 6]]
	assert a2_2 == [[1, 2, 3], [0, 5, 6]]
	// 2d array_string
	mut b2_1 := [['1', '2', '3'], ['4', '5', '6']]
	mut b2_2 := b2_1.clone()
	b2_1[0][1] = '0'
	b2_2[1][0] = '0'
	assert b2_1 == [['1', '0', '3'], ['4', '5', '6']]
	assert b2_2 == [['1', '2', '3'], ['0', '5', '6']]
	// 3d array_int
	mut a3_1 := [[[1, 1], [2, 2], [3, 3]], [[4, 4], [5, 5], [6, 6]]]
	mut a3_2 := a3_1.clone()
	a3_1[0][0][1] = 0
	a3_2[0][1][0] = 0
	assert a3_1 == [[[1, 0], [2, 2], [3, 3]], [[4, 4], [5, 5], [6, 6]]]
	assert a3_2 == [[[1, 1], [0, 2], [3, 3]], [[4, 4], [5, 5], [6, 6]]]
	// 3d array_string
	mut b3_1 := [[['1', '1'], ['2', '2'], ['3', '3']], [['4', '4'], ['5', '5'], ['6', '6']]]
	mut b3_2 := b3_1.clone()
	b3_1[0][0][1] = '0'
	b3_2[0][1][0] = '0'
	assert b3_1 == [[['1', '0'], ['2', '2'], ['3', '3']], [['4', '4'], ['5', '5'], ['6', '6']]]
	assert b3_2 == [[['1', '1'], ['0', '2'], ['3', '3']], [['4', '4'], ['5', '5'], ['6', '6']]]
}

fn test_doubling() {
	mut nums := [1, 2, 3, 4, 5]
	for i in 0 .. nums.len {
		nums[i] *= 2
	}
	println(nums.str())
	assert nums.str() == '[2, 4, 6, 8, 10]'
}

struct Test2 {
	one int
	two int
}

struct Test {
	a string
mut:
	b []Test2
}

fn (t Test2) str() string {
	return '{${t.one} ${t.two}}'
}

fn (t Test) str() string {
	return '{${t.a} ${t.b}}'
}

fn test_struct_print() {
	mut a := Test{
		a: 'Test'
		b: []
	}
	b := Test2{
		one: 1
		two: 2
	}
	a.b << b
	a.b << b
	assert a.str() == '{Test [{1 2}, {1 2}]}'
	assert b.str() == '{1 2}'
	assert a.b.str() == '[{1 2}, {1 2}]'
}

fn test_single_element() {
	mut a := [1]
	a << 2
	assert a.len == 2
	assert a[0] == 1
	assert a[1] == 2
	println(a)
}

fn test_find_index() {
	// string
	a := ['v', 'is', 'great']
	assert a.index('v') == 0
	assert a.index('is') == 1
	assert a.index('gre') == -1
	// int
	b := [1, 2, 3, 4]
	assert b.index(1) == 0
	assert b.index(4) == 3
	assert b.index(5) == -1
	// byte
	c := [0x22, 0x33, 0x55]
	assert c.index(0x22) == 0
	assert c.index(0x55) == 2
	assert c.index(0x99) == -1
	// char
	d := [`a`, `b`, `c`]
	assert d.index(`b`) == 1
	assert d.index(`c`) == 2
	assert d.index(`u`) == -1
}

fn test_find_last_index() {
	// string
	a := ['v', 'is', 'great', 'is', 'k', 'm']
	assert a.last_index('v') == 0
	assert a.last_index('is') == 3
	assert a.last_index('gre') == -1
	// int
	b := [1, 2, 3, 4, 0, 1, 2, 3, 0, 1, 2, 3]
	assert b.last_index(1) == 9
	assert b.last_index(4) == 3
	assert b.last_index(5) == -1
	// byte
	c := [0x22, 0x33, 0x55, 0x22, 0x44, 0x55]
	assert c.last_index(0x22) == 3
	assert c.last_index(0x55) == 5
	assert c.last_index(0x99) == -1
	// char
	d := [`a`, `b`, `c`, `e`, `a`, `b`, `c`, `k`]
	assert d.last_index(`b`) == 5
	assert d.last_index(`c`) == 6
	assert d.last_index(`u`) == -1
}

fn test_multi() {
	a := [[1, 2, 3], [4, 5, 6]]
	assert a.len == 2
	assert a[0].len == 3
	assert a[0][0] == 1
	assert a[0][2] == 3
	assert a[1][2] == 6
	b := [[[1, 2, 3], [4, 5, 6]], [[1, 2]]]
	assert b[0][0][0] == 1
}

fn test_in() {
	a := [1, 2, 3]
	assert 1 in a
	assert 2 in a
	assert 3 in a
	assert 4 !in a
	assert 0 !in a
	assert 0 !in a
	assert 4 !in a
	b := [1, 4, 0]
	c := [3, 6, 2, 0]
	assert 0 in b
	assert 0 in c
}

fn sum(prev int, curr int) int {
	return prev + curr
}

fn sub(prev int, curr int) int {
	return prev - curr
}

fn filter_test_helper_1(a int) bool {
	return a > 3
}

fn test_filter() {
	a := [1, 2, 3, 4, 5, 6]
	b := a.filter(it % 2 == 0)
	assert b.len == 3
	assert b[0] == 2
	assert b[1] == 4
	assert b[2] == 6
	c := ['v', 'is', 'awesome']
	d := c.filter(it.len > 1)
	assert d[0] == 'is'
	assert d[1] == 'awesome'
	////////
	arr := [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
	println(arr.filter(it % 2 == 0 || it % 3 == 0))
	assert true
	assert [1, 2, 3].len == 3
	mut mut_arr := [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
	mut_arr = mut_arr.filter(it < 4)
	assert mut_arr.len == 3
	assert a.filter(filter_test_helper_1) == [4, 5, 6]
	assert [1, 5, 10].filter(filter_test_helper_1) == [5, 10]
}

fn test_anon_fn_filter() {
	filter_num := fn (i int) bool {
		return i % 2 == 0
	}
	assert [1, 2, 3, 4, 5].filter(filter_num) == [2, 4]
}

fn test_anon_fn_arg_filter() {
	a := [1, 2, 3, 4].filter(fn (i int) bool {
		return i % 2 == 0
	})
	assert a == [2, 4]
}

fn map_test_helper_1(i int) int {
	return i * i
}

fn map_test_helper_2(i int, b string) int {
	return i + b.len
}

fn map_test_helper_3(i int, b []string) int {
	return i + b.map(it.len)[i % b.len]
}

fn test_map() {
	nums := [1, 2, 3, 4, 5, 6]
	strs := ['v', 'is', 'awesome']
	// assert nums.map() == <error>
	// assert nums.map(it, 'excessive') == <error>
	// identity
	assert nums.map(it) == [1, 2, 3, 4, 5, 6]
	assert strs.map(it) == ['v', 'is', 'awesome']
	assert nums.map(it - it) == [0, 0, 0, 0, 0, 0]
	assert nums.map(it - it)[0] == 0
	// type switch
	assert nums.map(it * 10) == [10, 20, 30, 40, 50, 60]
	assert nums.map(it * it) == [1, 4, 9, 16, 25, 36]
	assert nums.map('${it}') == ['1', '2', '3', '4', '5', '6']
	assert nums.map(it % 2 == 0) == [false, true, false, true, false, true]
	assert strs.map(it.to_upper()) == ['V', 'IS', 'AWESOME']
	assert strs.map(it == 'awesome') == [false, false, true]
	assert strs.map(it.len in nums) == [true, true, false]
	assert strs.map(int(7)) == [7, 7, 7]
	// external func
	assert nums.map(map_test_helper_1(it)) == [1, 4, 9, 16, 25, 36]
	assert nums.map(map_test_helper_2(it, 'bb')) == [3, 4, 5, 6, 7, 8]
	assert nums.map(map_test_helper_3(it, strs)) == [3, 9, 4, 6, 12, 7]
	// empty array as input
	assert []int{len: 0}.map(it * 2) == []
	// nested maps (where it is of same type)
	assert nums.map(strs.map(int(7)) == [7, 7, 7]) == [true, true, true, true, true, true]
	assert nums.map('${it}' + strs.map('a')[0]) == ['1a', '2a', '3a', '4a', '5a', '6a']
	assert nums.map(it + strs.map(int(7))[0]) == [8, 9, 10, 11, 12, 13]
	assert nums.map(it + strs.map(it.len)[0]) == [2, 3, 4, 5, 6, 7]
	assert strs.map(it.len + strs.map(it.len)[0]) == [2, 3, 8]
	// nested (different it types)
	assert strs.map(it[nums.map(it - it)[0]]) == [u8(`v`), `i`, `a`]
	assert nums[0..3].map('${it}' + strs.map(it)[it - 1]) == ['1v', '2is', '3awesome']
	assert nums.map(map_test_helper_1) == [1, 4, 9, 16, 25, 36]
	assert [1, 5, 10].map(map_test_helper_1) == [1, 25, 100]
	assert nums == [1, 2, 3, 4, 5, 6]
	assert strs == ['v', 'is', 'awesome']
}

fn test_anon_fn_map() {
	add_num := fn (i int) int {
		return i + 1
	}
	assert [1, 2, 3].map(add_num) == [2, 3, 4]
}

fn test_multi_anon_fn_map() {
	a := [1, 2, 3].map(fn (i int) int {
		return i + 1
	})
	b := [1, 2, 3].map(fn (i int) int {
		return i + 2
	})
	assert a == [2, 3, 4]
	assert b == [3, 4, 5]
}

fn test_anon_fn_arg_map() {
	a := [1, 2, 3].map(fn (i int) int {
		return i + 1
	})
	assert a == [2, 3, 4]
}

fn test_anon_fn_arg_different_type_map() {
	i_to_str := fn (i int) string {
		return i.str()
	}
	a := [1, 2, 3].map(i_to_str)
	assert a == ['1', '2', '3']
}

fn test_anon_fn_inline_different_type_map() {
	a := [1, 2, 3].map(fn (i int) string {
		return i.str()
	})
	assert a == ['1', '2', '3']
}

fn test_array_str() {
	numbers := [1, 2, 3]
	assert numbers == [1, 2, 3]
	numbers2 := [numbers, [4, 5, 6]] // dup str() bug
	println(numbers2)
	assert true
	assert numbers.str() == '[1, 2, 3]'
	assert numbers2.str() == '[[1, 2, 3], [4, 5, 6]]'
}

struct User {
	age  int
	name string
}

fn test_eq() {
	assert [5, 6, 7] != [6, 7]
	assert [`a`, `b`] == [`a`, `b`]
	assert [User{
		age:  22
		name: 'bob'
	}] == [User{
		age:  22
		name: 'bob'
	}]
	assert [{
		'bob': 22
	}, {
		'tom': 33
	}] == [{
		'bob': 22
	}, {
		'tom': 33
	}]
	assert [[1, 2, 3], [4]] == [[1, 2, 3], [4]]
}

fn test_fixed_array_eq() {
	a1 := [1, 2, 3]!
	assert a1 == [1, 2, 3]!
	assert a1 != [2, 3, 4]!

	a2 := [[1, 2]!, [3, 4]!]!
	assert a2 == [[1, 2]!, [3, 4]!]!
	assert a2 != [[3, 4]!, [1, 2]!]!

	// TODO: fixed arrays of dynamic arrays not yet supported in ARM64 backend
	// a3 := [[1, 2], [3, 4]]!
	// assert a3 == [[1, 2], [3, 4]]!
	// assert a3 != [[1, 1], [2, 2]]!
	// a4 := [[`a`, `b`], [`c`, `d`]]!
	// assert a4 == [[`a`, `b`], [`c`, `d`]]!
	// assert a4 != [[`c`, `a`], [`a`, `b`]]!
	// a5 := [['aaa', 'bbb'], ['ccc', 'ddd']]!
	// assert a5 == [['aaa', 'bbb'], ['ccc', 'ddd']]!
	// assert a5 != [['abc', 'def'], ['ccc', 'ddd']]!
	// a6 := [['aaa', 'bbb']!, ['ccc', 'ddd']!]!
	// assert a6 == [['aaa', 'bbb']!, ['ccc', 'ddd']!]!
	// assert a6 != [['aaa', 'bbb']!, ['aaa', 'ddd']!]!
	// a7 := [[1, 2]!, [3, 4]!]
	// assert a7 == [[1, 2]!, [3, 4]!]
	// assert a7 != [[2, 3]!, [1, 2]!]
	// a8 := [['aaa', 'bbb']!, ['ccc', 'ddd']!]
	// assert a8 == [['aaa', 'bbb']!, ['ccc', 'ddd']!]
	// assert a8 != [['bbb', 'aaa']!, ['cccc', 'dddd']!]
}

fn test_fixed_array_literal_eq() {
	assert [1, 2, 3]! == [1, 2, 3]!
	// TODO: fixed array literal != comparison in ARM64 backend
	// assert [1, 1, 1]! != [1, 2, 3]!
	// assert [[1, 2], [3, 4]]! == [[1, 2], [3, 4]]!
	// assert [[1, 1], [2, 2]]! != [[1, 2], [3, 4]]!
	// assert [[1, 1]!, [2, 2]!]! == [[1, 1]!, [2, 2]!]!
	// assert [[1, 1]!, [2, 2]!]! != [[1, 2]!, [2, 3]!]!
	// assert [[1, 1]!, [2, 2]!] == [[1, 1]!, [2, 2]!]
	// assert [[1, 1]!, [2, 2]!] != [[1, 2]!, [2, 3]!]
	// vfmt off
	assert ([1, 2, 3]!) == [1, 2, 3]!
	// vfmt on
}

fn test_sort() {
	mut a := ['hi', '1', '5', '3']
	a.sort()
	assert a == ['1', '3', '5', 'hi']

	mut nums := [67, -3, 108, 42, 7]
	nums.sort()
	assert nums == [-3, 7, 42, 67, 108]

	nums.sort(a < b)
	assert nums == [-3, 7, 42, 67, 108]

	nums.sort(b < a)
	assert nums == [108, 67, 42, 7, -3]

	mut users := [User{22, 'Peter'}, User{20, 'Bob'}, User{25, 'Alice'}]
	users.sort(a.age < b.age)
	assert users[0].age == 20
	assert users[1].age == 22
	assert users[2].age == 25
	assert users[0].name == 'Bob'
	assert users[1].name == 'Peter'
	assert users[2].name == 'Alice'

	users.sort(a.age > b.age)
	assert users[0].age == 25
	assert users[1].age == 22
	assert users[2].age == 20

	users.sort(b.age > a.age)
	assert users[0].age == 20
	assert users[1].age == 22
	assert users[2].age == 25

	users.sort(a.name < b.name)
	assert users[0].name == 'Alice'
	assert users[1].name == 'Bob'
	assert users[2].name == 'Peter'
}

fn test_sort_preserves_relative_order_for_equal_elements() {
	source := [User{4, 'B'}, User{4, 'A'}, User{5, 'C'}]

	mut sorted := source.clone()
	sorted.sort(a.age > b.age)
	assert sorted[0].name == 'C'
	assert sorted[1].name == 'B'
	assert sorted[2].name == 'A'

	copy := source.sorted(a.age > b.age)
	assert copy[0].name == 'C'
	assert copy[1].name == 'B'
	assert copy[2].name == 'A'
}

fn test_sort_with_compare() {
	mut a := ['hi', '1', '5', '3']
	a.sort_with_compare(fn (a &string, b &string) int {
		if a < b {
			return -1
		}
		if a > b {
			return 1
		}
		return 0
	})
	assert a == ['1', '3', '5', 'hi']
}

fn test_sort_with_compare_preserves_relative_order_for_equal_elements() {
	source := [User{4, 'B'}, User{4, 'A'}, User{5, 'C'}]

	mut sorted := source.clone()
	sorted.sort_with_compare(fn (a &User, b &User) int {
		if a.age > b.age {
			return -1
		}
		if a.age < b.age {
			return 1
		}
		return 0
	})
	assert sorted[0].name == 'C'
	assert sorted[1].name == 'B'
	assert sorted[2].name == 'A'

	copy := source.sorted_with_compare(fn (a &User, b &User) int {
		if a.age > b.age {
			return -1
		}
		if a.age < b.age {
			return 1
		}
		return 0
	})
	assert copy[0].name == 'C'
	assert copy[1].name == 'B'
	assert copy[2].name == 'A'
}

fn test_rune_sort() {
	mut bs := [`f`, `e`, `d`, `b`, `c`, `a`]
	bs.sort()
	println(bs)
	assert bs == [`a`, `b`, `c`, `d`, `e`, `f`]

	bs.sort(a > b)
	println(bs)
	assert bs == [`f`, `e`, `d`, `c`, `b`, `a`]

	bs.sort(a < b)
	println(bs)
	assert bs == [`a`, `b`, `c`, `d`, `e`, `f`]
}

fn test_sort_by_different_order_of_a_b() {
	mut x := [1, 2, 3]
	x.sort(a < b)
	println(x)
	assert x == one_to_three

	mut y := [1, 2, 3]
	y.sort(b < a)
	println(y)
	assert y == three_to_one
}

fn test_f32_sort() {
	mut f := [f32(50.0), 15, 1, 79, 38, 0, 27]
	f.sort()
	assert f == [f32(0.0), 1, 15, 27, 38, 50, 79]

	f.sort(a < b)
	assert f == [f32(0.0), 1, 15, 27, 38, 50, 79]

	f.sort(b > a)
	assert f == [f32(0.0), 1, 15, 27, 38, 50, 79]

	f.sort(b < a)
	assert f == [f32(79.0), 50, 38, 27, 15, 1, 0]

	f.sort(a > b)
	assert f == [f32(79.0), 50, 38, 27, 15, 1, 0]
}

fn test_f64_sort() {
	mut f := [50.0, 15, 1, 79, 38, 0, 27]
	f.sort()
	assert f[0] == 0.0
	assert f[1] == 1.0
	assert f[6] == 79.0
}

fn test_i64_sort() {
	mut f := [i64(50), 15, 1, 79, 38, 0, 27]
	f.sort()
	assert f[0] == 0
	assert f[1] == 1
	assert f[6] == 79
}

// Equal integers are the same value, so the order of `<` leaves one possible result.
fn test_integer_sort_value_result() {
	mut i64s := [i64(3), -1, 3, 0, -1, max_i64, min_i64, 3, 0]
	i64s.sort()
	assert i64s == [min_i64, -1, -1, 0, 0, 3, 3, 3, max_i64]
	mut ints := [50, -15, 1, 79, 1, 38, 0, -15, 27, 1]
	ints.sort()
	assert ints == [-15, -15, 0, 1, 1, 1, 27, 38, 50, 79]
	assert [u8(200), 3, 255, 0, 3, 127, 128].sorted() == [u8(0), 3, 3, 127, 128, 200, 255]
	assert [i8(-128), 127, 0, -1, 1, -1].sorted() == [i8(-128), -1, -1, 0, 1, 127]
	assert [u64(1) << 63, 1, max_u64, 0, 1].sorted() == [u64(0), 1, 1, u64(1) << 63, max_u64]
	assert []int{}.sorted() == []int{}
	assert [7].sorted() == [7]
	assert [7, -7].sorted() == [-7, 7]
	mut seed := u64(29991)
	mut large := []i64{cap: 5000}
	for _ in 0 .. 5000 {
		seed = seed * 6364136223846793005 + 1442695040888963407
		large << i64(seed >> 52) - 2048
	}
	sorted := large.sorted()
	assert sorted == large.sorted(a < b)
	for i in 1 .. sorted.len {
		assert sorted[i - 1] <= sorted[i]
	}
	large.sort()
	assert large == sorted
	large.reverse_in_place()
	large.sort()
	assert large == sorted
}

// float_sort_bits returns the bytes of a float as an integer. `-0.0 == 0.0`, and a
// NaN is not equal to itself, so only the bits show which element went where.
fn float_sort_bits[T](x T) u64 {
	value := x
	mut bits := u64(0)
	unsafe { vmemcpy(&bits, &value, int(sizeof(T))) }
	return bits
}

fn float_array_sort_bits[T](a []T) []u64 {
	mut res := []u64{cap: a.len}
	for x in a {
		res << float_sort_bits(x)
	}
	return res
}

fn f64_from_sort_bits(bits u64) f64 {
	mut x := f64(0)
	unsafe { vmemcpy(&x, &bits, int(sizeof(f64))) }
	return x
}

fn f32_from_sort_bits(bits u32) f32 {
	mut x := f32(0)
	unsafe { vmemcpy(&x, &bits, int(sizeof(f32))) }
	return x
}

// float_sort_model sorts by the order that `sort()` documents for floats, with a
// plain insertion sort: ascending by `<`, NaNs last, and the elements that `<`
// does not tell apart in their input order.
fn float_sort_model[T](input []T) []T {
	mut res := []T{cap: input.len}
	for x in input {
		if x != x {
			continue
		}
		mut i := res.len
		res << x
		for i > 0 && x < res[i - 1] {
			res[i] = res[i - 1]
			i--
		}
		res[i] = x
	}
	for x in input {
		if x != x {
			res << x
		}
	}
	return res
}

// f64_sort_input returns `n` floats in which a few ordinary values repeat among
// both zeros, both infinities and NaNs. Every NaN has its own payload, so that
// the order of the NaNs is visible too.
fn f64_sort_input(n int) []f64 {
	mut seed := u32(n) * 2654435761 + 29991
	mut res := []f64{cap: n}
	for i in 0 .. n {
		seed = seed * 1664525 + 1013904223
		kind := (seed >> 16) % 12
		res << match kind {
			0 { 0.0 }
			1 { f64_from_sort_bits(0x8000000000000000) }
			2 { f64_from_sort_bits(0x7ff8000000000000 | u64(i + 1)) }
			3 { f64_from_sort_bits(0xfff8000000000000 | u64(i + 1)) }
			4 { f64_from_sort_bits(0x7ff0000000000000) }
			5 { f64_from_sort_bits(0xfff0000000000000) }
			else { f64(int((seed >> 8) % 41) - 20) * 0.25 }
		}
	}
	return res
}

// f32_sort_input is `f64_sort_input` for `f32`.
fn f32_sort_input(n int) []f32 {
	mut seed := u32(n) * 2654435761 + 29991
	mut res := []f32{cap: n}
	for i in 0 .. n {
		seed = seed * 1664525 + 1013904223
		kind := (seed >> 16) % 12
		res << match kind {
			0 { f32(0.0) }
			1 { f32_from_sort_bits(0x80000000) }
			2 { f32_from_sort_bits(0x7fc00000 | u32(i + 1)) }
			3 { f32_from_sort_bits(0xffc00000 | u32(i + 1)) }
			4 { f32_from_sort_bits(0x7f800000) }
			5 { f32_from_sort_bits(0xff800000) }
			else { f32(int((seed >> 8) % 41) - 20) * 0.25 }
		}
	}
	return res
}

const float_sort_sizes = [0, 1, 2, 3, 7, 8, 9, 33, 64, 1000, 3000]

fn test_f64_sort_keeps_signed_zeros_in_their_original_order() {
	neg_zero := f64_from_sort_bits(0x8000000000000000)
	assert neg_zero == 0.0
	assert float_sort_bits(neg_zero) != float_sort_bits(0.0)
	source := [1.0, 0.0, -1.0, neg_zero, 2.0, 0.0, -2.0, neg_zero, 3.0, 0.0, neg_zero, -3.0]
	want := float_array_sort_bits([-3.0, -2.0, -1.0, 0.0, neg_zero, 0.0, neg_zero, 0.0, neg_zero,
		1.0, 2.0, 3.0])
	mut sorted := source.clone()
	sorted.sort()
	assert float_array_sort_bits(sorted) == want
	assert float_array_sort_bits(source.sorted()) == want
	mut fixed := [1.0, 0.0, -1.0, neg_zero, 2.0, 0.0, -2.0, neg_zero, 3.0, 0.0, neg_zero, -3.0]!
	fixed.sort()
	assert float_array_sort_bits(fixed[..]) == want
	// All the elements are equal, so sorting must not move any of them.
	for n in float_sort_sizes {
		for step in [2, 3] {
			zeros := []f64{len: n, init: if index % step == 0 { neg_zero } else { 0.0 }}
			mut sorted_zeros := zeros.clone()
			sorted_zeros.sort()
			assert float_array_sort_bits(sorted_zeros) == float_array_sort_bits(zeros), 'n: ${n}, step: ${step}'
		}
	}
}

fn test_f32_sort_keeps_signed_zeros_in_their_original_order() {
	neg_zero := f32_from_sort_bits(0x80000000)
	assert neg_zero == f32(0.0)
	assert float_sort_bits(neg_zero) != float_sort_bits(f32(0.0))
	source := [f32(1.0), 0.0, -1.0, neg_zero, 2.0, 0.0, -2.0, neg_zero, 3.0, 0.0, neg_zero, -3.0]
	want := float_array_sort_bits([f32(-3.0), -2.0, -1.0, 0.0, neg_zero, 0.0, neg_zero, 0.0, neg_zero,
		1.0, 2.0, 3.0])
	mut sorted := source.clone()
	sorted.sort()
	assert float_array_sort_bits(sorted) == want
	assert float_array_sort_bits(source.sorted()) == want
	for n in float_sort_sizes {
		for step in [2, 3] {
			zeros := []f32{len: n, init: if index % step == 0 { neg_zero } else { f32(0.0) }}
			mut sorted_zeros := zeros.clone()
			sorted_zeros.sort()
			assert float_array_sort_bits(sorted_zeros) == float_array_sort_bits(zeros), 'n: ${n}, step: ${step}'
		}
	}
}

fn test_f64_sort_puts_nans_after_the_other_elements() {
	nan1 := f64_from_sort_bits(0x7ff8000000000001)
	nan2 := f64_from_sort_bits(0xfff8000000000002)
	inf := f64_from_sort_bits(0x7ff0000000000000)
	assert nan1 != nan1
	source := [3.0, nan1, 1.0, inf, 2.0, nan2, 0.5, -inf]
	want := float_array_sort_bits([-inf, 0.5, 1.0, 2.0, 3.0, inf, nan1, nan2])
	mut sorted := source.clone()
	sorted.sort()
	assert float_array_sort_bits(sorted) == want
	assert float_array_sort_bits(source.sorted()) == want
	// Two NaNs are not ordered either, so they stay as they were.
	nans := [nan2, nan1]
	assert float_array_sort_bits(nans.sorted()) == float_array_sort_bits(nans)
	assert float_array_sort_bits([nan1, 1.0].sorted()) == float_array_sort_bits([1.0, nan1])
}

fn test_f32_sort_puts_nans_after_the_other_elements() {
	nan1 := f32_from_sort_bits(0x7fc00001)
	nan2 := f32_from_sort_bits(0xffc00002)
	inf := f32_from_sort_bits(0x7f800000)
	assert nan1 != nan1
	source := [f32(3.0), nan1, 1.0, inf, 2.0, nan2, 0.5, -inf]
	want := float_array_sort_bits([-inf, 0.5, 1.0, 2.0, 3.0, inf, nan1, nan2])
	mut sorted := source.clone()
	sorted.sort()
	assert float_array_sort_bits(sorted) == want
	assert float_array_sort_bits(source.sorted()) == want
	nans := [nan2, nan1]
	assert float_array_sort_bits(nans.sorted()) == float_array_sort_bits(nans)
	one := f32(1.0)
	assert float_array_sort_bits([nan1, one].sorted()) == float_array_sort_bits([one, nan1])
}

// Random, already sorted and reversed inputs of each size, against the model.
fn test_f64_sort_order() {
	for n in float_sort_sizes {
		source := f64_sort_input(n)
		want := float_sort_model(source)
		mut sorted := source.clone()
		sorted.sort()
		assert float_array_sort_bits(sorted) == float_array_sort_bits(want), 'n: ${n}'
		assert float_array_sort_bits(source.sorted()) == float_array_sort_bits(want), 'n: ${n}'
		sorted.sort()
		assert float_array_sort_bits(sorted) == float_array_sort_bits(want), 'sorted, n: ${n}'
		reversed := want.reverse()
		assert float_array_sort_bits(reversed.sorted()) == float_array_sort_bits(float_sort_model(reversed)), 'reversed, n: ${n}'
	}
}

fn test_f32_sort_order() {
	for n in float_sort_sizes {
		source := f32_sort_input(n)
		want := float_sort_model(source)
		mut sorted := source.clone()
		sorted.sort()
		assert float_array_sort_bits(sorted) == float_array_sort_bits(want), 'n: ${n}'
		assert float_array_sort_bits(source.sorted()) == float_array_sort_bits(want), 'n: ${n}'
		sorted.sort()
		assert float_array_sort_bits(sorted) == float_array_sort_bits(want), 'sorted, n: ${n}'
		reversed := want.reverse()
		assert float_array_sort_bits(reversed.sorted()) == float_array_sort_bits(float_sort_model(reversed)), 'reversed, n: ${n}'
	}
}

fn test_sort_index_expr() {
	mut f := [[i64(50), 48], [i64(15)], [i64(1)], [i64(79)], [i64(38)], [i64(0)], [i64(27)]]
	// TODO: This currently gives "indexing pointer" error without unsafe
	unsafe {
		f.sort(a[0] < b[0])
	}
	assert f == [[i64(0)], [i64(1)], [i64(15)], [i64(27)], [i64(38)], [i64(50), 48], [i64(79)]]
}

fn test_a_b_paras_sort() {
	mut arr_i := [1, 3, 2]
	arr_i.sort(a < b)
	println(arr_i)
	assert arr_i == one_to_three
	arr_i.sort(b < a)
	println(arr_i)
	assert arr_i == three_to_one

	mut arr_f := [1.1, 3.3, 2.2]
	arr_f.sort(a < b)
	println(arr_f)
	assert arr_f == [1.1, 2.2, 3.3]
	arr_f.sort(b < a)
	println(arr_f)
	assert arr_f == [3.3, 2.2, 1.1]
}

/*
fn test_for_last() {
	numbers := [1, 2, 3, 4]
	mut s := '['
	for num in numbers {
		s += '${num}'
		if !last {
			s += ', '

		}
	}
	s += ']'
	assert s == '[1, 2, 3, 4]'
}
*/
struct Foo {
mut:
	bar []int
}

fn test_in_struct() {
	mut baz := Foo{
		bar: [0, 0, 0]
	}
	baz.bar[0] += 2
	baz.bar[0]++
	assert baz.bar[0] == 3
}

@[direct_array_access]
fn test_direct_modification() {
	mut foo := [2, 0, 5]
	foo[1] = 3
	foo[0] *= 7
	foo[1]--
	foo[2] -= 2
	assert foo[0] == 14
	assert foo[1] == 2
	assert foo[2] == 3
}

fn test_bools() {
	println('test b')
	mut a := [true, false]
	a << true
	println(a)
}

fn test_push_many_self() {
	mut actual_arr := [1, 2, 3, 4]
	actual_arr << actual_arr
	expected_arr := [1, 2, 3, 4, 1, 2, 3, 4]
	assert actual_arr.len == expected_arr.len
	for i in 0 .. actual_arr.len {
		assert actual_arr[i] == expected_arr[i]
	}
}

fn test_for() {
	nums := [1, 2, 3]
	mut sum := 0
	for num in nums {
		sum += num
	}
	assert sum == 6
}

fn test_clear() {
	mut arr := [1, 2, 3]
	assert arr.len == 3
	arr.clear()
	assert arr.len == 0
	arr << 3
	arr << 2
	arr << 1
	arr << 0
	assert arr.len == 4
	assert arr[0] == 3
	assert arr[1] == 2
	assert arr[2] == 1
	assert arr[3] == 0
	arr.clear()
	assert arr.len == 0
}

fn test_trim() {
	mut arr := [1, 2, 3, 4, 5, 6, 7, 8, 9]
	assert arr.len == 9
	arr.trim(9)
	assert arr.len == 9
	assert arr.last() == 9
	arr.trim(7)
	assert arr.len == 7
	assert arr.last() == 7
	arr.trim(2)
	assert arr.len == 2
	assert arr.last() == 2
}

fn test_trim_negative_length() {
	mut bytes := [u8(1), 2]
	defer {
		msg := recover() or { '' }
		assert msg == 'array.trim: negative length'
		assert bytes == [u8(1), 2]
	}
	bytes.trim(-1)
}

@[manualfree]
fn test_drop() {
	mut a := [1, 2]
	a << 3 // pushing assures reallocation; a.cap now should be bigger:
	assert a.cap > 3
	// eprintln('>>> a.cap: ${a.cap} | a.len: ${a.len}')

	a.drop(-1000)
	assert a == [1, 2, 3] // a.drop( negative ) should NOT modify the array
	// eprintln('>>> a.cap: ${a.cap} | a.len: ${a.len}')

	a.drop(2)
	assert a == [3]
	assert a.cap > a.len
	// eprintln('>>> a.cap: ${a.cap} | a.len: ${a.len}')

	a.drop(10)
	assert a == []
	assert a.cap > a.len
	// eprintln('>>> a.cap: ${a.cap} | a.len: ${a.len}')

	a << 123
	a << 456
	a << 789
	// eprintln('>>> a.cap: ${a.cap} | a.len: ${a.len}')
	assert a == [123, 456, 789]

	a.drop(10)
	assert a == []
	// eprintln('>>> a.cap: ${a.cap} | a.len: ${a.len}')

	unsafe { a.free() } // test offset OK
}

fn test_hex() {
	// array hex
	st := [u8(`V`), `L`, `A`, `N`, `G`]
	assert st.hex() == '564c414e47'
	assert st.hex().len == 10
	st1 := [u8(0x41)].repeat(100)
	assert st1.hex() == '41'.repeat(100)
}

fn test_left_shift_precedence() {
	mut arr := []int{}
	arr << 1 + 1
	arr << 1 - 1
	arr << 2 / 1
	arr << 2 * 1
	assert arr[0] == 2
	assert arr[1] == 0
	assert arr[2] == 2
	assert arr[3] == 2
}

fn test_array_with_cap() {
	a4 := []int{len: 1, cap: 10}
	assert a4.len == 1
	assert a4.cap == 10
	a5 := []int{len: 1, cap: 10}
	assert a5.len == 1
	assert a5.cap == 10
}

fn test_multi_array_index() {
	mut a := [][]int{len: 2, init: []int{len: 3, init: 0}}
	a[0][0] = 1
	assert '${a}' == '[[1, 0, 0], [0, 0, 0]]'
	mut b := [[0].repeat(3)].repeat(2)
	b[0][0] = 1
	assert '${b}' == '[[1, 0, 0], [0, 0, 0]]'
}

fn test_multi_array_default_init_preserves_noscan_rows() {
	$if gcboehm_opt ? {
		mut matrix := [][]f64{len: 2, init: []f64{len: 3, init: 0.0}}
		matrix[0][0] = 1.25
		assert matrix[0].flags.has(.noscan_data)
		assert matrix[1].flags.has(.noscan_data)
		assert matrix[0].data != matrix[1].data
		assert matrix[1][0] == 0.0
	}
}

fn test_plus_assign_string() {
	mut a := ['']
	a[0] += 'abc'
	assert a == ['abc']
}

fn mut_arr_with_eq_in_fn(mut a []int) {
	if a == [1, 2, 3, 4] {
		a[0] = 0
	}
	if [0, 2, 3, 4] == a {
		a[1] = 0
	}
	if !(a != [0, 0, 3, 4]) {
		a[2] = 0
	}
	if !([0, 0, 0, 4] != a) {
		a[3] = 0
	}
}

fn test_mut_arr_with_eq_in_fn() {
	mut a := [1, 2, 3, 4]
	mut_arr_with_eq_in_fn(mut a)
	assert a == [0, 0, 0, 0]
}

fn array_in_mut(mut a []int) {
	if 1 in a {
		a[0] = 2
	}
}

fn test_array_in_mut() {
	mut a := [1, 2]
	array_in_mut(mut a)
	assert a == [2, 2]
}

// test array delete in function with mut argument
fn delete_nums(mut arr []int) {
	arr.delete(0)
}

fn test_array_delete_in_mut() {
	mut nums := [1, 2, 3]
	delete_nums(mut nums)
	assert nums == [2, 3]
}

// test array add in function with mut argument
fn add_nums(mut arr []int) {
	arr << 4
}

fn test_array_add_in_mut() {
	mut nums := [1, 2, 3]
	add_nums(mut nums)
	assert nums == [1, 2, 3, 4]
}

fn test_reverse_in_place() {
	mut a := [1, 2, 3, 4]
	a.reverse_in_place()
	assert a == [4, 3, 2, 1]
	mut b := ['a', 'b', 'c']
	b.reverse_in_place()
	assert b == ['c', 'b', 'a']
	mut c := [[1, 2], [3, 4], [5, 6]]
	c.reverse_in_place()
	assert c == [[5, 6], [3, 4], [1, 2]]
}

fn test_array_int_pop_left() {
	mut a := [1, 2, 3, 4, 5]
	b := unsafe { a[..5] } // full slice view
	assert a.len == 5
	first := a[0]
	x := a.pop_left()
	assert first == x
	assert a.len == 4
	assert a.cap == 4
	y := a.pop_left()
	assert y == 2
	a[0] = 100
	// NOTE: update a[0] also update b[2]
	assert b == [1, 2, 100, 4, 5]

	mut one_elem := [1]
	one := one_elem.pop_left()
	assert one_elem.len == 0
	assert one_elem.cap == 0
	assert one == 1
}

fn test_array_string_pop_left() {
	mut a := ['abc', 'def', 'xyz']
	assert a.len == 3
	x := a.first()
	y := a.pop_left()
	assert x == y
	assert a.pop_left() == 'def'
	assert a.pop_left() == 'xyz'
	assert a.len == 0
	assert a.cap == 0
}

fn test_array_int_pop() {
	mut a := [1, 2, 3, 4, 5]
	assert a.len == 5
	x := a.last()
	y := a.pop()
	assert x == y
	assert a.len == 4
	z := a.pop()
	assert a.len == 3
	assert z == 4
	x1 := a.pop()
	x2 := a.pop()
	assert x1 == 3
	assert x2 == 2
	final := a.pop()
	assert final == 1
}

fn test_array_string_pop() {
	mut a := ['abc', 'def', 'xyz']
	assert a.len == 3
	assert a.pop() == 'xyz'
	assert a.pop() == 'def'
	assert a.pop() == 'abc'
	assert a.len == 0
	assert a.cap == 3
}

fn test_array_first() {
	a := [3]
	assert a.first() == 3
	b := [1, 2, 3, 4]
	assert b.first() == 1
	c := ['abc', 'def']
	assert c.first()[0] == `a`
	s := [Chunk{'a'}]
	assert s.first().val == 'a'
}

fn test_array_last() {
	a := [3]
	assert a.last() == 3
	b := [1, 2, 3, 4]
	assert b.last() == 4
	c := ['abc', 'def']
	assert c.last()[0] == `d`
	s := [Chunk{'a'}]
	assert s.last().val == 'a'
}

struct FirstLastCell {
mut:
	n    int
	tags []string
}

fn first_last_cells() []FirstLastCell {
	return [FirstLastCell{
		n: 1
	}, FirstLastCell{
		n: 2
	}]
}

fn first_last_bump(mut cell FirstLastCell) {
	cell.n += 100
}

// A store through `first()`/`last()` writes the element of the array, not a copy.
fn test_array_first_last_as_assignment_target() {
	mut cells := first_last_cells()
	cells.first().n = 10
	cells.last().n += 20
	cells.last().tags << 'last'
	cells.first().tags << if cells.len == 2 { 'first' } else { 'none' }
	first_last_bump(mut cells.last())
	assert cells.map(it.n) == [10, 122]
	assert cells.map(it.tags) == [['first'], ['last']]
	mut rows := [[1], [2, 3]]
	rows.first() << 0
	rows.last() << [4, 5]
	rows.last()[0] = 20
	assert rows == [[1, 0], [20, 3, 4, 5]]
	mut grid := [[FirstLastCell{}], [FirstLastCell{}, FirstLastCell{}]]
	grid.last().last().n = 7
	grid.first().first().n += 3
	assert grid.map(it.map(it.n)) == [[3], [0, 7]]
	assert first_last_cells().first().n == 1
	assert first_last_cells().last().n == 2
}

@[direct_array_access]
fn test_array_first_last_with_direct_array_access() {
	mut cells := first_last_cells()
	cells.first().n = 10
	cells.last().n += 20
	unsafe {
		cells.last().n += 1
	}
	assert cells.first().n == 10
	assert cells.last().n == 23
	assert [4, 5, 6].first() == 4
	assert [4, 5, 6].last() == 6
}

@[direct_array_access]
fn test_direct_array_access() {
	mut a := [11, 22, 33, 44]
	assert a[0] == 11
	assert a[2] == 33
	x := a[0]
	a[0] = 21
	a[1] += 2
	a[2] = x + 3
	a[3] -= a[1]
	assert a == [21, 24, 14, 20]
	// `**` and the shifts have no C compound operator that works on an element
	// lvalue, so these have to reach the same value lowering the bounds-checked
	// store uses, with the element read through the data pointer.
	mut b := [u32(2), 3, 4, 9]
	b[0] **= 3
	b[1] <<= 4
	b[2] >>= 1
	b[3] >>>= 2
	assert b == [u32(8), 48, 2, 2]
	shift := u32(2)
	b[0] <<= shift
	assert b == [u32(32), 48, 2, 2]
}

@[direct_array_access]
fn test_direct_array_access_via_ptr() {
	mut b := [11, 22, 33, 44]
	unsafe {
		mut a := &b
		assert a[0] == 11
		assert a[2] == 33
		x := a[0]
		a[0] = 21
		a[1] += 2
		a[2] = x + 3
		a[3] -= a[1]
		assert a == [21, 24, 14, 20]
	}
}

fn test_push_arr_string_free() {
	mut lines := ['hi']
	s := 'a' + 'b'
	lines << s
	// make sure the data in the array is valid after freeing the string
	unsafe { s.free() }

	println(lines)
	assert lines.len == 2
	assert lines[0] == 'hi'
	assert lines[1] == 'ab'
}

const grid_size_1 = 2
const grid_size_2 = 3
const grid_size_3 = 4
const cell_value = 123

fn test_multidimensional_array_initialization_with_consts() {
	// TODO: module-level constants resolve to 0 in ARM64 backend
	// mut data := [][][]int{len: grid_size_1, init: [][]int{len: grid_size_2, init: []int{len: grid_size_3, init: cell_value}}}
	// assert data.len == grid_size_1
}

fn test_byteptr_vbytes() {
	unsafe {
		bp := malloc(5)
		bp[0] = 1
		bp[1] = 2
		bp[2] = 3
		bp[3] = 4
		bp[4] = 255
		bytes := bp.vbytes(5)
		println(bytes)
		assert bytes.len == 5
		assert bytes[0] == 1
		assert bytes[1] == 2
		assert bytes[2] == 3
		assert bytes[3] == 4
		assert bytes[4] == 255
	}
}

fn test_voidptr_vbytes() {
	unsafe {
		bp := malloc(3)
		bp[0] = 4
		bp[1] = 5
		bp[2] = 6
		bytes := voidptr(bp).vbytes(3)
		assert bytes.len == 3
		assert bytes[0] == 4
		assert bytes[1] == 5
		assert bytes[2] == 6
		println(bytes)
	}
}

fn test_multi_array_prepend() {
	// TODO: nested array prepend type disambiguation in ARM64 backend
	// mut a := [][]int{}
	// a.prepend([1, 2, 3])
	// assert a == [[1, 2, 3]]
}

fn test_multi_array_insert() {
	// TODO: nested array insert type disambiguation in ARM64 backend
	// mut a := [][]int{}
	// a.insert(0, [1, 2, 3])
	// assert a == [[1, 2, 3]]
	mut b := [][]int{}
	b.insert(0, [[1, 2, 3]])
	assert b == [[1, 2, 3]]
}

fn test_multi_array_in() {
	a := [[1]]
	println([1] in a)
	assert [1] in a
}

fn test_any_type_array_contains() {
	a := [true, false]
	assert a.contains(true)
	assert true in a
	assert a.contains(false)
	assert false in a
	b := [i64(2), 3, 4]
	assert b.contains(i64(3))
	assert 5 !in b
	c := [[1], [2]]
	assert c.contains([1])
	assert [2] in c
	assert [3] !in c
}

struct Person {
	name string
	nums []int
	kv   map[string]string
}

fn test_struct_array_of_multi_type_in() {
	// TODO: struct equality with nested arrays/maps not working in ARM64 backend
	// ivan := Person{name: 'ivan', nums: [1, 2, 3], kv: {'aaa': '111'}}
	// people := [Person{name: 'ivan', nums: [1, 2, 3], kv: {'aaa': '111'}}]
	// assert ivan in people
}

fn test_struct_array_of_multi_type_index() {
	// TODO: struct equality with nested arrays/maps not working in ARM64 backend
}

// disabled_struct_array_of_multi_type_index: requires struct eq with nested arrays/maps

struct Coord {
	x int
	y int
	z int
}

fn test_array_struct_contains() {
	mut coords := []Coord{}
	coord_1 := Coord{
		x: 1
		y: 2
		z: -1
	}
	coords << coord_1
	exists := coord_1 in coords
	not_exists := coord_1 !in coords
	println('`exists`: ${exists} and `not exists`: ${not_exists}')
	assert exists == true
	assert not_exists == false
}

fn test_array_struct_ref_contains() {
	mut coords := []&Coord{}
	coord_1 := &Coord{
		x: 1
		y: 2
		z: -1
	}
	coords << coord_1
	exists := coord_1 in coords
	println(exists)
	assert exists == true
}

fn test_array_struct_ref_index() {
	mut coords := []&Coord{}
	coord_1 := &Coord{
		x: 1
		y: 2
		z: -1
	}
	coords << coord_1
	println(coords.index(coord_1))
	assert coords.index(coord_1) == 0
}

fn test_array_of_array_append() {
	mut x := [][]int{len: 4}
	println(x) // OK
	x[2] << 123 // RTE
	println(x)
	assert '${x}' == '[[], [], [123], []]'
}

fn test_array_of_map_insert() {
	// TODO: Map_string_int_str not generated for ARM64 backend
	// mut x := []map[string]int{len: 4}
	// println(x)
	// x[2]['123'] = 123
	// assert '${x}' == "[{}, {}, {'123': 123}, {}]"
}

fn test_multi_fixed_array_init() {
	// TODO: multi-dimensional fixed array init crashes in ARM64 backend
	// a := [3][3]int{}
	// assert '${a}' == '[[0, 0, 0], [0, 0, 0], [0, 0, 0]]'
}

struct Numbers {
	odds  []int
	evens []int
}

fn test_array_of_multi_filter() {
	arr := [1, 2, 3, 4, 5]
	nums := Numbers{
		odds:  arr.filter(it % 2 == 1)
		evens: arr.filter(it % 2 == 0)
	}
	println(nums)
	assert nums.odds == [1, 3, 5]
	assert nums.evens == [2, 4]
}

fn test_array_of_multi_map() {
	arr := [1, 3, 5]
	nums := Numbers{
		odds:  arr.map(it + 2)
		evens: arr.map(it * 2)
	}
	println(nums)
	assert nums.odds == [3, 5, 7]
	assert nums.evens == [2, 6, 10]
}

fn test_multi_fixed_array_with_default_init() {
	// TODO: multi-dimensional fixed array init in ARM64 backend
	// a := [3][3]int{init: [3]int{init: 10}}
	// assert a == [[10, 10, 10]!, [10, 10, 10]!, [10, 10, 10]!]!
}

struct Abc {
mut:
	x i64
	y i64
	z i64
}

fn test_clone_of_same_elem_size_array() {
	mut arr := []Abc{}
	arr << Abc{1, 2, 3}
	arr << Abc{2, 3, 4}
	arr2 := arr.clone()
	println(arr2)
	assert arr2 == [Abc{1, 2, 3}, Abc{2, 3, 4}]
}

pub fn example[T](mut arr []T) []T {
	return arr.clone()
}

fn test_generic_mutable_arrays() {
	// TODO: generic functions not working in ARM64 backend
	// mut arr := [1, 2, 3]
	// assert example(mut arr) == [1, 2, 3]
}

struct Ok {}

fn test_inline_array_element_access() {
	println([Ok{}][0])
	a1 := [Ok{}][0]
	assert a1 == Ok{}

	println([1][0])
	a2 := [1][0]
	assert a2 == 1
}

//

fn f(x int, y int) []int {
	return [x, y]
}

fn test_2d_array_init_with_it() {
	// TODO: 2D array init with index expression in ARM64 backend
	// a := [][]int{len: 6, init: f(index, 2 * index)}
	// assert a == [[0, 0], [1, 2], [2, 4], [3, 6], [4, 8], [5, 10]]
}

fn test_using_array_name_variable() {
	array := []int{len: 4, init: index}
	println(array)
	assert array == [0, 1, 2, 3]
}

struct Data {
mut:
	sub_map map[int]int
}

fn test_array_of_struct_with_map_field() {
	n := 3
	mut arr := []Data{len: n}
	for i, mut a in arr {
		arr[i].sub_map[i] = 1
		a.sub_map[i] += 1
	}
	println(arr)
	// Note: test_array_of_struct_with_map_field fails sporadically on windows with the default `-gc boehm_full_opt`,
	// but it *does not* with any other `-gc` setting. The compiler does not matter; tested with tcc, gcc, clang .
	// The failure is from: `assert arr[0].sub_map == { 0: 2 }`, and it seems to also depend on the previous dump() calls
	// in this test file. If all of them are commented, it succeeds.
	// Tested with: rm vlib/builtin/array_test ; xtime v -keepc vlib/builtin/array_test.v ; for((i=0;i<100;i++)); do echo ">>>>>>>>>>>>>>>>>>>>>>>> $i"; ./vlib/builtin/array_test || break ; echo "done with $i"; done
	// executed in a git bash shell. It usually fails after the first 3-5 iterations.
	assert arr[0].sub_map == {
		0: 2
	}
	assert arr[1].sub_map == {
		1: 2
	}
	assert arr[2].sub_map == {
		2: 2
	}
}

fn test_reset() {
	mut a := []int{len: 5, init: index * 10}
	assert a == [0, 10, 20, 30, 40]
	unsafe { a.reset() }
	assert a == [0, 0, 0, 0, 0]

	mut b := []f64{len: 5, init: f64(index) / 10.0}
	assert b == [0.0, 0.1, 0.2, 0.3, 0.4]
	unsafe { b.reset() }
	assert b == [0.0, 0.0, 0.0, 0.0, 0.0]

	// TODO: string array init with index.str() in ARM64 backend
	// mut s := []string{len: 5, init: index.str()}
	// assert s == ['0', '1', '2', '3', '4']
}

fn test_index_of_ints() {
	ia := [1, 2, 3]
	ii := ia.index(2)
	dump(ii)
	assert ii == 1
}

fn test_index_of_strings() {
	sa := ['a', 'b', 'c']
	si := sa.index('b')
	dump(si)
	assert si == 1
}

fn test_index_of_voidptrs() {
	pa := [voidptr(123), voidptr(45), voidptr(99)]
	pi := pa.index(voidptr(45))
	dump(pi)
	assert pi == 1
}

fn a() {}

fn b() {}

fn c() {}

fn test_index_of_fns() {
	fa := [a, b, c]
	fi := fa.index(b)
	dump(fi)
	assert fi == 1
}

fn test_sorted_immutable_original_should_not_change() {
	a := ['hi', '1', '5', '3']
	b := a.sorted()
	assert a == ['hi', '1', '5', '3']
	assert b == ['1', '3', '5', 'hi']
}

fn test_sorted_mutable_original_should_not_change() {
	mut a := ['hi', '1', '5', '3']
	b := a.sorted()
	assert a == ['hi', '1', '5', '3']
	assert b == ['1', '3', '5', 'hi']
}

fn test_sorted_reversed() {
	aa := ['hi', '1', '5', '3']
	bb := aa.sorted(a > b)
	assert aa == ['hi', '1', '5', '3']
	assert bb == ['hi', '5', '3', '1']
}

fn test_sorted_by_len() {
	a := ['hi', 'abc', 'a', 'zzzzz']
	c := a.sorted(a.len < b.len)
	assert c == ['a', 'hi', 'abc', 'zzzzz']
}

fn test_sorted_can_be_called_on_an_array_literals() {
	b := [5, 1, 9].sorted()
	assert b == [1, 5, 9]
	assert [5.0, 1.2, 9.4].sorted() == [1.2, 5.0, 9.4]
	assert ['a', '00', 'z', 'dd', 'xyz'].sorted(a > b) == ['z', 'xyz', 'dd', 'a', '00']
	assert ['a', '00', 'zzzzz', 'dddd', 'xyz'].sorted(a.len > b.len) == ['zzzzz', 'dddd', 'xyz',
		'00', 'a']
	assert ['a', '00', 'zzzzz', 'dddd', 'xyz'].sorted(a.len < b.len) == ['a', '00', 'xyz', 'dddd',
		'zzzzz']
}

fn iarr() []int {
	return [5, 1, 9, 1, 2]
}

fn test_sorted_can_be_called_on_the_result_of_a_fn() {
	assert iarr().sorted() == [1, 1, 2, 5, 9]
	assert iarr().sorted(a > b) == [9, 5, 2, 1, 1]
}

fn test_sorting_2d_arrays() {
	assert [[1, 2], [3, 4, 5], [2]].sorted(a.len > b.len) == [
		[3, 4, 5],
		[1, 2],
		[2],
	]
	assert [[1, 2], [3, 4, 5], [2]].sorted(a.len < b.len) == [
		[2],
		[1, 2],
		[3, 4, 5],
	]
	// TODO: sorted with element indexing in ARM64 backend
	// assert unsafe { [[1, 2], [3, 4, 5], [2]].sorted(a[0] > b[0]) } == [
	// 	[3, 4, 5],
	// 	[2],
	// 	[1, 2],
	// ]
	// assert [[1, 2], [3, 4, 5], [2]].sorted( a.reduce(sum) > b.reduce(sum) ) == ... // TODO
}

fn test_sorting_3d_arrays() {
	assert [[][]int{}, [[2, 22], [2]], [[3, 33], [3333], [33, 34, 35]], [[444]]].sorted(a.len > b.len) == [
		[[3, 33], [3333], [33, 34, 35]],
		[[2, 22], [2]],
		[[444]],
		[][]int{},
	]
}

fn test_sorted_with_compare() {
	aa := ['hi', '1', '5', '3']
	bb := aa.sorted_with_compare(fn (a &string, b &string) int {
		if a < b {
			return -1
		}
		if a > b {
			return 1
		}
		return 0
	})
	assert aa == ['hi', '1', '5', '3'], 'aa should stay unmodified'
	assert bb == ['1', '3', '5', 'hi'], 'bb should be sorted, according to the custom comparison callback fn'
}

fn cmp_2d_int_arrays_by_first_item(a &[]int, b &[]int) int {
	if a[0] < b[0] {
		return -1
	}
	if a[0] > b[0] {
		return 1
	}
	return 0
}

struct SortPageObject {
	key []u8
}

fn compare_page_object_keys_asc(a &SortPageObject, b &SortPageObject) int {
	return int(a.key[0]) - int(b.key[0])
}

fn compare_page_object_keys_desc(a &SortPageObject, b &SortPageObject) int {
	return int(b.key[0]) - int(a.key[0])
}

fn test_sorted_with_compare_2d_array() {
	aa := [[2], [1]]
	bb := aa.sorted_with_compare(cmp_2d_int_arrays_by_first_item)
	assert aa == [[2], [1]]
	assert bb == [[1], [2]]
	mut cc := aa.clone()
	cc.sort_with_compare(cmp_2d_int_arrays_by_first_item)
	assert cc == [[1], [2]]
}

fn test_sort_with_compare_small_unsigned_difference() {
	a := SortPageObject{
		key: 'A'.bytes()
	}
	b := SortPageObject{
		key: 'B'.bytes()
	}
	c := SortPageObject{
		key: 'C'.bytes()
	}

	mut objects1 := [b, a]
	objects1.sort_with_compare(compare_page_object_keys_asc)
	assert objects1.map(it.key.bytestr()) == ['A', 'B']

	mut objects2 := [a, b]
	objects2.sort_with_compare(compare_page_object_keys_asc)
	assert objects2.map(it.key.bytestr()) == ['A', 'B']

	mut objects3 := [a, b, c]
	objects3.sort_with_compare(compare_page_object_keys_asc)
	assert objects3.map(it.key.bytestr()) == ['A', 'B', 'C']

	mut objects4 := [a, b, c]
	objects4.sort_with_compare(compare_page_object_keys_desc)
	assert objects4.map(it.key.bytestr()) == ['C', 'B', 'A']
}

fn test_try_push_within_capacity() {
	mut a := []int{cap: 2}
	v1 := 10
	v2 := 20
	v3 := 30
	assert a.try_push(v1)
	assert a.try_push(v2)
	assert a == [10, 20]
	// At capacity: refused, and nothing changed.
	assert !a.try_push(v3)
	assert a == [10, 20]
	assert a.len == 2
	assert a.cap == 2
	// After growth the same push succeeds.
	a << v3
	assert a.try_push(v3)
	assert a == [10, 20, 30, 30]
}

fn test_try_push_refuses_slice_with_spare_capacity() {
	mut parent := []int{cap: 2}
	parent << 1
	parent << 2
	mut view := unsafe { parent[..] }
	unsafe { view.len = 1 }
	assert view.flags.has(.is_slice)
	assert view.cap > view.len
	// Pushing would write into the parent's buffer, so it is refused.
	assert !view.try_push(9)
	assert view.len == 1
	assert parent == [1, 2]
}

fn test_try_insert_within_capacity() {
	mut a := []int{cap: 3}
	a << 1
	a << 3
	v := 2
	v4 := 4
	assert a.try_insert(1, v)
	assert a == [1, 2, 3]
	// At capacity: refused, and nothing changed.
	assert !a.try_insert(0, v4)
	assert a == [1, 2, 3]
	// Out of range: refused, and nothing changed.
	assert !a.try_insert(9, v4)
	assert a == [1, 2, 3]
	// After growth it succeeds again.
	a << 5
	assert a.try_insert(0, v4)
	assert a == [4, 1, 2, 3, 5]
}

const delete_many_negative_size_source = '
fn main() {
	mut a := [1, 2, 3, 4]
	a.delete_many(0, -1)
	println("not reached")
}
'

// A negative size must be rejected by the bounds guard before any length or
// memset arithmetic is performed; otherwise new_len grows past the allocation
// and u64(size) turns into a huge memset length.
fn test_delete_many_negative_size_panics() ! {
	dir := os.join_path(os.vtmp_dir(), 'v_delete_many_negative_size_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	src := os.join_path(dir, 'main.v')
	os.write_file(src, delete_many_negative_size_source)!
	mut bin := os.join_path(dir, 'main')
	$if windows {
		bin += '.exe'
	}
	compiled := os.exec([@VEXE, '-o', bin, src])
	assert compiled.exit_code == 0, compiled.output
	res := os.exec([bin])
	assert res.exit_code == 1, res.output
	assert res.output.contains('array.delete_many: negative size:-1'), res.output
	assert !res.output.contains('not reached'), res.output
}
