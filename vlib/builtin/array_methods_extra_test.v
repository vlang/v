// Tests for array methods that the existing array tests do not exercise.
module builtin

fn test_array_reverse() {
	a := [1, 2, 3, 4]
	b := a.reverse()
	assert b == [4, 3, 2, 1]
	assert a == [1, 2, 3, 4]
	assert []int{}.reverse() == []int{}
	assert [7].reverse() == [7]
}

fn test_array_sort_with_compare() {
	mut a := [3, 1, 2]
	a.sort_with_compare(fn (x &int, y &int) int {
		if *x < *y {
			return -1
		}
		if *x > *y {
			return 1
		}
		return 0
	})
	assert a == [1, 2, 3]
}

fn test_array_sorted_with_compare() {
	a := [3, 1, 2]
	b := a.sorted_with_compare(fn (x &int, y &int) int {
		return *x - *y
	})
	assert b == [1, 2, 3]
	assert a == [3, 1, 2]
}

fn test_array_prepend_many() {
	mut a := [3, 4]
	src := [1, 2]
	unsafe { a.prepend_many(src.data, src.len) }
	assert a == [1, 2, 3, 4]
	mut empty := []int{}
	one := [5]
	unsafe { empty.prepend_many(one.data, one.len) }
	assert empty == [5]
}

fn array_element_or_minus_one(a []int, i int) int {
	return a[i] or { -1 }
}

fn test_array_index_with_or() {
	a := [10, 20]
	assert array_element_or_minus_one(a, 0) == 10
	assert array_element_or_minus_one(a, 5) == -1
}

fn test_array_grow_cap_and_len() {
	mut a := [1, 2]
	old_cap := a.cap
	a.grow_cap(10)
	assert a.cap >= old_cap + 10
	assert a.len == 2
	assert a == [1, 2]
	mut b := [1, 2]
	unsafe { b.grow_len(3) }
	assert b.len == 5
}
