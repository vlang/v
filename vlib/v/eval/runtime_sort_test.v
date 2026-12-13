module eval

fn test_eval_array_sort_defaults_dsl_lambdas_and_copies() ! {
	mut e := create()
	e.run_text('
fn main() {
	mut values := [5, 1, 4, 2, 3]
	pointer := unsafe { &values[0] }
	values.sort()
	assert values == [1, 2, 3, 4, 5]
	assert pointer == unsafe { &values[0] }
	assert unsafe { *pointer } == 1
	values.sort(b < a)
	assert values == [5, 4, 3, 2, 1]
	assert values.sorted() == [1, 2, 3, 4, 5]
	assert values == [5, 4, 3, 2, 1]
	values.sort(|x, y| x < y)
	assert values == [1, 2, 3, 4, 5]
	assert values.sorted(|x, y| x > y) == [5, 4, 3, 2, 1]
	mut names := ["z", "a", "b"]
	names.sort()
	assert names == ["a", "b", "z"]
	mut empty := []int{}
	empty.sort()
	assert empty.len == 0
	mut singleton := [7]
	singleton.sort()
	assert singleton == [7]
}
')!
}

fn test_eval_array_sort_keeps_equal_struct_elements_stable() ! {
	mut e := create()
	e.run_text('
struct Item { key int; position int }
fn compare(a &Item, b &Item) int { return a.key - b.key }
fn main() {
	mut values := [Item{2, 0}, Item{1, 1}, Item{2, 2}, Item{1, 3}]
	values.sort(a.key < b.key)
	assert values.map(it.position) == [1, 3, 0, 2]
	values.sort_with_compare(compare)
	assert values.map(it.position) == [1, 3, 0, 2]
	assert values.sorted_with_compare(fn (a &Item, b &Item) int {
		return b.key - a.key
	}).map(it.position) == [0, 2, 1, 3]
	assert values.map(it.position) == [1, 3, 0, 2]
}
')!
}

fn test_eval_array_sort_comparators_capture_and_compare_native_storage() ! {
	mut e := create()
	e.run_text('
fn compare(a &u32, b &u32) int {
	return if *a < *b { -1 } else if *a > *b { 1 } else { 0 }
}
fn main() {
	weights := [5, 1, 3]
	mut order := [0, 1, 2]
	order.sort_with_compare(fn [weights] (a &int, b &int) int {
		return weights[*a] - weights[*b]
	})
	assert order == [1, 2, 0]
	order.sort_with_compare(|a, b| *a - *b)
	assert order == [0, 1, 2]
	unsafe {
		mut native := []u32(array{data: malloc(3 * int(sizeof(u32))), len: 3, cap: 3, element_size: int(sizeof(u32))})
		native[0] = 8
		native[1] = 2
		native[2] = 5
		pointer := &native[0]
		native.sort_with_compare(compare)
		assert native == [u32(2), 5, 8]
		assert pointer == &native[0]
		assert *pointer == 2
	}
}
')!
}

fn test_eval_array_sort_receiver_and_slice_bounds_evaluate_once() ! {
	mut e := create()
	e.run_text('
fn boundary(mut calls []int, value int) int { calls[0]++; return value }
fn main() {
	mut calls := [0]
	mut values := [9, 3, 1, 2, 8]
	unsafe { values[boundary(mut calls, 1)..boundary(mut calls, 4)].sort() }
	assert calls[0] == 2
	assert values == [9, 1, 2, 3, 8]
}
')!
}
