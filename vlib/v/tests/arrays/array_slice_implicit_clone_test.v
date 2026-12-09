struct ImplicitSliceMutableField {
mut:
	items []int
}

struct ImplicitSliceImmutableField {
	items []int
}

fn test_mutable_slice_of_immutable_array_is_cloned() {
	values := [1, 2, 3, 4]
	mut slice := values[1..]
	slice.sort(a > b)
	assert slice == [4, 3, 2]
	assert values == [1, 2, 3, 4]
}

fn test_immutable_slice_of_mutable_array_is_cloned() {
	mut values := [0, 1, 2, 3]
	slice := values[1..3]
	values[1] = 9
	assert slice == [1, 2]
	assert values == [0, 9, 2, 3]
}

fn test_mutable_slice_of_mutable_array_is_cloned() {
	mut values := [0, 1, 2, 3, 4, 5]
	mut slice := values[2..4]
	slice[0] = 7
	values[3] = 9
	assert slice == [7, 3]
	assert values == [0, 1, 2, 9, 4, 5]
}

fn test_slice_in_mutable_struct_field_is_cloned() {
	values := [0, 1, 2, 3]
	mut holder := ImplicitSliceMutableField{
		items: values[1..3]
	}
	holder.items[0] = 9
	assert holder.items == [9, 2]
	assert values == [0, 1, 2, 3]
}

fn test_mutable_array_slice_in_immutable_struct_field_is_cloned() {
	mut values := [0, 1, 2, 3]
	holder := ImplicitSliceImmutableField{
		items: values[1..3]
	}
	values[1] = 9
	assert holder.items == [1, 2]
}

fn test_mutable_array_slice_in_mutable_struct_field_is_cloned() {
	mut values := [0, 1, 2, 3]
	mut holder := ImplicitSliceMutableField{
		items: values[1..3]
	}
	holder.items[0] = 9
	values[2] = 8
	assert holder.items == [9, 2]
	assert values == [0, 1, 8, 3]
}

fn test_nested_array_slice_is_deeply_cloned() {
	values := [[1, 2], [3, 4], [5, 6]]
	mut slice := values[1..]
	slice[0][0] = 9
	slice[1] << 7
	assert slice == [[9, 4], [5, 6, 7]]
	assert values == [[1, 2], [3, 4], [5, 6]]

	mut mutable_values := [[1, 2], [3, 4]]
	immutable_slice := mutable_values[..]
	mutable_values[0][0] = 8
	assert immutable_slice == [[1, 2], [3, 4]]
}

fn implicit_generic_slice[T](mut values []T) []T {
	slice := values[1..]
	return slice
}

fn test_generic_nested_array_slice_is_deeply_cloned() {
	mut values := [[1, 2], [3, 4], [5, 6]]
	mut slice := implicit_generic_slice(mut values)
	slice[0][0] = 9
	values[2][0] = 8
	assert slice == [[9, 4], [5, 6]]
	assert values == [[1, 2], [3, 4], [8, 6]]
}

fn implicit_generic_mutable_slice[T](values T) T {
	mut slice := values[..]
	return slice
}

fn test_generic_slice_clones_only_array_specializations() {
	values := [1, 2, 3]
	mut slice := implicit_generic_mutable_slice(values)
	slice[0] = 9
	assert values == [1, 2, 3]
	assert slice == [9, 2, 3]
	assert implicit_generic_mutable_slice('abc') == 'abc'
}

fn test_unsafe_slice_expression_keeps_shared_storage() {
	mut values := [0, 1, 2, 3]
	// Explicit unsafe opts into sharing mutable element storage.
	mut slice := unsafe { values[1..3] }
	slice[0] = 9
	values[2] = 8
	assert slice == [9, 8]
	assert values == [0, 9, 8, 3]

	mut holder := ImplicitSliceMutableField{
		items: unsafe { values[1..3] }
	}
	holder.items[0] = 7
	assert values == [0, 7, 8, 3]
}

fn test_slice_declaration_in_unsafe_block_keeps_shared_storage() {
	mut values := [0, 1, 2, 3]
	// A surrounding unsafe block also opts out of the implicit clone.
	unsafe {
		mut slice := values[1..3]
		slice[0] = 9
		mut holder := ImplicitSliceMutableField{
			items: values[1..3]
		}
		holder.items[1] = 8
	}
	assert values == [0, 9, 8, 3]
}

fn test_immutable_array_slices_keep_shared_storage() {
	values := [0, 1, 2, 3]
	slice := values[..2]
	holder := ImplicitSliceImmutableField{
		items: values[..2]
	}
	assert slice == [0, 1]
	assert slice.data == values.data
	assert holder.items.data == values.data
}

fn test_string_slice_keeps_string_behavior() {
	text := 'abcd'
	mut prefix := text[..2]
	assert prefix == 'ab'
	prefix = 'xy'
	assert prefix == 'xy'
	assert text == 'abcd'
}

fn test_explicit_slice_clone_stays_independent() {
	mut values := [0, 1, 2, 3]
	mut slice := values[1..3].clone()
	slice[0] = 9
	values[2] = 8
	assert slice == [9, 2]
	assert values == [0, 1, 8, 3]
}

struct ImplicitSliceBoundCounter {
mut:
	calls int
}

fn implicit_slice_bound(mut counter ImplicitSliceBoundCounter, bound int) int {
	counter.calls++
	return bound
}

fn test_implicit_slice_clone_evaluates_bounds_once() {
	values := [0, 1, 2, 3]
	mut start := ImplicitSliceBoundCounter{}
	mut end := ImplicitSliceBoundCounter{}
	mut slice := values[implicit_slice_bound(mut start, 1)..implicit_slice_bound(mut end, 3)]
	assert start.calls == 1
	assert end.calls == 1
	slice[0] = 9
	assert slice == [9, 2]
	assert values == [0, 1, 2, 3]
}

struct ImplicitSliceOrderedFields {
	before int
mut:
	items []int
	after int
}

fn implicit_slice_order_value(mut calls []int, value int) int {
	calls << value
	return value
}

fn test_implicit_slice_clone_preserves_struct_field_evaluation_order() {
	values := [0, 1, 2, 3]
	mut calls := []int{}
	mut holder := ImplicitSliceOrderedFields{
		before: implicit_slice_order_value(mut calls, 0)
		items:  values[implicit_slice_order_value(mut calls, 1)..3]
		after:  implicit_slice_order_value(mut calls, 4)
	}
	assert calls == [0, 1, 4]
	assert holder.before == 0
	assert holder.after == 4
	assert holder.items == [1, 2]
	holder.items[0] = 9
	assert values == [0, 1, 2, 3]
}
