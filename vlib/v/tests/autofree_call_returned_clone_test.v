// vtest vflags: -autofree -gc none
@[has_globals]
module main

__global cloned_value_frees int

struct ClonedValue {
	id int
}

fn (value &ClonedValue) free() {
	unsafe { cloned_value_frees += value.id }
}

fn (value ClonedValue) clone() ClonedValue {
	return ClonedValue{value.id}
}

fn copy_tracked_values(values []ClonedValue) []ClonedValue {
	return values.clone()
}

fn use_cloned_values() {
	values := [ClonedValue{1}]
	copy := copy_tracked_values(values)
	generic_copy := copied_values(values)
	assert values.len == 1
	assert copy[0].id == 1
	assert generic_copy[0].id == 1
}

fn test_autofree_drops_arrays_returned_by_clone_wrappers() {
	unsafe { cloned_value_frees = 0 }
	use_cloned_values()
	assert unsafe { cloned_value_frees } == 3
}

fn copied_ints(values []int) []int {
	return values.clone()
}

fn copied_values[T](values []T) []T {
	return values.clone()
}

fn copied_text(value string) string {
	return value.clone()
}

fn test_autofree_calls_return_independent_clones() {
	values := [1, 2, 3]
	mut copied := copied_ints(values)
	copied[0] = 9
	assert values[0] == 1
	assert copied[0] == 9
	mut generic := copied_values(values)
	generic[1] = 8
	assert values[1] == 2
	assert generic[1] == 8
	text := 'hello'.repeat(2)
	copy := copied_text(text)
	assert copy == 'hellohello'
	assert text == copy
}
