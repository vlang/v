@[has_globals]
module main

import defaults

__global (
	global_source_calls int
	global_original     = [6, 4, 5]
	global_sorted       = global_source().sorted()
)

fn global_source() []int {
	global_source_calls++
	return global_original
}

// The imported default must resolve its source function in its own module.
fn source() []int {
	return [99]
}

struct NestedValues {
	child defaults.Values
}

fn test_global_sorted_initializer() {
	assert global_sorted == [4, 5, 6]
	assert global_original == [6, 4, 5]
	assert global_source_calls == 1
}

fn test_imported_sorted_defaults() {
	defaults.reset_calls()
	mut values := defaults.Values{}
	assert values.ascending == [1, 2, 3]
	assert values.descending == [3, 2, 1]
	assert defaults.calls() == 2
	values.ascending[0] = 99
	assert values.descending == [3, 2, 1]
	assert defaults.original() == [3, 1, 2]
}

fn test_nested_sorted_defaults() {
	defaults.reset_calls()
	values := NestedValues{}
	assert values.child.ascending == [1, 2, 3]
	assert values.child.descending == [3, 2, 1]
	assert defaults.calls() == 2
	assert defaults.original() == [3, 1, 2]
}

fn test_explicit_nested_sorted_default() {
	defaults.reset_calls()
	values := defaults.Wrapper{}
	assert values.child.ascending == [1, 2, 3]
	assert values.child.descending == [3, 2, 1]
	assert defaults.calls() == 2
	assert defaults.original() == [3, 1, 2]
}

fn test_supplied_fields_skip_sorted_defaults() {
	defaults.reset_calls()
	values := defaults.Values{
		ascending:  [7]
		descending: [8]
	}
	wrapped := defaults.Wrapper{ child: values }
	assert wrapped.child.ascending == [7]
	assert wrapped.child.descending == [8]
	assert defaults.calls() == 0
}

fn test_map_missing_key_sorted_defaults() {
	defaults.reset_calls()
	values := map[string]defaults.Values{}
	missing := values['missing']
	assert missing.ascending == [1, 2, 3]
	assert missing.descending == [3, 2, 1]
	assert defaults.calls() == 2
	assert defaults.original() == [3, 1, 2]
}

fn test_array_elements_have_independent_sorted_defaults() {
	defaults.reset_calls()
	mut values := []defaults.Values{len: 2}
	assert defaults.calls() == 4
	assert values[0].ascending == [1, 2, 3]
	assert values[1].descending == [3, 2, 1]
	values[0].ascending[0] = 99
	assert values[1].ascending == [1, 2, 3]
	assert defaults.original() == [3, 1, 2]
}
