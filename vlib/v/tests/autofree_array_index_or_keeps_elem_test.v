// vtest vflags: -autofree -gc none
// https://github.com/vlang/v/issues/35533: an array element read with an `or`
// block stays in the array, so the bound local must be an independent copy.

struct State {
	names []string
}

fn count(list []State) int {
	state := list[0] or { State{} }
	return state.names.len
}

fn test_array_element_or_read_keeps_element() {
	list := [State{['x3']}]
	assert count(list) == 1
	assert count(list) == 1
	assert list[0].names == ['x3']
}
