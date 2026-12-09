@[unsafe]
fn next_tick() int {
	mut static ticks := 0
	ticks++
	return ticks
}

struct Item {
	value int = unsafe { next_tick() }
}

struct Group {
	items [2]Item
}

struct Holder {
	g Group
}

// The order C evaluates an initializer list in is unspecified, so the elements
// are compared as a set, by their sum.
fn test_a_fixed_array_field_runs_each_element_default_once() {
	start := unsafe { next_tick() }
	g := Group{}
	assert unsafe { next_tick() } == start + 3
	assert g.items[0].value + g.items[1].value == 2 * start + 3
}

fn test_a_nested_fixed_array_field_runs_each_element_default_once() {
	start := unsafe { next_tick() }
	h := Holder{}
	assert unsafe { next_tick() } == start + 3
	assert h.g.items[0].value + h.g.items[1].value == 2 * start + 3
}

fn test_an_array_of_structs_with_a_fixed_array_runs_each_element_default_once() {
	start := unsafe { next_tick() }
	gs := []Group{len: 1}
	assert unsafe { next_tick() } == start + 3
	assert gs[0].items[0].value + gs[0].items[1].value == 2 * start + 3
}
