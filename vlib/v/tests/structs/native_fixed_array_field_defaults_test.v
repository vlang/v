@[has_globals]
module main

__global fixed_array_field_ticks = 0

fn next_fixed_array_field_tick() int {
	fixed_array_field_ticks++
	return fixed_array_field_ticks
}

struct NativeDefaultItem {
	value int = next_fixed_array_field_tick()
	other int
}

struct NativeDefaultGroup {
	items [3]NativeDefaultItem
}

struct NativeDefaultOuter {
	group NativeDefaultGroup
}

fn test_fixed_array_field_defaults_run_for_each_element() {
	fixed_array_field_ticks = 0
	g := NativeDefaultOuter{}
	assert fixed_array_field_ticks == 3
	// C can evaluate initializer elements in an unspecified order.
	a := g.group.items[0].value
	b := g.group.items[1].value
	c := g.group.items[2].value
	assert a + b + c == 6
	assert a != b && a != c && b != c
	assert a > 0 && b > 0 && c > 0
	assert g.group.items[1].other == 0
	given := NativeDefaultGroup{
		items: [NativeDefaultItem{ value: 8 }, NativeDefaultItem{ value: 9 },
			NativeDefaultItem{ value: 10 }]!
	}
	assert fixed_array_field_ticks == 3
	assert given.items[0].value == 8
	assert given.items[2].value == 10
}
