// vtest vflags: -d ownership -gc none

struct RangeGrid {
mut:
	header []string
}

struct DropCounter implements Drop {
mut:
	drops &int
}

fn (mut counter DropCounter) drop() {
	unsafe {
		*counter.drops += 1
	}
}

fn test_assigning_string_range_in_mut_array_loop_binding_updates_elements() {
	mut values := ['yore', 'yaya']
	for mut value in values {
		value = value[1..2]
	}
	assert values == ['o', 'a']

	mut fixed := ['yore', 'yaya']!
	for mut value in fixed {
		value = value[1..2]
	}
	assert fixed == ['o', 'a']!
}

fn test_assigning_string_range_in_mut_struct_field_loop_binding_updates_elements() {
	mut grid := RangeGrid{
		header: ['yore', 'yaya']
	}
	for mut value in grid.header {
		value = value[1..2]
	}
	assert grid.header == ['o', 'a']
}

fn test_assigning_string_range_in_indexed_mut_array_loop_binding_updates_elements() {
	mut values := ['yore', 'yaya']
	for i, mut value in values {
		value = value[1..2]
		assert values[i] == if i == 0 { 'o' } else { 'a' }
	}
	assert values == ['o', 'a']
}

fn test_assigning_string_range_in_mut_map_value_loop_binding_updates_values() {
	mut values := {
		'a': 'yore'
		'b': 'yaya'
	}
	for _, mut value in values {
		value = value[1..3]
	}
	assert values['a'] == 'or'
	assert values['b'] == 'ay'
}

fn test_replacing_mut_loop_binding_drops_previous_value() {
	mut drops := 0
	mut items := [DropCounter{ drops: &drops }, DropCounter{ drops: &drops }]
	for mut item in items {
		item = DropCounter{ drops: &drops }
	}
	assert drops == 2
}

fn test_self_assigning_mut_loop_binding_keeps_storage_valid() {
	mut values := ['ab'.repeat(2), 'cd'.repeat(2)]
	for mut value in values {
		value = value
	}
	assert values == ['abab', 'cdcd']
}
