module main

import exported

fn C.exported_matches(values [3]int, first int) bool

fn test_exported_fixed_array_keeps_v_int_elements() {
	values := [1, -2, 3]!
	assert exported.matches(values, 1)
	assert C.exported_matches([1, -2, 3]!, 1)
	assert C.exported_matches(values, 1)
}
