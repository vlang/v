import generic_struct_arg_iface_module as m

fn test_builtin_then_generic_struct() {
	p := m.twin()
	assert p.x == 4 && p.y == 4
}

fn test_array_then_generic_struct() {
	p := m.first_and_len()
	assert p.x == [1, 2, 3]
	assert p.y == 3
}

fn test_generic_struct_first_then_builtin() {
	assert m.sum() == 5
}

fn test_generic_struct_first_then_module_struct() {
	assert m.total().n == 5
}

fn test_builtin_then_map_of_generic_struct() {
	keyed := m.keyed()
	p := keyed['k'] or { panic('missing key') }
	assert p.x == 4 && p.y == 5
}

fn test_map_of_generic_struct_then_builtin() {
	assert m.keyed_sum() == 5
}

fn test_builtin_then_pointer_to_generic_struct() {
	p := m.boxed()
	assert p.x == 4 && p.y == 8
}

fn test_two_instantiations_pick_their_own_specialization() {
	a := m.int_pair()
	b := m.string_pair()
	assert a.x == 4 && a.y == 1
	assert b.x == 4 && b.y == 'four'
}

fn test_sum_type_then_generic_struct() {
	p := m.shape_then_pair()
	assert p.x == 4 && p.y == 4
}

fn test_generic_struct_then_sum_type() {
	sh := m.pair_then_shape()
	assert sh is m.Circle
	if sh is m.Circle {
		assert sh.r == 5
	}
}

fn test_alias_then_generic_struct() {
	p := m.count_then_pair()
	assert p.x == 4 && p.y == 5
}

fn test_generic_struct_then_alias() {
	assert int(m.pair_then_count()) == 6
}

fn test_function_type_then_generic_struct() {
	p := m.fn_then_pair()
	assert p.x == 2 && p.y == 4
}

fn test_fixed_array_then_generic_struct() {
	p := m.fixed_then_pair()
	assert p.x == 1 && p.y == 3
}

fn test_generic_struct_then_fixed_array() {
	assert m.pair_then_fixed() == [2, 3, 5]!
}
