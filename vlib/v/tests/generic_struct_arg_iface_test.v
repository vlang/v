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
