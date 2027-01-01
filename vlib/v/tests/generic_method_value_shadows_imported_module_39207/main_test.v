module main

fn test_a_local_value_hides_a_module_imported_only_by_another_file() {
	a := u8(1)
	shapes := Wrapped[u8]{a}
	assert shapes.names[u8](a) == 'method 1 1'
	f := shapes.names[u8]
	assert f(a) == 'method 1 1'
	assert other() == 7
}

fn test_a_loop_variable_hides_a_module_imported_only_by_another_file() {
	a := u8(1)
	for shapes in [Wrapped[u8]{a}] {
		assert shapes.names[u8](a) == 'method 1 1'
		f := shapes.names[u8]
		assert f(a) == 'method 1 1'
	}
	assert other() == 7
}
