module main

import v.tests.testdata.fixed_array_param

fn check_fixed_array_param(data [fixed_array_param.size]u8) {
	assert data.len == fixed_array_param.size
	assert data.len != 0
}

fn test_accepts_a_fixed_array_with_an_imported_length() {
	check_fixed_array_param([fixed_array_param.size]u8{})
}
