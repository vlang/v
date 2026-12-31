import v.tests.module_named_like_c_fn.bind

fn C.bind(fd i32, address voidptr, size u32) i32

// `bind` is the module here, not `C.bind`.
fn test_interpolation_of_members_of_a_module_named_like_a_c_fn() {
	assert '${bind.name}' == 'x'
	assert '${bind.name:3}' == '  x'
	assert '${bind.name.len}' == '1'
	assert '${bind.three()}' == '3'
}
