import aliases

struct Item {
	id int
}

fn main() {
	check_generic_returns()
}

@[manualfree]
fn check_generic_returns() {
	values := aliases.values[Item]([Item{ id: 7 }, Item{ id: 9 }])
	defer {
		unsafe { values.free() }
	}
	assert values[0].id == 7
	assert values[1].id == 9
	check_module_generic_struct()
	check_multiple_explicit_arguments()
	check_conditional_returns()
	check_generic_interface_dispatch()
	check_imported_recursive_equality()
}
