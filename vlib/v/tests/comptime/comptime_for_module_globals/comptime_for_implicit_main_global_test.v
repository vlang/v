struct ImplicitMainState {
	n int
}

__global implicit_main_state = ImplicitMainState{}

fn test_comptime_for_over_global_qualified_with_implicit_main_module() {
	mut names := []string{}
	$for field in main.implicit_main_state.fields {
		names << field.name
	}
	assert main.implicit_main_state.n == 0
	assert names == ['n']
}
