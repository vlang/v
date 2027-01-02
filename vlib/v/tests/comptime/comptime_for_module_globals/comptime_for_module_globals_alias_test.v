import states as zz
import states.nested as yy

fn test_comptime_for_over_aliased_module_globals() {
	mut names := []string{}
	$for field in zz.module_state.fields {
		names << field.name
	}
	$for method in zz.module_state.methods {
		names << method.name
	}
	$for field in zz.module_owner.s.fields {
		names << field.name
	}
	$for field in yy.nested_state.fields {
		names << field.name
	}
	assert names == ['f', 'hi', 'f', 'g']
}

fn generic_names[T](_ T) []string {
	mut names := []string{}
	$for field in zz.module_state.fields {
		names << field.name
	}
	return names
}

fn test_comptime_for_over_module_global_in_generic_function() {
	assert generic_names(1) == ['f']
	assert generic_names('a') == ['f']
}
