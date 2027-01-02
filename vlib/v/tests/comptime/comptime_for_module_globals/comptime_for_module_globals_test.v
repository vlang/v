import states
import states.nested

struct Local {
	module_state LocalState
}

struct LocalState {
	local_field int
}

fn test_comptime_for_over_module_global_fields() {
	mut names := []string{}
	$for field in states.module_state.fields {
		names << field.name
	}
	assert names == ['f']
}

fn test_comptime_for_over_module_global_methods() {
	mut names := []string{}
	$for method in states.module_state.methods {
		names << method.name
	}
	assert names == ['hi']
}

fn test_comptime_for_over_field_of_module_global() {
	mut names := []string{}
	$for field in states.module_owner.s.fields {
		names << field.name
	}
	$for method in states.module_owner.s.methods {
		names << method.name
	}
	assert names == ['f', 'hi']
}

fn test_comptime_for_over_nested_module_global() {
	mut names := []string{}
	$for field in nested.nested_state.fields {
		names << field.name
	}
	assert names == ['g']
}

fn test_local_variable_hides_module_of_the_same_name() {
	mut names := []string{}
	for states in [Local{}] {
		assert states.module_state.local_field == 0
		$for field in states.module_state.fields {
			names << field.name
		}
	}
	assert names == ['local_field']
}

fn test_module_reads_its_global_through_its_own_name() {
	assert states.own_field_names() == ['f']
	assert nested.own_field_names() == ['g']
}
