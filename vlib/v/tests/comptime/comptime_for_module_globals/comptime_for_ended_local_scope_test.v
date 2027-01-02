module main

import states

struct Local {
	module_state LocalState
	module_owner LocalOwner
}

struct LocalState {
	local_field int
}

struct LocalOwner {
	s LocalState
}

struct MainState {
	main_field int
}

fn maybe_local() ?Local {
	return Local{}
}

fn test_module_is_visible_again_after_a_loop_over_its_name() {
	mut names := []string{}
	for states in [Local{}] {
		for _ in 0 .. 1 {
			if states.module_state.local_field == 0 {
				$for field in states.module_state.fields {
					names << field.name
				}
			}
		}
		// The scopes that ended above do not end the loop variable.
		$for field in states.module_owner.s.fields {
			names << field.name
		}
	}
	assert names == ['local_field', 'local_field']
	names.clear()
	$for field in states.module_state.fields {
		names << field.name
	}
	$for method in states.module_state.methods {
		names << method.name
	}
	$for field in states.module_owner.s.fields {
		names << field.name
	}
	assert names == ['f', 'hi', 'f']
}

fn test_module_is_visible_again_after_a_nested_or_indexed_loop() {
	mut names := []string{}
	if names.len == 0 {
		for i, states in [Local{}] {
			assert i == 0
			$for field in states.module_state.fields {
				names << field.name
			}
		}
		$for field in states.module_state.fields {
			names << field.name
		}
	}
	$for field in states.module_state.fields {
		names << field.name
	}
	for states, value in {
		'a': Local{}
	} {
		assert states == 'a'
		assert value.module_state.local_field == 0
	}
	$for field in states.module_state.fields {
		names << field.name
	}
	// The name is a loop variable again.
	for states in [Local{}] {
		$for field in states.module_state.fields {
			names << field.name
		}
	}
	assert names == ['local_field', 'f', 'f', 'f', 'local_field']
}

fn test_module_is_visible_again_after_an_if_guard() {
	mut names := []string{}
	if states := maybe_local() {
		$for field in states.module_state.fields {
			names << field.name
		}
	} else {
		$for field in states.module_state.fields {
			names << field.name
		}
	}
	$for field in states.module_state.fields {
		names << field.name
	}
	assert names == ['local_field', 'f']
}

fn names_after_loop[T](value T) []string {
	mut names := []string{}
	for states in [value] {
		$for field in states.module_state.fields {
			names << field.name
		}
	}
	$for field in states.module_state.fields {
		names << field.name
	}
	return names
}

fn test_module_is_visible_again_in_generic_function() {
	assert names_after_loop(Local{}) == ['local_field', 'f']
}

fn test_variables_of_a_multiple_assignment_stay_visible() {
	mut names := []string{}
	first, second := if names.len == 0 {
		LocalState{}, MainState{}
	} else {
		LocalState{}, MainState{}
	}
	assert first.local_field == second.main_field
	$for field in first.fields {
		names << field.name
	}
	$for field in second.fields {
		names << field.name
	}
	assert names == ['local_field', 'main_field']
}
