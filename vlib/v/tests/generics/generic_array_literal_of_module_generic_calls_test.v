import v.tests.generics.array_literal_generic_calls_module as gens

// An array literal of another module's generic calls, passed to a generic
// function of that module: one_of's T is string, not constant's open T. That
// placeholder used to reach map_of as the key type `gens.T`, and the compiler
// panicked on `map[gens.T]string`.
fn test_array_literal_of_module_generic_calls_infers_concrete_key_type() {
	k := gens.one_of([gens.constant('a'), gens.constant('b')])
	g := gens.map_of(k, gens.constant('x'))
	assert g.draw()! == {
		'b': 'x'
	}
}

fn test_array_literal_of_module_generic_calls_infers_concrete_value_type() {
	g := gens.map_of(gens.constant(1), gens.one_of([gens.constant(2), gens.constant(3)]))
	assert g.draw()! == {
		1: 3
	}
}
