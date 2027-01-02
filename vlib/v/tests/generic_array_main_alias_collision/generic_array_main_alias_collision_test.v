module main

import units

type Name = string

// A generic function of another module builds an array of its type parameter values.
// A program alias sharing the callee module's alias name must stay the program's type.
fn test_array_literal_of_generic_parameter_keeps_main_alias() {
	assert units.count(Name('a'), Name('b')) == 2
}
