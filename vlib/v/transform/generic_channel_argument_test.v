module transform

import v.flat
import v.types

fn test_channel_generic_arguments_use_the_element_type() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})

	for name in ['chan int', 'chan []int', 'chan [2]int', 'chan chan []int',
		'chan map[string][]int'] {
		assert !t.generic_arg_is_unresolved(flat.source_type_id(name)), name
		assert t.explicit_generic_arg_is_known_type(name, 'main'), name
	}

	for name in ['chan T', 'chan []T', 'chan [2]T', 'chan chan []T',
		'chan map[string]T'] {
		assert t.generic_arg_is_unresolved(flat.source_type_id(name)), name
		assert !t.explicit_generic_arg_is_known_type(name, 'main'), name
	}

	assert !t.explicit_generic_arg_is_known_type('chan MissingType', 'main')
}
