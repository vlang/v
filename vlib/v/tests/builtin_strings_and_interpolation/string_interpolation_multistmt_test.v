// vtest vflags: -w

// This file checks that string interpolations where expressions that generate
// multiple C statements work correctly
import v.tests.testdata.generic_call_inputs

fn test_array_map_interpolation() {
	numbers := [1, 2, 3]
	assert '${numbers.map(it * it)}' == '[1, 4, 9]'
}

fn test_map_literal_in_generic_call_interpolation() {
	assert '${generic_call_inputs.empty_array_keys({
		'users':  []string{}
		'groups': []string{}
		'filled': ['value']
	}, sorted: true)}' == "['groups', 'users']"
}
