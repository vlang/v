// vtest vflags: -w
import v.tests.testdata.generic_call_inputs

fn test_calling_functions_with_map_initializations_containing_arrays() {
	result := generic_call_inputs.empty_array_keys({
		// The array literals must use the builtin string type.
		'users':  []string{}
		'groups': []string{}
	}, sorted: true)
	assert result == ['groups', 'users']
}
