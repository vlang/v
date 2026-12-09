import v.tests.same_name_types_str_methods.withstr { Any }

fn test_selectively_imported_sum_type_keeps_its_custom_str() {
	values := []Any{len: 1, init: withstr.Any(1)}
	value := values[0]
	assert value.str() == 'withstr-any'
	assert '${value}' == 'withstr-any'
	assert values.str() == 'withstr-array'
	assert dump(value) == value
}
