interface Any {}

fn empty_interface_noop() {}

fn test_empty_interface_function_tags() {
	mut values := []Any{}
	values << empty_interface_noop
	values << 5
	assert '${values[0]}' == 'Any(fn ())'
	assert '${values[1]}' == 'Any(5)'
	assert '${values}' == '[Any(fn ()), Any(5)]'
	f := empty_interface_noop
	values << f
	assert '${values[2]}' == 'Any(fn ())'
}
