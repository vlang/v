type OptMapValue = int | string

fn plain_map_value(args map[string]OptMapValue) string {
	return '${args.len} ${args['x'] or { '?' }}'
}

fn optional_map_value(args ?map[string]OptMapValue) string {
	if m := args {
		return '${m.len} ${m['x'] or { '?' }}'
	}
	return 'none'
}

fn test_map_literal_for_optional_map_parameter() {
	// The literal must be materialised with the parameter's element type, not
	// inferred as map[string]string from the value alone.
	assert optional_map_value({
		'x': 'y'
	}) == plain_map_value({
		'x': 'y'
	})
	assert optional_map_value({
		'x': 3
	}) == plain_map_value({
		'x': 3
	})
}

struct OptionalMapHolder {
	values ?map[string]OptMapValue
}

fn optional_map_holder(values ?map[string]OptMapValue) OptionalMapHolder {
	return OptionalMapHolder{ values: values }
}

fn test_optional_map_literal_keeps_option_equality() {
	first := optional_map_holder({
		'x': 'y'
	})
	assert first == optional_map_holder({
		'x': 'y'
	})
	assert first != optional_map_holder({
		'x': 'z'
	})
	assert first != optional_map_holder(none)
}
