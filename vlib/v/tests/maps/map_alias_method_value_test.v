type MethodValues = map[string]int

fn (values MethodValues) get(key voidptr, zero voidptr) voidptr {
	assert values['a'] == 1
	return if isnil(key) { zero } else { key }
}

fn apply_map_alias_method(callback fn (voidptr, voidptr) voidptr) {
	value := 42
	assert callback(&value, &value) == &value
}

fn test_map_alias_declared_method_value_and_public_operations() {
	mut values := MethodValues({
		'a': 1
	})
	apply_map_alias_method(values.get)
	callback := values.get
	apply_map_alias_method(callback)
	assert values.len == 1
	assert values.keys() == ['a']
	assert values.values() == [1]
	values.delete('a')
	assert values.len == 0
}
