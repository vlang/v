type GenericValue = int | string

fn assign_generic_string[T](x T) string {
	mut text := ''
	text = x
	text += x
	return text
}

fn index_generic_string[T](x T) string {
	return [x][0] + 'a'
}

fn match_generic_value[T](x T, first bool) T {
	return match first {
		true { x }
		else { x }
	}
}

fn generic_literal[T](x T) []T {
	return [x, x]
}

fn generic_sum_match[T](x T, first bool) GenericValue {
	return match first {
		true { x }
		else { '' }
	}
}

fn generic_sum_array[T](x T) []GenericValue {
	return [GenericValue(0), x]
}

fn generic_empty_context[T](x T) []T {
	mut values := []T{}
	values << x
	values = []
	return values
}

fn generic_optional_context[T](x T) ?T {
	mut value := ?T(x)
	value = none
	return value
}

fn generic_smartcast_assignment[T](x T) string {
	mut text := ''
	if x is string {
		text = x
	}
	return text
}

fn generic_builtin_type_context[T](x T) string {
	assert sizeof(string) > 0
	return int(x).str()
}

fn test_valid_generic_value_contexts() {
	assert assign_generic_string('v') == 'vv'
	assert index_generic_string('v') == 'va'
	assert match_generic_value(42, true) == 42
	assert match_generic_value('v', false) == 'v'
	assert generic_literal(GenericValue(42)) == [GenericValue(42), GenericValue(42)]
	assert generic_sum_match(42, true) == GenericValue(42)
	assert generic_sum_match(42, false) == GenericValue('')
	assert generic_sum_array(GenericValue('v')) == [GenericValue(0), GenericValue('v')]
	assert generic_empty_context(42) == []int{}
	assert generic_optional_context(42) == none
	assert generic_smartcast_assignment(GenericValue('v')) == 'v'
	assert generic_builtin_type_context(42) == '42'
}
