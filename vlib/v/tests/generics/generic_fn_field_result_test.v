import field_result

struct Loop {
	id   string
	text string
}

fn items() []Loop {
	return [Loop{'a', 'one'}, Loop{'b', 'two'}]
}

fn test_function_field_keeps_main_array_element_type() {
	values := field_result.bound(items).get()
	assert values.element_size == int(sizeof(Loop))
	assert values[0].text == 'one'
	assert values[1].text == 'two'
}

fn test_function_field_result_in_local_and_tuple() {
	p := field_result.bound(items)
	assert p.via_local()[1].text == 'two'
	values, n := p.both()
	assert values[0].text == 'one'
	assert n == 1
}
