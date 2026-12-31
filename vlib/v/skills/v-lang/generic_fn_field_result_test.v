import v.tests.generics.field_result

struct Loop {
	text string
}

fn main_items() []Loop {
	return [Loop{'one'}]
}

fn module_items() []field_result.Loop {
	return [field_result.Loop{ n: 3 }]
}

fn test_function_field_keeps_each_array_element_type() {
	assert field_result.bound(main_items).get()[0].text == 'one'
	assert field_result.bound(module_items).get()[0].n == 3
}
