struct ShorthandBox {
	value int
	label string = 'default'
}

fn shorthand_value(box ?ShorthandBox) string {
	if value := box {
		return '${value.value}:${value.label}'
	}
	return 'none'
}

fn shorthand_pointer(box ?&ShorthandBox) string {
	if value := box {
		return '${value.value}:${value.label}'
	}
	return 'none'
}

fn test_option_struct_shorthand_argument() {
	assert shorthand_value(value: 1) == '1:default'
	assert shorthand_value(value: 2, label: 'value') == '2:value'
	assert shorthand_value(ShorthandBox{ value: 3 }) == '3:default'
	assert shorthand_value(none) == 'none'
	value_fn := shorthand_value
	assert value_fn(value: 7, label: 'function') == '7:function'
}

fn test_option_pointer_struct_shorthand_argument() {
	assert shorthand_pointer(value: 4) == '4:default'
	assert shorthand_pointer(value: 5, label: 'pointer') == '5:pointer'
	assert shorthand_pointer(&ShorthandBox{ value: 6 }) == '6:default'
	assert shorthand_pointer(none) == 'none'
	pointer_fn := shorthand_pointer
	assert pointer_fn(value: 8) == '8:default'
}
