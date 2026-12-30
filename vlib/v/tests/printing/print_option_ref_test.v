import v.tests.testdata.option_ref_text

fn test_nil() {
	text := option_ref_text.lookup('truncate')
	println(text)
	res := '${text}'
	assert res == 'Option(none)'
}

fn test_non_nil() {
	text := option_ref_text.lookup('Truncate')
	println(text)
	res := '${text}'
	assert res == 'Option(&<div class="Truncate">abc</div>)'
}

fn format_optional_pointer(value ?&int) string {
	return '${value}'
}

fn test_optional_pointer_marker_belongs_to_payload() {
	x := 1
	assert format_optional_pointer(&x) == 'Option(&1)'
	assert format_optional_pointer(none) == 'Option(none)'
	option := ?int(x)
	assert '${&option}' == '&Option(1)'
}
