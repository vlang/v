import v.tests.testdata.option_ref_text

fn test_nil() {
	text := option_ref_text.lookup('truncate')
	println(text)
	res := '${text}'
	assert res == '&Option(&nil)'
}

fn test_non_nil() {
	text := option_ref_text.lookup('Truncate')
	println(text)
	res := '${text}'
	assert res == '&Option(<div class="Truncate">abc</div>)'
}
