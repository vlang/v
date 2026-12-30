fn test_explicit_conversion_before_option_wrapping() {
	number := ?int('42'.int())
	text := ?string(42.str())
	assert (number or { 0 }) == 42
	assert (text or { '' }) == '42'
	assert ?int(none) == none
	assert ?string(none) == none
}

fn test_option_pointer_to_string() {
	text := 'ok'
	ptr := ?&string(text)
	assert *(ptr or { panic('missing string') }) == 'ok'
}
