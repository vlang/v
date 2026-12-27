fn test_explicit_conversion_before_option_wrapping() {
	number := ?int('42'.int())
	text := ?string(42.str())
	assert (number or { 0 }) == 42
	assert (text or { '' }) == '42'
	assert ?int(none) == none
	assert ?string(none) == none
}
