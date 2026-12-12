import strings

fn test_strings_builder_shift_array_reverse() {
	mut a := strings.new_builder(0)
	mut b := strings.new_builder(0)
	b << 'abcde'.bytes()
	a << b.reverse()
	assert a.str() == 'edcba'
}
