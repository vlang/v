import term

fn test_interpolation_with_nested_quotes() {
	println("'hello'${term.blue(", 'world'")} !")
}

fn test_escaped_backslash_after_string_interpolation() {
	test := 'test'
	a := '\\"${test}\\"'
	assert a == '\\"test\\"'
}
