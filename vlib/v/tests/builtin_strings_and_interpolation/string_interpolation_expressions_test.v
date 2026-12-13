fn show_info(a string) string {
	return a
}

fn show_more_info(a string, b string) string {
	return a + b
}

fn test_interpolation_string_args() {
	assert '${show_info('abc')}' == 'abc'
	assert '${show_info('abc')}' == 'abc'

	assert '1_${show_info('aaa')} 2_${show_info('bbb')}' == '1_aaa 2_bbb'
	assert '1_${show_info('aaa')} 2_${show_info('bbb')}' == '1_aaa 2_bbb'

	assert 'aaa' == 'aaa'
	assert 'aaa' == 'aaa'

	assert '${'aaa' + 'bbb'}' == 'aaabbb'
	assert '${'aaa' + 'bbb'}' == 'aaabbb'
	assert '${'aaa' + 'bbb'}' == 'aaabbb'
	assert '${'aaa' + 'bbb'}' == 'aaabbb'

	assert '${show_more_info('aaa', 'bbb')}' == 'aaabbb'
	assert '${show_more_info('aaa', 'bbb')}' == 'aaabbb'
	assert '${show_more_info('aaa', 'bbb')}' == 'aaabbb'
	assert '${show_more_info('aaa', 'bbb')}' == 'aaabbb'

	assert '1_${show_more_info('aaa', '111')} 2_${show_more_info('bbb', '222')}' == '1_aaa111 2_bbb222'
	assert '1_${show_more_info('aaa', '111')} 2_${show_more_info('bbb', '222')}' == '1_aaa111 2_bbb222'

	assert '"${show_info('abc')}"' == '"abc"'
}

fn test_string_interpolation_string_lit_with_fmt() {
	println('${'hello':-12s}')
	assert '${'hello':-12s}' == 'hello       '
	println('${'hello':12s}')
	assert '${'hello':12s}' == '       hello'
}

fn test_string_interpolation_match_expr() {
	x := 0

	println('Hello ${match x {
		0 { 'John' }
		1 { 'George' }
		else { 'Others' }
	}}')

	assert '${match x {
		0 { 'John' }
		1 { 'George' }
		else { 'Others' }
	}}' == 'John'
}

struct St {}

fn foo() ?int {
	return 22
}

fn test_string_interpolation_inner_cbr() {
	s1 := '${foo() or { 11 }}'
	println(s1)
	assert s1 == '22'

	s2 := '${St{}}'
	println(s2)
	assert s2 == 'St{}'

	s3 := '${{
		'a': 1
	}}'
	println(s3)
	assert s3 == "{'a': 1}"
}
