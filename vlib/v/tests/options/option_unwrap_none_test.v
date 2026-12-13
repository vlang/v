fn fake_prompt[T](msg string, default ?T) string {
	return build_prompt(msg, default)
}

fn build_prompt[T](msg string, default ?T) string {
	mut s := msg
	if default != none {
		s += ' [${default}]'
	}
	s += ': '
	return s
}

fn test_generic_optional_prompt_default() {
	p1 := fake_prompt[string]('hello', none)
	p2 := fake_prompt[string]('hello', 'world')
	assert p1 == 'hello: '
	assert p2 == 'hello [world]: '
}

struct Foo {
mut:
	x string
	y ?string
}

fn test_assign_fallback_to_struct_fields() {
	a := ?string(none)
	mut foo := Foo{}
	foo.x = a or { 'test' }
	foo.y = a or { 'test' }

	assert foo.x == 'test'
	assert foo.y? == 'test'
}

fn test_print_repeated_option_fallback() {
	var := ?int(none)
	println(var or { 100 })
	println(var or { 100 })
	assert dump(var or { 100 }) == 100
	assert dump(var or { 100 }) == 100
	assert true
}

fn test_str_concat() {
	opt := ?string(none)
	x := match 1 {
		0 { 'abc' }
		else { 'def' }
	} + opt or { '!!!' }
	assert x == 'def!!!'

	y := opt or { '!!!' } + match 1 {
		0 { 'abc' }
		else { 'def' }
	}

	println(y)
	assert y == '!!!def'
}
