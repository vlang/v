fn a() ?int {
	return none
}

fn abc() ?int {
	varz := a()
	dump(varz)
	assert varz == none
	return varz
}

fn test_option_call_propagation() {
	var := abc() or { 1 }
	assert var == 1
	println(var)
}

fn test_propagate_optional_calls_in_match() {
	assert some_func2(14)? + 'c' == 'aabcac'
}

fn some_func(i int) ?string {
	return 'a'
}

fn some_func2(i int) ?string {
	return match i {
		12 { some_func(1)? + 'b' }
		13 { some_func(1)? + 'b' + 'c' }
		14 { 'a' + some_func(1)? + 'b' + 'c' + some_func(1)? }
		else { none }
	}
}

fn test_option_void() {
	foo(22)?
	assert true
}

fn foo(n int) ? {
	if n > 0 {
		println(n)
	} else {
		return none
	}
}
