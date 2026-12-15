fn f() ?int {
	return none
}

fn test_option_if_expr() {
	fallback := 0
	i := f() or {
		if fallback == 0 {
			int(0)
		} else {
			int(-1)
		}
	}
	println(i)
	assert i == 0
}

fn test_option_if_expr_with_panic_call() {
	mut x := ?string(none)
	x = if true {
		''
	} else {
		panic('')
	}
	println(x)
	assert true
}

fn test_if_infers_option_from_none() {
	v := if true { none } else { 1 }
	assert '${v}' == 'Option(none)'
	v2 := if false { 1 } else { none }
	assert '${v2}' == 'Option(none)'
	v3 := if true { 1 } else { none }
	assert '${v3}' == 'Option(1)'
}
