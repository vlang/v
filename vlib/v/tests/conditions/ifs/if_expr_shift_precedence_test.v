fn shift_in_if(a u32, b u32, flag bool) u32 {
	return if flag { a << 8 | b } else { b << 8 + a }
}

fn shift_in_match(a u32, b u32, n int) u32 {
	return match n {
		0 { a << 8 ^ b }
		1 { a << (8 | b) }
		else { a << 8 | b + 1 }
	}
}

fn test_value_tails_use_normal_shift_precedence() {
	a, b := u32(1), u32(2)
	assert shift_in_if(a, b, true) == 258
	assert shift_in_if(a, b, false) == 513
	assert shift_in_match(a, b, 0) == 258
	assert shift_in_match(a, b, 1) == 1024
	assert shift_in_match(a, b, 2) == 259
	x := unsafe { a << 8 | b }
	y := unsafe { a << 8 }
	assert x == 258
	assert y == 256
}

fn test_append_still_takes_whole_expression_in_statements() {
	mut values := []int{}
	a, b := 1, 2
	if a != b {
		values << a | b
	}
	x := if a != b {
		values << a + b
		a << 8 + b
	} else {
		0
	}
	assert values == [3, 3]
	assert x == 258
}
