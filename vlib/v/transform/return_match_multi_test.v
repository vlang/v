fn combine(c u8, i int) (int, int) {
	return match c {
		`+` { 1 }
		`*` { 2 }
		else { 3 }
	}, i + 1
}

fn combine_nested(c u8, i int) (int, int, int) {
	return if c == `+` {
		match i {
			0 { 10 }
			else { 11 }
		}
	} else {
		12
	}, i + 1, i + 2
}

fn test_return_multiple_values_with_match_first() {
	a, b := combine(`*`, 5)
	assert a == 2
	assert b == 6
	x, y, z := combine_nested(`+`, 3)
	assert x == 11
	assert y == 4
	assert z == 5
}
