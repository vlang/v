import strconv

fn test_if_expr_with_index_expr() {
	a := [1, 2, 3]

	for input, expected in {
		'1':       2
		'invalid': 1
	} {
		b := if true { a[strconv.atoi(input) or { 0 }] } else { 0 }
		assert b == expected
	}
}

struct Foo {
	name string
}

fn test_if_expr_with_selector_expr() {
	a := [Foo{'abc1'}, Foo{'abc2'}, Foo{'abc3'}]

	for input, expected in {
		'1':       'abc2'
		'invalid': 'abc1'
	} {
		b := if true { a[strconv.atoi(input) or { 0 }].name } else { 'not found' }
		assert b == expected
	}
}
