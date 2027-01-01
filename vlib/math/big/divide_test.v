module big

fn assert_divide(a Integer, b Integer, mode DivideMode, expected string) {
	got := a.divide(b, mode)
	assert got.str() == expected, 'divide ${mode.str()}: got ${got.str()}, want ${expected}'
}

fn test_integer_divide_rounding_modes() {
	a := integer_from_int(7)
	b := integer_from_int(2)
	assert_divide(a, b, .trunc, '3')
	assert_divide(a, b, .floor, '3')
	assert_divide(a, b, .round, '4')
	assert_divide(a, b, .ceil, '4')

	neg_a := integer_from_int(-7)
	assert_divide(neg_a, b, .trunc, '-3')
	assert_divide(neg_a, b, .floor, '-4')
	assert_divide(neg_a, b, .round, '-4')
	assert_divide(neg_a, b, .ceil, '-3')

	neg_b := integer_from_int(-2)
	assert_divide(a, neg_b, .trunc, '-3')
	assert_divide(a, neg_b, .floor, '-4')
	assert_divide(a, neg_b, .round, '-4')
	assert_divide(a, neg_b, .ceil, '-3')
	assert_divide(neg_a, neg_b, .trunc, '3')
	assert_divide(neg_a, neg_b, .floor, '3')
	assert_divide(neg_a, neg_b, .round, '4')
	assert_divide(neg_a, neg_b, .ceil, '4')
}

fn test_integer_divide_exact_and_ties() {
	exact := integer_from_int(4)
	two := integer_from_int(2)
	for mode in [DivideMode.trunc, DivideMode.floor, DivideMode.round, DivideMode.ceil] {
		assert_divide(exact, two, mode, '2')
	}
	five := integer_from_int(5)
	assert_divide(five, two, .round, '3')
	assert_divide(integer_from_int(-5), two, .round, '-3')
	three := integer_from_int(3)
	assert_divide(one_int, three, .trunc, '0')
	assert_divide(one_int, three, .floor, '0')
	assert_divide(one_int, three, .round, '0')
	assert_divide(one_int, three, .ceil, '1')
	assert_divide(integer_from_int(-1), three, .trunc, '0')
	assert_divide(integer_from_int(-1), three, .floor, '-1')
	assert_divide(integer_from_int(-1), three, .round, '0')
	assert_divide(integer_from_int(-1), three, .ceil, '0')
	assert_divide(integer_from_int(2), three, .round, '1')
	assert_divide(integer_from_int(-2), three, .round, '-1')
}

fn test_integer_divide_large_values() {
	n := integer_from_string('100000000000000000000000000000000000001')!
	d := integer_from_string('300000000000000000000000000000000000000')!
	assert_divide(n, d, .trunc, '0')
	assert_divide(n, d, .floor, '0')
	assert_divide(n, d, .round, '0')
	assert_divide(n, d, .ceil, '1')
	assert_divide(n.neg(), d, .trunc, '0')
	assert_divide(n.neg(), d, .floor, '-1')
	assert_divide(n.neg(), d, .round, '0')
	assert_divide(n.neg(), d, .ceil, '0')
}
