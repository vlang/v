import math.big
import math.fractions

fn bi(s string) big.Integer {
	return big.integer_from_string(s) or { panic(err) }
}

fn test_fraction_negate() {
	f := fractions.fraction(3, 4)
	assert f.negate() == fractions.fraction(-3, 4)
	assert fractions.fraction(-3, 4).negate() == f
	assert f.negate().negate() == f
}

fn test_rational_i64_negate() {
	f := fractions.rational[i64](5, 6)
	assert f.negate().str() == '-5/6'
	// negate keeps the reduction state untouched
	assert f.negate().is_reduced == f.is_reduced
}

fn test_i32_rational_negative_denominator_and_subtraction() {
	// a negative denominator negates both parts
	assert fractions.rational[i32](4, -8).str() == '-4/8'
	// subtraction with a shared denominator factor takes the general path
	diff := fractions.rational[i32](1, 2) - fractions.rational[i32](1, 4)
	assert diff.str() == '1/4'
	assert diff == fractions.rational[i32](1, 4)
}

fn test_big_fraction_subtraction() {
	// the coprime-denominator shortcut
	assert (fractions.big_fraction(bi('1'), bi('2')) - fractions.big_fraction(bi('1'),
		bi('3'))).str() == '1/6'
	// the general path when the denominators share a factor
	f1 := fractions.big_fraction(bi('7'), bi('3'))
	f2 := fractions.big_fraction(bi('5'), bi('6'))
	assert (f1 - f2).str() == '3/2'
	assert (f1 - f2) > f2
}
