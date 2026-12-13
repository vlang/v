import math.big

// set_bit works on the magnitude and keeps the sign, also for a bit above the
// highest digit of the integer.
fn test_set_bit_above_the_magnitude_keeps_a_negative_sign() {
	for i in [u32(1), 63, 64, 100, 188] {
		mut a := big.integer_from_int(-2)
		a.set_bit(i, true)
		expected := big.integer_from_int(2).bitwise_or(big.one_int.left_shift(i)).neg()
		assert a == expected, 'bit ${i}: ${a}'
		assert a.signum == -1
	}
}

fn test_set_bit_on_a_negative_integer_matches_the_magnitude_rule() {
	mut a := big.integer_from_string('-1035292155563789655')!
	a.set_bit(177, true)
	assert a.str() == '-191561942608236107294793378393788648987634545836739927'
	a.set_bit(177, false)
	assert a.str() == '-1035292155563789655'
	mut b := big.integer_from_int(-5)
	b.set_bit(1, true)
	assert b == big.integer_from_int(-7)
}

fn test_clearing_highest_bit_normalizes_magnitude_and_zero() {
	for value in [-2, 2] {
		original := big.integer_from_int(value)
		mut a := big.integer_from_int(value)
		a.set_bit(177, true)
		a.set_bit(177, false)
		assert a == original
		assert a.bit_len() == original.bit_len()
		a.set_bit(1, false)
		assert a == big.zero_int
		a.set_bit(3, true)
		assert a == big.integer_from_int(8)
	}
}
