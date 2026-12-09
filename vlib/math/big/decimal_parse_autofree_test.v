// vtest vflags: -autofree -gc none
module big

fn test_decimal_parse_keeps_returned_digits_under_autofree() {
	for input in ['123456789012345678901234567890', '+000123456789012345678901234567890',
		'-123456789012345678901234567890'] {
		value := integer_from_string(input)!
		// Reuse a same-sized allocation after the parser's local has gone out of scope.
		scratch := []u64{len: 2, init: u64(42)}
		assert value.digits == [u64(248789718555101906), u64(107081695084)]
		assert value.signum == if input.starts_with('-') { -1 } else { 1 }
		assert !value.is_const
		assert scratch == [u64(42), u64(42)]
	}
}

fn test_decimal_parse_limb_boundary_and_zero_under_autofree() {
	value := integer_from_radix('1152921504606846976', 10)!
	scratch := []u64{len: 2, init: u64(42)}
	assert value.digits == [u64(0), u64(1)]
	assert value.signum == 1
	assert scratch == [u64(42), u64(42)]
	for input in ['0', '+000', '-000'] {
		zero := integer_from_string(input)!
		assert zero.digits.len == 0
		assert zero.signum == 0
	}
}
