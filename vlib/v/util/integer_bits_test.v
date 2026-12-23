module util

fn test_integer_bits_range_and_bases() {
	assert integer_bits('0xff_ff', 16, false)? == [u64(65535)]
	assert integer_bits('0b10000', 4, false) == none
	assert integer_bits('-0o10', 4, true)? == [u64(8)]
	assert integer_bits('-9', 4, true) == none
	assert integer_bits('8', 4, true) == none
	assert integer_bits('-1', 1, true)? == [u64(1)]
	assert integer_bits('1', 1, true) == none
	assert integer_bits('18446744073709551616', 65, false)? == [u64(0), 1]
	assert integer_bits('18446744073709551616', 65, true) == none
	assert integer_bits('-18446744073709551617', 65, true) == none
	assert integer_bits('-18446744073709551616', 65, true)? == [u64(0), 1]
	assert integer_bits('-1', 129, true)? == [~u64(0), ~u64(0), 1]
	assert integer_bits('0x1' + '0'.repeat(64), 257, false)? == [u64(0), 0, 0, 0, 1]
	assert integer_bits('0x1' + '0'.repeat(64), 256, false) == none
}
