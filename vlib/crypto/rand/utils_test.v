module rand

// bytes_to_u64 packs the input into little-endian 64-bit words: the least
// significant word comes first, and the partial word is last.
fn test_bytes_to_u64() {
	assert bytes_to_u64([]u8{}) == []u64{}
	assert bytes_to_u64([u8(0x01), 0x02]) == [u64(0x0102)]
	assert bytes_to_u64([u8(0x01), 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08]) == [u64(0x0102030405060708)]
	assert bytes_to_u64([u8(0x01), 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08, 0x09]) == [
		u64(0x0203040506070809),
		u64(0x01),
	]
	full := []u8{len: 16, init: 0xff}
	assert bytes_to_u64(full) == [u64(0xffffffffffffffff), u64(0xffffffffffffffff)]
}

// int_u64 draws from the OS source of entropy, so only its contract is
// asserted: the result is always below the requested maximum.
fn test_int_u64_stays_below_max() {
	assert int_u64(0)! == 0
	assert int_u64(1)! == 0
	for limit in [u64(2), 3, 255, 256, 257, 65536, u64(1) << 63, max_u64] {
		for _ in 0 .. 32 {
			n := int_u64(limit)!
			assert n < limit, 'int_u64(${limit}) returned ${n}'
		}
	}
}
