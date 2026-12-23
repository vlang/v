fn test_reversed_inclusive_unsigned_limits() {
	upper := u8(255)
	mut ascending := []u8{}
	for i := u8(254); upper >= i; i++ {
		ascending << i
		if ascending.len == 3 {
			break
		}
	}
	assert ascending == [u8(254), 255]

	lower := u8(0)
	mut descending := []u8{}
	for i := u8(1); lower <= i; i-- {
		descending << i
		if descending.len == 3 {
			break
		}
	}
	assert descending == [u8(1), 0]
}
