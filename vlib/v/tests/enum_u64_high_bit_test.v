enum WideMarker as u64 {
	high = u64(1) << 63
	next
	last = ~u64(0)
}

fn test_u64_backed_enum_keeps_the_high_bit() {
	assert u64(WideMarker.high) == u64(1) << 63
	assert u64(WideMarker.next) == (u64(1) << 63) + 1
	assert u64(WideMarker.last) == ~u64(0)
}
