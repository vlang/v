module base58

fn test_decode_empty_input_returns_empty() {
	assert decode('')! == ''
	assert decode_walpha('', btc_alphabet)! == ''
	assert decode_bytes([]u8{})! == []u8{}
}

// An all-zero-digit input has no most significant byte, so the decoder takes
// the "it's all zeroes" return path. Three NUL bytes encode to '111'.
fn test_decode_all_zero_digits_round_trips_three_nul_bytes() {
	three_nuls := '\x00\x00\x00'
	encoded := encode(three_nuls)
	assert encoded == '111'
	assert decode(encoded)! == three_nuls
}
