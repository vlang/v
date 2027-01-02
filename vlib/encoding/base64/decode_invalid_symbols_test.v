import encoding.base64

// Invalid symbols must never read past the decode lookup table: lenient
// decoding maps every byte outside the alphabet to digit 0.
fn test_decode_invalid_symbols_stay_inside_lookup_table() {
	for b in [u8(123), 128, 200, 255] {
		input := [b, b, b, b].bytestr()
		expected := [u8(0), 0, 0]
		assert base64.decode(input) == expected
		assert base64.decode_str(input) == '\x00\x00\x00'
		mut buf := []u8{len: 3}
		assert base64.decode_in_buffer_bytes(input.bytes(), buf.data) == 3
		assert buf == expected
	}
}
