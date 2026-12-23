module lzma

fn test_properties_roundtrip() {
	props := Properties{
		lc:        3
		lp:        0
		pb:        2
		dict_size: 1 << 23
	}
	encoded := props.encode()
	assert encoded == [u8(0x5d), 0x00, 0x00, 0x80, 0x00]
	decoded := decode_properties(encoded)!
	assert decoded.lc == 3
	assert decoded.lp == 0
	assert decoded.pb == 2
	assert decoded.dict_size == 1 << 23
}

fn test_properties_reject_short() {
	short := [u8(0x5d)]
	decode_properties(short[..]) or {
		assert err.msg().contains('5 bytes')
		return
	}
	assert false
}

fn test_properties_reject_invalid_byte() {
	invalid := [u8(225), 0, 0, 0, 0]
	decode_properties(invalid) or {
		assert err.msg().contains('properties byte')
		return
	}
	assert false
}
