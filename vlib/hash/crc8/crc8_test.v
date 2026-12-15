module crc8

fn test_smbus_known() {
	// CRC-8/SMBUS of "123456789" is 0xF4
	text := '123456789'
	// The checksum reads the fixture bytes without modifying them.
	assert smbus(unsafe { text.str.vbytes(text.len) }) == 0xf4
}
