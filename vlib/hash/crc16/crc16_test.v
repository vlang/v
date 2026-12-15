module crc16

const check_text = '123456789'
// Both checksums read the same fixture bytes.
const check_bytes = unsafe { check_text.str.vbytes(check_text.len) }

fn test_ccitt_known() {
	// CRC-16/CCITT-FALSE of "123456789" is 0x29B1
	assert ccitt(check_bytes) == 0x29b1
}

fn test_modbus_known() {
	// CRC-16/MODBUS of "123456789" is 0x4B37
	assert modbus(check_bytes) == 0x4b37
}
