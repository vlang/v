module modbus

// This file pins the exact wire encoding of the PDU, MBAP and RTU helpers and
// exercises the malformed-frame paths that modbus_test.v does not reach.

// response_error returns the error message of a rejected response, or an empty
// string when response_data accepts it.
fn response_error(request []u8, response []u8) string {
	response_data(request, response) or { return err.msg() }
	return ''
}

fn pdu_length_rejected(pdu []u8) bool {
	validate_request_pdu(pdu) or { return true }
	return false
}

fn rtu_frame_rejected(frame []u8) bool {
	parse_rtu_frame(frame) or { return true }
	return false
}

fn test_u16_network_order() {
	assert u16_bytes(0x0102) == [u8(1), 2]
	assert u16_bytes(0xFFFF) == [u8(0xFF), 0xFF]
	assert u16_bytes(0) == [u8(0), 0]
}

fn test_mbap_wire_bytes() {
	frame := build_mbap(0x1234, 7, [u8(3), 0x00, 0x00, 0x00, 0x02])
	assert frame == [u8(0x12), 0x34, 0x00, 0x00, 0x00, 0x06, 0x07, 0x03, 0x00, 0x00, 0x00, 0x02]
	header := parse_mbap(frame) or { panic(err) }
	assert header.transaction == 0x1234
	assert header.protocol == 0
	assert header.length == 6
	assert header.unit == 7
	// An empty PDU still has a one-byte MBAP length: the unit id only.
	assert build_mbap(0, 0, []) == [u8(0), 0, 0, 0, 0, 1, 0]
}

fn test_mbap_length_bounds() {
	assert (parse_mbap([u8(0), 1, 0, 0, 0, 2, 1]) or { panic(err) }).length == 2
	longest := [u8(0), 1, 0, 0, 0, 254, 1]
	assert (parse_mbap(longest) or { panic(err) }).length == max_pdu_length + 1
	if _ := parse_mbap([u8(0), 1, 0, 0, 0, 1, 1]) {
		assert false, 'length 1 accepted'
	}
	if _ := parse_mbap([u8(0), 1, 0, 0, 0, 255, 1]) {
		assert false, 'length 255 accepted'
	}
	if _ := parse_mbap([u8(0), 1, 0, 0, 0]) {
		assert false, 'six-byte header accepted'
	}
}

fn test_mbap_keeps_protocol_field() {
	// parse_mbap reports the protocol id; rejecting non-zero ids is the
	// client's and server's job.
	header := parse_mbap([u8(0), 1, 0, 1, 0, 2, 1]) or { panic(err) }
	assert header.protocol == 1
	assert header.unit == 1
}

fn test_request_pdu_length_bounds() {
	assert !pdu_length_rejected([u8(3)])
	assert !pdu_length_rejected([]u8{len: max_pdu_length})
	assert pdu_length_rejected([]u8{})
	assert pdu_length_rejected([]u8{len: max_pdu_length + 1})
}

fn test_exception_names() {
	assert exception_name(1) == 'illegal function'
	assert exception_name(2) == 'illegal data address'
	assert exception_name(3) == 'illegal data value'
	assert exception_name(4) == 'server device failure'
	assert exception_name(5) == 'acknowledge'
	assert exception_name(6) == 'server device busy'
	assert exception_name(8) == 'memory parity error'
	assert exception_name(10) == 'gateway path unavailable'
	assert exception_name(11) == 'gateway target device failed to respond'
	assert exception_name(9) == 'unknown exception 9'
	assert exception_name(255) == 'unknown exception 255'
}

fn test_register_and_bit_encoding() {
	assert registers_to_bytes([u16(0x1234), 0x00FF]) == [u8(0x12), 0x34, 0x00, 0xFF]
	assert registers_from_bytes([u8(0x12), 0x34, 0x00, 0xFF]) == [u16(0x1234), 0x00FF]
	// A trailing odd byte is not a register.
	assert registers_from_bytes([u8(0x12), 0x34, 0x56]) == [u16(0x1234)]
	assert registers_from_bytes([]u8{}) == []u16{}
	bits := [true, false, true, true, false, false, true, false, true]
	assert pack_bits(bits) == [u8(0b0100_1101), 0b0000_0001]
	assert unpack_bits([u8(0b0100_1101), 0b0000_0001], bits.len) == bits
	// Bits past the packed data read as false.
	assert unpack_bits([u8(1)], 9) == [true, false, false, false, false, false, false, false, false]
}

fn test_read_pdu_encoding() {
	assert build_read_pdu(fc_read_coils, 0x1234, 5) == [u8(1), 0x12, 0x34, 0x00, 0x05]
	assert build_read_pdu(fc_read_discrete_inputs, 0, 2000) == [u8(2), 0, 0, 0x07, 0xD0]
	assert build_read_pdu(fc_read_holding_registers, 0xFFFF, 125) == [u8(3), 0xFF, 0xFF, 0x00,
		0x7D]
	assert build_read_pdu(fc_read_input_registers, 1, 1) == [u8(4), 0, 1, 0, 1]
}

fn test_response_data_rejects_short_frames() {
	assert response_error([]u8{}, [u8(3)]) == err_short_frame.msg()
	assert response_error([u8(3)], []u8{}) == err_short_frame.msg()
	// A request PDU shorter than five bytes cannot be validated.
	assert response_error([u8(3), 0, 0], [u8(3), 1]) == err_short_frame.msg()
}

fn test_response_data_exception_responses() {
	request := [u8(3), 0, 0, 0, 1]
	msg := response_error(request, [u8(0x83), 2])
	assert msg.contains('exception 2')
	assert msg.contains('illegal data address')
	assert response_error(request, [u8(0x84), 2]).contains('invalid exception response')
	assert response_error(request, [u8(0x83), 2, 0]).contains('invalid exception response')
}

fn test_response_data_checks_function_and_payload() {
	assert response_error([u8(3), 0, 0, 0, 1], [u8(4), 2, 0, 1]).contains('does not match')
	assert response_error([u8(3), 0, 0, 0, 2], [u8(3), 2, 0, 1]).contains('byte count')
	assert response_error([u8(6), 0, 1, 0, 2], [u8(6), 0, 1, 0, 3]).contains('write echo')
	data := response_data([u8(6), 0, 1, 0, 2], [u8(6), 0, 1, 0, 2]) or { panic(err) }
	assert data == [u8(0), 1, 0, 2]
	read := response_data([u8(3), 0, 0, 0, 2], [u8(3), 4, 0, 10, 0, 11]) or { panic(err) }
	assert read == [u8(4), 0, 10, 0, 11]
	bits := response_data([u8(1), 0, 0, 0, 3], [u8(1), 1, 0b0000_0101]) or { panic(err) }
	assert bits == [u8(1), 0b0000_0101]
}

fn test_rtu_frame_wire_bytes() {
	// CRC-16/MODBUS of 01 03 00 00 00 01 is 0x0A84, transmitted low byte first.
	assert build_rtu_frame(1, [u8(3), 0, 0, 0, 1]) == [u8(1), 3, 0, 0, 0, 1, 0x84, 0x0A]
	unit, pdu := parse_rtu_frame([u8(1), 3, 0, 0, 0, 1, 0x84, 0x0A]) or { panic(err) }
	assert unit == 1
	assert pdu == [u8(3), 0, 0, 0, 1]
}

fn test_rtu_parse_rejects_bad_frames() {
	assert rtu_frame_rejected([u8(1), 2, 3])
	assert rtu_frame_rejected([]u8{len: max_rtu_adu + 1})
	frame := build_rtu_frame(1, [u8(3), 0, 0, 0, 1])
	mut bad_crc := frame.clone()
	bad_crc[bad_crc.len - 1] ^= 0xFF
	unit, _ := parse_rtu_frame(bad_crc) or {
		assert err.msg().contains('CRC'), err.msg()
		return
	}
	assert false, 'corrupted CRC accepted for unit ${unit}'
}
