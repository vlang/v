// Modbus TCP (specification V1.1b3) client and server.
//
// Modbus is the request/response protocol most industrial devices speak:
// a function code selects a table (coils, discrete inputs, holding or input
// registers) and an address range inside it. Over TCP the PDU travels in a
// seven-byte MBAP header carrying a transaction id, so several outstanding
// requests can share one connection.
module modbus

import time

// default_port is the registered Modbus TCP port.
pub const default_port = 502

// default_timeout bounds a request when none is configured.
pub const default_timeout = 5 * time.second

// max_read_registers is the largest register count a read request may ask for.
pub const max_read_registers = 125

// max_read_bits is the largest bit count a read request may ask for.
pub const max_read_bits = 2000

// max_write_registers is the largest register count a write request may carry.
pub const max_write_registers = 123

// max_write_bits is the largest bit count a write request may carry.
pub const max_write_bits = 1968

// max_pdu_length is the largest protocol data unit Modbus allows.
pub const max_pdu_length = 253

// Function codes.
pub const fc_read_coils = u8(1)
pub const fc_read_discrete_inputs = u8(2)
pub const fc_read_holding_registers = u8(3)
pub const fc_read_input_registers = u8(4)
pub const fc_write_single_coil = u8(5)
pub const fc_write_single_register = u8(6)
pub const fc_write_multiple_coils = u8(15)
pub const fc_write_multiple_registers = u8(16)

// ExceptionCode is the Modbus exception field.
pub enum ExceptionCode {
	illegal_function             = 1
	illegal_data_address         = 2
	illegal_data_value           = 3
	server_device_failure        = 4
	acknowledge                  = 5
	server_device_busy           = 6
	memory_parity_error          = 8
	gateway_path_unavailable     = 10
	gateway_target_device_failed = 11
}

// exception_name returns a readable name for an exception code.
pub fn exception_name(code u8) string {
	return match code {
		1 { 'illegal function' }
		2 { 'illegal data address' }
		3 { 'illegal data value' }
		4 { 'server device failure' }
		5 { 'acknowledge' }
		6 { 'server device busy' }
		8 { 'memory parity error' }
		10 { 'gateway path unavailable' }
		11 { 'gateway target device failed to respond' }
		else { 'unknown exception ${code}' }
	}
}

// err_short_frame is returned when a frame ends before its declared length.
pub const err_short_frame = error('modbus: frame is shorter than its header')

// err_bad_protocol is returned when the MBAP protocol id is not 0.
pub const err_bad_protocol = error('modbus: invalid protocol identifier')

// err_transaction_mismatch is returned when a response does not answer the
// request that is waiting for it.
pub const err_transaction_mismatch = error('modbus: response transaction id does not match')

// err_invalid_count is returned for a count outside the specification limits.
pub const err_invalid_count = error('modbus: count outside the specification limits')

// u16_bytes returns n in network byte order.
fn u16_bytes(n u16) []u8 {
	return [u8(n >> 8), u8(n)]
}

// build_mbap wraps pdu in the MBAP header.
fn build_mbap(transaction u16, unit u8, pdu []u8) []u8 {
	mut frame := []u8{cap: 7 + pdu.len}
	frame << u16_bytes(transaction)
	frame << u16_bytes(u16(0)) // protocol id
	frame << u16_bytes(u16(1 + pdu.len)) // unit id + pdu
	frame << unit
	frame << pdu
	return frame
}

// Mbap is the parsed MBAP header.
struct Mbap {
	transaction u16
	protocol    u16
	length      u16
	unit        u8
}

// parse_mbap parses a seven-byte MBAP header.
fn parse_mbap(data []u8) !Mbap {
	if data.len < 7 {
		return err_short_frame
	}
	return Mbap{
		transaction: u16(data[0]) << 8 | u16(data[1])
		protocol:    u16(data[2]) << 8 | u16(data[3])
		length:      u16(data[4]) << 8 | u16(data[5])
		unit:        data[6]
	}
}

// pack_bits packs booleans into Modbus bit order, least significant bit first.
fn pack_bits(bits []bool) []u8 {
	mut packed := []u8{len: (bits.len + 7) / 8}
	for i, bit in bits {
		if bit {
			packed[i / 8] |= u8(1) << (i % 8)
		}
	}
	return packed
}

// unpack_bits unpacks count bits from Modbus bit order.
fn unpack_bits(packed []u8, count int) []bool {
	mut bits := []bool{len: count}
	for i in 0 .. count {
		if i / 8 < packed.len {
			bits[i] = packed[i / 8] & (u8(1) << (i % 8)) != 0
		}
	}
	return bits
}

// registers_from_bytes decodes big-endian register values.
fn registers_from_bytes(data []u8) []u16 {
	mut values := []u16{cap: data.len / 2}
	for i := 0; i + 1 < data.len; i += 2 {
		values << u16(data[i]) << 8 | u16(data[i + 1])
	}
	return values
}

// registers_to_bytes encodes register values big-endian.
fn registers_to_bytes(values []u16) []u8 {
	mut data := []u8{cap: values.len * 2}
	for v in values {
		data << u16_bytes(v)
	}
	return data
}

// validate_request_pdu checks the length of an outgoing PDU.
fn validate_request_pdu(pdu []u8) ! {
	if pdu.len == 0 || pdu.len > max_pdu_length {
		return error('modbus: invalid PDU length ${pdu.len}')
	}
}

// response_data validates a response PDU against its request and returns the
// response data without its function code. Exception responses become errors.
fn response_data(request []u8, response []u8) ![]u8 {
	if response.len == 0 {
		return err_short_frame
	}
	function := response[0]
	if function & 0x80 != 0 {
		code := if response.len > 1 { response[1] } else { u8(0) }
		return error('modbus: exception ${int(code)} (${exception_name(code)}) for function ${int(function & 0x7f)}')
	}
	if function != request[0] {
		return error('modbus: response function ${int(function)} does not match the request ${int(request[0])}')
	}
	return response[1..]
}

// build_read_pdu builds the request PDU shared by the read functions.
fn build_read_pdu(function u8, address u16, count int) []u8 {
	mut pdu := []u8{cap: 5}
	pdu << function
	pdu << u16_bytes(address)
	pdu << u16_bytes(u16(count))
	return pdu
}

// parse_bits_response extracts count bits from a read-bits response.
fn parse_bits_response(data []u8, count int) ![]bool {
	if data.len < 1 {
		return err_short_frame
	}
	byte_count := int(data[0])
	if data.len < 1 + byte_count {
		return err_short_frame
	}
	return unpack_bits(data[1..1 + byte_count], count)
}

// parse_registers_response extracts register values from a read-registers
// response.
fn parse_registers_response(data []u8) ![]u16 {
	if data.len < 1 {
		return err_short_frame
	}
	byte_count := int(data[0])
	if data.len < 1 + byte_count {
		return err_short_frame
	}
	return registers_from_bytes(data[1..1 + byte_count])
}

// check_write_echo validates the address echoed by a write response.
fn check_write_echo(data []u8, address u16) ! {
	if data.len < 4 {
		return err_short_frame
	}
	if registers_from_bytes(data[0..4])[0] != address {
		return error('modbus: write echo has a different address')
	}
}
