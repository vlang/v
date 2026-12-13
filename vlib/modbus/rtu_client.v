module modbus

import serial
import time

// RtuLink is the byte link under an RTU client: it writes one complete ADU
// and reads one complete response ADU. SerialLink is the real implementation;
// tests substitute an in-memory one.
interface RtuLink {
mut:
	write_frame(frame []u8) !
	read_frame() ![]u8
	set_timeout(timeout time.Duration)
	close() !
}

// SerialLink is an RtuLink backed by a serial port.
struct SerialLink {
mut:
	port  &serial.Port = unsafe { nil }
	delay time.Duration
	wrote bool
}

// write_frame writes all of frame to the port, keeping at least the
// inter-frame delay of silence before every frame after the first.
fn (mut l SerialLink) write_frame(frame []u8) ! {
	if l.wrote && l.delay > 0 {
		time.sleep(l.delay)
	}
	mut written := 0
	for written < frame.len {
		n := l.port.write(frame[written..])!
		if n <= 0 {
			return error('modbus: serial write made no progress')
		}
		written += n
	}
	l.port.flush()!
	l.wrote = true
}

// read_exact reads exactly n bytes from the port.
fn (mut l SerialLink) read_exact(n int) ![]u8 {
	mut buf := []u8{cap: n}
	for buf.len < n {
		mut chunk := []u8{len: n - buf.len}
		read := l.port.read(mut chunk)!
		if read == 0 {
			return error('modbus: serial read timed out')
		}
		buf << chunk[..read]
	}
	return buf
}

// read_frame reads one RTU response ADU. RTU has no length field, so the
// length is derived from the function code: exception responses carry one
// code byte, read responses a byte count and its data, and write responses
// echo the four request argument bytes.
fn (mut l SerialLink) read_frame() ![]u8 {
	header := l.read_exact(2)!
	function := header[1]
	mut rest := []u8{}
	if function & 0x80 != 0 {
		rest << l.read_exact(1)!
	} else {
		match function {
			fc_read_coils, fc_read_discrete_inputs, fc_read_holding_registers,
			fc_read_input_registers {
				byte_count := l.read_exact(1)!
				rest << byte_count
				rest << l.read_exact(int(byte_count[0]))!
			}
			fc_write_single_coil, fc_write_single_register, fc_write_multiple_coils,
			fc_write_multiple_registers {
				rest << l.read_exact(4)!
			}
			else {
				return error('modbus: cannot determine the length of a response to function ${int(function)}')
			}
		}
	}
	rest << l.read_exact(2)!
	mut frame := header.clone()
	frame << rest
	return frame
}

// set_timeout changes the timeout used by subsequent reads.
fn (mut l SerialLink) set_timeout(timeout time.Duration) {
	l.port.set_timeout(timeout)
}

// close releases the serial port.
fn (mut l SerialLink) close() ! {
	l.port.close()!
}

// RtuClient is a Modbus RTU master bound to one serial port and unit.
pub struct RtuClient {
pub:
	// unit_id is the RTU slave address. Unit 0 broadcasts: writes are sent
	// without waiting for a response.
	unit_id u8
mut:
	link RtuLink
}

// new_rtu_client opens the serial port at `path` and returns an RTU master for
// unit_id. port_config.read_timeout bounds each response read; when it is zero
// default_timeout is used instead.
pub fn new_rtu_client(path string, port_config serial.PortConfig, unit_id u8) !&RtuClient {
	mut port := serial.open(path, port_config)!
	if port_config.read_timeout <= 0 {
		port.set_timeout(default_timeout)
	}
	return new_rtu_client_from_link(&SerialLink{
		port:  port
		delay: inter_frame_delay(port_config.baud_rate)
	}, unit_id)
}

// new_rtu_client_from_link builds an RTU client on an existing link.
fn new_rtu_client_from_link(link RtuLink, unit_id u8) !&RtuClient {
	return &RtuClient{
		unit_id: unit_id
		link:    link
	}
}

// set_timeout changes the timeout used by subsequent response reads.
pub fn (mut c RtuClient) set_timeout(timeout time.Duration) {
	c.link.set_timeout(timeout)
}

// close releases the serial port.
pub fn (mut c RtuClient) close() ! {
	c.link.close()!
}

// request sends one PDU and returns the response PDU without its function
// code. Unit id 0 broadcasts: the frame is sent and no response is awaited.
fn (mut c RtuClient) request(pdu []u8) ![]u8 {
	validate_request_pdu(pdu)!
	if c.unit_id == 0 && pdu[0] in [fc_read_coils, fc_read_discrete_inputs, fc_read_holding_registers,
		fc_read_input_registers] {
		return error('modbus: broadcast reads are not supported')
	}
	c.link.write_frame(build_rtu_frame(c.unit_id, pdu))!
	if c.unit_id == 0 {
		return []u8{}
	}
	frame := c.link.read_frame()!
	unit, response_pdu := parse_rtu_frame(frame)!
	if unit != c.unit_id {
		return error('modbus: response unit ${unit} does not match the request unit ${c.unit_id}')
	}
	return response_data(pdu, response_pdu)
}

// validate_write_echo checks the address echoed by a write response. A
// broadcast has no response, so there is nothing to check.
fn (c &RtuClient) validate_write_echo(data []u8, address u16) ! {
	if c.unit_id == 0 {
		return
	}
	check_write_echo(data, address)!
}

// read_coils reads count coils starting at address (function 1).
pub fn (mut c RtuClient) read_coils(address u16, count int) ![]bool {
	if count < 1 || count > max_read_bits {
		return err_invalid_count
	}
	data := c.request(build_read_pdu(fc_read_coils, address, count))!
	return parse_bits_response(data, count)
}

// read_discrete_inputs reads count discrete inputs starting at address
// (function 2).
pub fn (mut c RtuClient) read_discrete_inputs(address u16, count int) ![]bool {
	if count < 1 || count > max_read_bits {
		return err_invalid_count
	}
	data := c.request(build_read_pdu(fc_read_discrete_inputs, address, count))!
	return parse_bits_response(data, count)
}

// read_holding_registers reads count holding registers starting at address
// (function 3).
pub fn (mut c RtuClient) read_holding_registers(address u16, count int) ![]u16 {
	if count < 1 || count > max_read_registers {
		return err_invalid_count
	}
	data := c.request(build_read_pdu(fc_read_holding_registers, address, count))!
	return parse_registers_response(data)
}

// read_input_registers reads count input registers starting at address
// (function 4).
pub fn (mut c RtuClient) read_input_registers(address u16, count int) ![]u16 {
	if count < 1 || count > max_read_registers {
		return err_invalid_count
	}
	data := c.request(build_read_pdu(fc_read_input_registers, address, count))!
	return parse_registers_response(data)
}

// write_single_register writes one holding register (function 6).
pub fn (mut c RtuClient) write_single_register(address u16, value u16) ! {
	mut pdu := []u8{cap: 5}
	pdu << fc_write_single_register
	pdu << u16_bytes(address)
	pdu << u16_bytes(value)
	data := c.request(pdu)!
	c.validate_write_echo(data, address)!
}

// write_multiple_registers writes values starting at address (function 16).
pub fn (mut c RtuClient) write_multiple_registers(address u16, values []u16) ! {
	if values.len < 1 || values.len > max_write_registers {
		return err_invalid_count
	}
	mut pdu := []u8{cap: 6 + values.len * 2}
	pdu << fc_write_multiple_registers
	pdu << u16_bytes(address)
	pdu << u16_bytes(u16(values.len))
	pdu << u8(values.len * 2)
	pdu << registers_to_bytes(values)
	data := c.request(pdu)!
	c.validate_write_echo(data, address)!
}

// write_single_coil writes one coil (function 5).
pub fn (mut c RtuClient) write_single_coil(address u16, value bool) ! {
	mut pdu := []u8{cap: 5}
	pdu << fc_write_single_coil
	pdu << u16_bytes(address)
	pdu << if value { u16_bytes(0xff00) } else { u16_bytes(0) }
	data := c.request(pdu)!
	c.validate_write_echo(data, address)!
}

// write_multiple_coils writes bits starting at address (function 15).
pub fn (mut c RtuClient) write_multiple_coils(address u16, bits []bool) ! {
	if bits.len < 1 || bits.len > max_write_bits {
		return err_invalid_count
	}
	packed := pack_bits(bits)
	mut pdu := []u8{cap: 6 + packed.len}
	pdu << fc_write_multiple_coils
	pdu << u16_bytes(address)
	pdu << u16_bytes(u16(bits.len))
	pdu << u8(packed.len)
	pdu << packed
	data := c.request(pdu)!
	c.validate_write_echo(data, address)!
}
