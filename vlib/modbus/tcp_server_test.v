module modbus

import net
import time

// This file drives every TcpServer.dispatch branch directly: each malformed
// request, each out-of-range count and each device failure must become the
// exception code the README documents (3 for requests, 4 for the device).

// TableDevice is an in-memory Device for the dispatch tests: reads are
// bounded by the tables and writes update them.
struct TableDevice {
mut:
	coils      []bool
	inputs     []bool
	holding    []u16
	input_regs []u16
}

fn (mut d TableDevice) read_coils(start u16, count int) ![]bool {
	if int(start) + count > d.coils.len {
		return error('address out of range')
	}
	return d.coils[start..start + count].clone()
}

fn (mut d TableDevice) read_discrete_inputs(start u16, count int) ![]bool {
	if int(start) + count > d.inputs.len {
		return error('address out of range')
	}
	return d.inputs[start..start + count].clone()
}

fn (mut d TableDevice) read_holding_registers(start u16, count int) ![]u16 {
	if int(start) + count > d.holding.len {
		return error('address out of range')
	}
	return d.holding[start..start + count].clone()
}

fn (mut d TableDevice) read_input_registers(start u16, count int) ![]u16 {
	if int(start) + count > d.input_regs.len {
		return error('address out of range')
	}
	return d.input_regs[start..start + count].clone()
}

fn (mut d TableDevice) write_coils(start u16, values []bool) ! {
	if int(start) + values.len > d.coils.len {
		return error('address out of range')
	}
	for i, value in values {
		d.coils[int(start) + i] = value
	}
}

fn (mut d TableDevice) write_registers(start u16, values []u16) ! {
	if int(start) + values.len > d.holding.len {
		return error('address out of range')
	}
	for i, value in values {
		d.holding[int(start) + i] = value
	}
}

// ShortDevice answers every read with fewer values than requested. A server
// must not forward that as a valid response.
struct ShortDevice {}

fn (mut d ShortDevice) read_coils(_ u16, _ int) ![]bool {
	return []bool{}
}

fn (mut d ShortDevice) read_discrete_inputs(_ u16, _ int) ![]bool {
	return []bool{}
}

fn (mut d ShortDevice) read_holding_registers(_ u16, _ int) ![]u16 {
	return []u16{}
}

fn (mut d ShortDevice) read_input_registers(_ u16, _ int) ![]u16 {
	return []u16{}
}

fn (mut d ShortDevice) write_coils(_ u16, _ []bool) ! {}

fn (mut d ShortDevice) write_registers(_ u16, _ []u16) ! {}

fn test_dispatch_read_coils() {
	device := &TableDevice{ coils: [true, false, true, true] }
	mut server := &TcpServer{ device: device }
	assert server.dispatch([u8(1), 0, 0, 0, 3]) == [u8(1), 1, 0b0000_0101]
	// The argument block must be exactly address + count.
	assert server.dispatch([u8(1), 0, 0, 0]) == exception_pdu(1, 3)
	// A zero count and a count above max_read_bits are illegal data values.
	assert server.dispatch([u8(1), 0, 0, 0, 0]) == exception_pdu(1, 3)
	assert server.dispatch([u8(1), 0, 0, 0x07, 0xD1]) == exception_pdu(1, 3)
	// The address is outside the device.
	assert server.dispatch([u8(1), 0, 4, 0, 1]) == exception_pdu(1, 4)
}

fn test_dispatch_read_discrete_inputs() {
	device := &TableDevice{ inputs: [false, true, true] }
	mut server := &TcpServer{ device: device }
	assert server.dispatch([u8(2), 0, 0, 0, 2]) == [u8(2), 1, 0b0000_0010]
	assert server.dispatch([u8(2), 0, 0]) == exception_pdu(2, 3)
	assert server.dispatch([u8(2), 0, 0, 0, 0]) == exception_pdu(2, 3)
	assert server.dispatch([u8(2), 0, 0, 0x07, 0xD1]) == exception_pdu(2, 3)
	assert server.dispatch([u8(2), 0, 3, 0, 1]) == exception_pdu(2, 4)
}

fn test_dispatch_read_holding_registers() {
	device := &TableDevice{ holding: [u16(0x1234), 0xABCD] }
	mut server := &TcpServer{ device: device }
	assert server.dispatch([u8(3), 0, 0, 0, 2]) == [u8(3), 4, 0x12, 0x34, 0xAB, 0xCD]
	assert server.dispatch([u8(3), 0]) == exception_pdu(3, 3)
	assert server.dispatch([u8(3), 0, 0, 0, 0]) == exception_pdu(3, 3)
	assert server.dispatch([u8(3), 0, 0, 0, 126]) == exception_pdu(3, 3)
	assert server.dispatch([u8(3), 0, 2, 0, 1]) == exception_pdu(3, 4)
}

fn test_dispatch_read_input_registers() {
	device := &TableDevice{ input_regs: [u16(7), 8] }
	mut server := &TcpServer{ device: device }
	assert server.dispatch([u8(4), 0, 1, 0, 1]) == [u8(4), 2, 0, 8]
	assert server.dispatch([u8(4), 0]) == exception_pdu(4, 3)
	assert server.dispatch([u8(4), 0, 0, 0, 0]) == exception_pdu(4, 3)
	assert server.dispatch([u8(4), 0, 0, 0, 126]) == exception_pdu(4, 3)
	assert server.dispatch([u8(4), 0, 2, 0, 1]) == exception_pdu(4, 4)
}

fn test_dispatch_rejects_short_device_reads() {
	device := &ShortDevice{}
	mut server := &TcpServer{ device: device }
	assert server.dispatch([u8(1), 0, 0, 0, 1]) == exception_pdu(1, 4)
	assert server.dispatch([u8(2), 0, 0, 0, 1]) == exception_pdu(2, 4)
	assert server.dispatch([u8(3), 0, 0, 0, 1]) == exception_pdu(3, 4)
	assert server.dispatch([u8(4), 0, 0, 0, 1]) == exception_pdu(4, 4)
}

fn test_dispatch_write_single_coil() {
	device := &TableDevice{ coils: [false, false] }
	mut server := &TcpServer{ device: device }
	// The response echoes the request exactly.
	assert server.dispatch([u8(5), 0, 0, 0xFF, 0x00]) == [u8(5), 0, 0, 0xFF, 0x00]
	assert device.coils[0]
	assert server.dispatch([u8(5), 0, 1, 0, 0]) == [u8(5), 0, 1, 0, 0]
	assert !device.coils[1]
	// Only 0x0000 and 0xFF00 are valid coil values.
	assert server.dispatch([u8(5), 0, 0, 0xFF, 0xFF]) == exception_pdu(5, 3)
	assert server.dispatch([u8(5), 0, 0, 0x12, 0x34]) == exception_pdu(5, 3)
	assert server.dispatch([u8(5), 0]) == exception_pdu(5, 3)
	// An out-of-range address makes the device fail the write.
	assert server.dispatch([u8(5), 0, 2, 0xFF, 0x00]) == exception_pdu(5, 4)
}

fn test_dispatch_write_single_register() {
	device := &TableDevice{ holding: [u16(0), 0] }
	mut server := &TcpServer{ device: device }
	assert server.dispatch([u8(6), 0, 1, 0, 99]) == [u8(6), 0, 1, 0, 99]
	assert device.holding[1] == 99
	assert server.dispatch([u8(6), 0]) == exception_pdu(6, 3)
	assert server.dispatch([u8(6), 0, 2, 0, 1]) == exception_pdu(6, 4)
}

fn test_dispatch_write_multiple_coils() {
	device := &TableDevice{ coils: []bool{len: 4} }
	mut server := &TcpServer{ device: device }
	// Three coils in one byte: true, false, true.
	assert server.dispatch([u8(15), 0, 0, 0, 3, 1, 0b0000_0101]) == [u8(15), 0, 0, 0, 3]
	assert device.coils == [true, false, true, false]
	// Incomplete argument block.
	assert server.dispatch([u8(15), 0, 0, 0, 1]) == exception_pdu(15, 3)
	assert server.dispatch([u8(15), 0, 0, 0, 0, 0]) == exception_pdu(15, 3)
	// The byte count must match the bit count.
	assert server.dispatch([u8(15), 0, 0, 0, 3, 2, 0, 0]) == exception_pdu(15, 3)
	// A trailing data byte is rejected.
	assert server.dispatch([u8(15), 0, 0, 0, 1, 1, 1, 0]) == exception_pdu(15, 3)
	// An out-of-range address makes the device fail the write.
	assert server.dispatch([u8(15), 0, 4, 0, 1, 1, 1]) == exception_pdu(15, 4)
}

fn test_dispatch_write_multiple_registers() {
	device := &TableDevice{ holding: []u16{len: 3} }
	mut server := &TcpServer{ device: device }
	assert server.dispatch([u8(16), 0, 0, 0, 2, 4, 0x12, 0x34, 0xAB, 0xCD]) == [
		u8(16),
		0,
		0,
		0,
		2,
	]
	assert device.holding == [u16(0x1234), 0xABCD, 0]
	assert server.dispatch([u8(16), 0, 0, 0, 1]) == exception_pdu(16, 3)
	assert server.dispatch([u8(16), 0, 0, 0, 0, 0]) == exception_pdu(16, 3)
	// The byte count must be twice the register count.
	assert server.dispatch([u8(16), 0, 0, 0, 2, 2, 0, 1]) == exception_pdu(16, 3)
	// A trailing register is rejected.
	assert server.dispatch([u8(16), 0, 0, 0, 1, 2, 0, 1, 0, 2]) == exception_pdu(16, 3)
	// An out-of-range address makes the device fail the write.
	assert server.dispatch([u8(16), 0, 3, 0, 1, 2, 0, 1]) == exception_pdu(16, 4)
}

fn test_dispatch_unknown_function() {
	device := &TableDevice{}
	mut server := &TcpServer{ device: device }
	assert server.dispatch([u8(99), 1, 2]) == exception_pdu(99, 1)
	// A bare unknown function code also gets exception 1.
	assert server.dispatch([u8(0)]) == exception_pdu(0, 1)
}

// FakeConn is an in-memory net.Connection: reads consume input, writes append
// to output. Running out of input returns an error, which ends a server loop.
struct FakeConn {
mut:
	input  []u8
	output []u8
}

fn (f FakeConn) addr() !net.Addr {
	return error('fake conn: no address')
}

fn (f FakeConn) peer_addr() !net.Addr {
	return error('fake conn: no peer address')
}

fn (mut f FakeConn) read(mut buf []u8) !int {
	if f.input.len == 0 {
		return error('fake conn: end of input')
	}
	n := if buf.len < f.input.len { buf.len } else { f.input.len }
	for i in 0 .. n {
		buf[i] = f.input[i]
	}
	f.input = f.input[n..]
	return n
}

fn (mut f FakeConn) write(data []u8) !int {
	f.output << data
	return data.len
}

fn (mut f FakeConn) close() ! {}

fn test_handle_connection_serves_one_request() {
	mut conn := &FakeConn{
		input: [u8(0), 1, 0, 0, 0, 6, 1, 3, 0, 0, 0, 1]
	}
	device := &TableDevice{ holding: [u16(42)] }
	mut server := &TcpServer{ device: device }
	server.handle_connection(mut conn) or {
		assert err.msg().contains('end of input'), err.msg()
	}
	assert conn.output == [u8(0), 1, 0, 0, 0, 5, 1, 3, 2, 0, 42]
}

fn test_handle_connection_rejects_bad_frames() {
	// A non-zero MBAP protocol id is not Modbus.
	mut bad_protocol := &FakeConn{
		input: [u8(0), 1, 0, 1, 0, 2, 1, 3]
	}
	mut server := &TcpServer{ device: &TableDevice{} }
	mut rejected := false
	server.handle_connection(mut bad_protocol) or {
		rejected = true
		assert err.msg().contains('protocol identifier'), err.msg()
	}
	assert rejected
	// An MBAP length above the Modbus PDU limit is rejected before reading.
	mut oversized := &FakeConn{
		input: [u8(0), 1, 0, 0, 0, 255, 1]
	}
	server.handle_connection(mut oversized) or {
		assert err.msg().contains('invalid MBAP length'), err.msg()
	}
	assert oversized.output.len == 0
}

// run_until_stopped serves until stop closes the listener, then reports.
fn run_until_stopped(mut server TcpServer, done chan bool) {
	server.serve() or {}
	done <- true
}

fn test_serve_returns_after_stop() {
	mut server := new_tcp_server('127.0.0.1:0', &TableDevice{}) or { panic(err) }
	done := chan bool{cap: 1}
	spawn run_until_stopped(mut server, done)
	time.sleep(50 * time.millisecond)
	server.stop()
	select {
		_ := <-done {
		}
		5 * time.second {
			assert false, 'serve did not return after stop'
		}
	}
}
