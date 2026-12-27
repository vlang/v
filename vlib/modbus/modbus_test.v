module modbus

import time
import net

// MemoryDevice is an in-memory Modbus datastore used by the tests.
struct MemoryDevice {
mut:
	coils      []bool
	inputs     []bool
	holding    []u16
	input_regs []u16
}

fn (mut d MemoryDevice) read_coils(start u16, count int) ![]bool {
	if int(start) + count > d.coils.len {
		return error('address out of range')
	}
	return d.coils[start..start + count].clone()
}

fn (mut d MemoryDevice) read_discrete_inputs(start u16, count int) ![]bool {
	if int(start) + count > d.inputs.len {
		return error('address out of range')
	}
	return d.inputs[start..start + count].clone()
}

fn (mut d MemoryDevice) read_holding_registers(start u16, count int) ![]u16 {
	if int(start) + count > d.holding.len {
		return error('address out of range')
	}
	return d.holding[start..start + count].clone()
}

fn (mut d MemoryDevice) read_input_registers(start u16, count int) ![]u16 {
	if int(start) + count > d.input_regs.len {
		return error('address out of range')
	}
	return d.input_regs[start..start + count].clone()
}

fn (mut d MemoryDevice) write_coils(start u16, values []bool) ! {
	if int(start) + values.len > d.coils.len {
		return error('address out of range')
	}
	for i, value in values {
		d.coils[int(start) + i] = value
	}
}

fn (mut d MemoryDevice) write_registers(start u16, values []u16) ! {
	if int(start) + values.len > d.holding.len {
		return error('address out of range')
	}
	for i, value in values {
		d.holding[int(start) + i] = value
	}
}

fn test_bit_packing() {
	bits := [true, false, true, true, false, false, true, false, true]
	packed := pack_bits(bits)
	assert packed == [u8(0b0100_1101), 0b0000_0001]
	assert unpack_bits(packed, bits.len) == bits
}

fn test_mbap_roundtrip() {
	frame := build_mbap(0x1234, 7, [u8(3), 0, 0, 0, 2])
	header := parse_mbap(frame) or { panic(err) }
	assert header.transaction == 0x1234
	assert header.protocol == 0
	assert header.length == 6
	assert header.unit == 7
	if _ := parse_mbap([u8(1), 2]) {
		assert false, 'short MBAP parsed'
	}
}

fn run_server(mut server TcpServer) {
	server.serve() or {}
}

fn test_client_server_roundtrip() ! {
	device := &MemoryDevice{
		coils:      [true, false, true, false, false]
		inputs:     [false, true]
		holding:    [u16(10), 20, 30]
		input_regs: [u16(11), 22]
	}
	mut server := new_tcp_server('127.0.0.1:0', device)!
	port := server.local_addr()!.str().all_after_last(':').int()
	spawn run_server(mut server)
	mut client := new_tcp_client('127.0.0.1:${port}', 1)!
	client.set_timeout(2 * time.second)
	defer {
		client.close() or {}
		server.stop()
	}

	assert client.read_holding_registers(0, 3)! == [u16(10), 20, 30]
	assert client.read_input_registers(0, 2)! == [u16(11), 22]
	assert client.read_coils(0, 3)! == [true, false, true]
	assert client.read_discrete_inputs(0, 2)! == [false, true]

	client.write_single_register(1, 99)!
	assert client.read_holding_registers(1, 1)! == [u16(99)]

	client.write_multiple_registers(0, [u16(1), 2])!
	assert client.read_holding_registers(0, 2)! == [u16(1), 2]

	client.write_single_coil(0, false)!
	assert client.read_coils(0, 1)! == [false]

	client.write_multiple_coils(0, [false, true, true, false, true])!
	assert client.read_coils(0, 5)! == [false, true, true, false, true]

	// A device error becomes exception 4 (server device failure).
	client.read_holding_registers(100, 1) or {
		assert err.msg().contains('server device failure'), err.msg()
		return
	}
	assert false, 'out-of-range read succeeded'
}

fn test_unknown_function_is_rejected() ! {
	device := &MemoryDevice{
		holding: [u16(1)]
	}
	mut server := new_tcp_server('127.0.0.1:0', device)!
	port := server.local_addr()!.str().all_after_last(':').int()
	spawn run_server(mut server)
	mut client := new_tcp_client('127.0.0.1:${port}', 1)!
	defer {
		client.close() or {}
		server.stop()
	}
	client.request([u8(99)]) or {
		assert err.msg().contains('illegal function'), err.msg()
		return
	}
	assert false, 'unknown function succeeded'
}

fn test_incomplete_coil_write_does_not_change_device() ! {
	device := &MemoryDevice{ coils: []bool{len: 9, init: true} }
	mut server := new_tcp_server('127.0.0.1:0', device)!
	defer { server.stop() }
	assert server.dispatch([u8(15), 0, 0, 0, 9, 1, 0]) == exception_pdu(15, 3)
	assert device.coils.all(it)
	assert server.dispatch([u8(5), 0, 0, 0, 0, 1]) == exception_pdu(5, 3)
	assert device.coils[0]
}

fn test_client_checks_response_sizes_and_write_echoes() ! {
	if _ := parse_mbap([u8(0), 1, 0, 0, 0, 255, 1]) {
		assert false, 'oversized PDU accepted'
	}
	read := [u8(3), 0, 0, 0, 2]
	validate_response(read, [u8(4), 0, 1, 0, 2])!
	if _ := validate_response(read, [u8(2), 0, 1]) {
		assert false, 'missing register accepted'
	}
	if _ := validate_response([u8(6), 0, 1, 0, 2], [u8(0), 1, 0, 3]) {
		assert false, 'different register value accepted'
	}
}

// FakeLink is an in-memory RtuLink: it records written frames and returns
// queued responses, so the whole request/response path can run without serial
// hardware.
struct FakeLink {
mut:
	written   [][]u8
	responses [][]u8
	timeouts  []time.Duration
	closed    bool
}

fn (mut f FakeLink) write_frame(frame []u8) ! {
	f.written << frame.clone()
}

fn (mut f FakeLink) read_frame() ![]u8 {
	if f.responses.len == 0 {
		return error('fake link: no response queued')
	}
	response := f.responses[0]
	f.responses = f.responses[1..]
	return response
}

fn (mut f FakeLink) set_timeout(timeout time.Duration) {
	f.timeouts << timeout
}

fn (mut f FakeLink) close() ! {
	f.closed = true
}

fn test_rtu_crc16() {
	// The standard check value of CRC-16/MODBUS (init 0xFFFF). 0xBB3D is the
	// same polynomial with init 0, i.e. CRC-16/ARC, not Modbus.
	assert crc16('123456789'.bytes()) == u16(0x4B37)
	assert crc16([]u8{}) == u16(0xFFFF)
	// A published frame: 01 03 00 00 00 01 carries the CRC bytes 84 0A.
	frame := [u8(0x01), 0x03, 0x00, 0x00, 0x00, 0x01]
	crc := crc16(frame)
	assert crc == u16(0x0A84)
	assert [u8(crc & 0xff), u8(crc >> 8)] == [u8(0x84), u8(0x0A)]
}

fn test_rtu_frame_roundtrip() {
	pdu := [u8(0x03), 0x00, 0x00, 0x00, 0x02]
	frame := build_rtu_frame(7, pdu)
	assert frame.len == pdu.len + 3
	assert frame[0] == 7
	assert frame[1..1 + pdu.len] == pdu
	crc := crc16(frame[..frame.len - 2])
	assert frame[frame.len - 2] == u8(crc & 0xff)
	assert frame[frame.len - 1] == u8(crc >> 8)
	unit, parsed := parse_rtu_frame(frame)!
	assert unit == 7
	assert parsed == pdu
}

fn test_rtu_frame_rejects_bad_frames() {
	frame := build_rtu_frame(1, [u8(3), 0x00, 0x00, 0x00, 0x01])
	mut corrupted := frame.clone()
	corrupted[corrupted.len - 1] ^= 0xFF
	unit, _ := parse_rtu_frame(corrupted) or {
		assert err.msg().contains('CRC'), err.msg()
		return
	}
	assert false, 'corrupted CRC was accepted for unit ${unit}'
}

fn test_rtu_frame_rejects_bad_lengths() {
	assert rtu_parse_fails([u8(1), 2, 3])
	assert rtu_parse_fails([]u8{len: max_rtu_adu + 1})
}

// rtu_parse_fails reports whether parse_rtu_frame rejects frame.
fn rtu_parse_fails(frame []u8) bool {
	parse_rtu_frame(frame) or { return true }
	return false
}

fn test_inter_frame_delay() {
	assert inter_frame_delay(9600) == 4011 * time.microsecond
	assert inter_frame_delay(19200) == 2006 * time.microsecond
	// Above 19200 baud the Modbus serial line specification fixes the delay.
	assert inter_frame_delay(115200) == 1750 * time.microsecond
	assert inter_frame_delay(0) == 0
	assert inter_frame_delay(-1) == 0
}

fn test_rtu_client_reads_and_writes() ! {
	mut fake := &FakeLink{}
	mut client := new_rtu_client_from_link(fake, 7)!

	fake.responses << build_rtu_frame(7, [u8(3), 0x04, 0x00, 0x0A, 0x00, 0x0B])
	assert client.read_holding_registers(0, 2)! == [u16(10), 11]
	assert fake.written[0] == build_rtu_frame(7, [u8(3), 0x00, 0x00, 0x00, 0x02])

	fake.responses << build_rtu_frame(7, [u8(1), 0x01, 0x05])
	assert client.read_coils(0, 3)! == [true, false, true]
	assert fake.written[1] == build_rtu_frame(7, [u8(1), 0x00, 0x00, 0x00, 0x03])

	fake.responses << build_rtu_frame(7, [u8(6), 0x00, 0x01, 0x00, 0x63])
	client.write_single_register(1, 99)!
	assert fake.written[2] == build_rtu_frame(7, [u8(6), 0x00, 0x01, 0x00, 0x63])

	fake.responses << build_rtu_frame(7, [u8(15), 0x00, 0x02, 0x00, 0x02])
	client.write_multiple_coils(2, [true, false])!
	assert fake.written[3] == build_rtu_frame(7, [u8(15), 0x00, 0x02, 0x00, 0x02, 0x01, 0x01])
}

fn test_rtu_client_exception_response() ! {
	mut fake := &FakeLink{}
	mut client := new_rtu_client_from_link(fake, 7)!
	fake.responses << build_rtu_frame(7, [u8(0x83), 0x02])
	client.read_holding_registers(0, 1) or {
		assert err.msg().contains('illegal data address'), err.msg()
		return
	}
	assert false, 'exception response was accepted'
}

fn test_rtu_client_rejects_other_unit() ! {
	mut fake := &FakeLink{}
	mut client := new_rtu_client_from_link(fake, 7)!
	fake.responses << build_rtu_frame(9, [u8(3), 0x02, 0x00, 0x01])
	client.read_holding_registers(0, 1) or {
		assert err.msg().contains('unit'), err.msg()
		return
	}
	assert false, 'response from another unit was accepted'
}

fn test_rtu_broadcast_does_not_wait() ! {
	mut fake := &FakeLink{}
	mut client := new_rtu_client_from_link(fake, 0)!
	client.write_single_register(1, 5)!
	// No response is queued: a read here would fail.
	assert fake.written == [build_rtu_frame(0, [u8(6), 0x00, 0x01, 0x00, 0x05])]
}

fn test_rtu_client_timeout_and_close() ! {
	mut fake := &FakeLink{}
	mut client := new_rtu_client_from_link(fake, 1)!
	client.set_timeout(250 * time.millisecond)
	assert fake.timeouts == [250 * time.millisecond]
	client.close()!
	assert fake.closed
}

fn test_rtu_broadcast_read_never_writes() ! {
	mut fake := &FakeLink{}
	mut client := new_rtu_client_from_link(fake, 0)!
	client.read_holding_registers(1, 1) or {
		assert err.msg().contains('broadcast')
		assert fake.written.len == 0
		return
	}
	assert false
}

fn test_rtu_rejects_wrong_register_count() ! {
	mut fake := &FakeLink{}
	mut client := new_rtu_client_from_link(fake, 7)!
	fake.responses << build_rtu_frame(7, [u8(3), 2, 0, 10])
	client.read_holding_registers(0, 2) or {
		assert err.msg().contains('byte count')
		return
	}
	assert false, 'one register returned for two requested'
}

fn test_rtu_rejects_wrong_bit_count() ! {
	mut fake := &FakeLink{}
	mut client := new_rtu_client_from_link(fake, 7)!
	fake.responses << build_rtu_frame(7, [u8(2), 1, 5])
	client.read_discrete_inputs(0, 9) or {
		assert err.msg().contains('byte count')
		return
	}
	assert false, 'one byte returned for nine bits requested'
}

fn test_rtu_rejects_wrong_write_value() ! {
	mut fake := &FakeLink{}
	mut client := new_rtu_client_from_link(fake, 7)!
	fake.responses << build_rtu_frame(7, [u8(6), 0, 1, 0, 21])
	client.write_single_register(1, 25) or {
		assert err.msg().contains('write echo')
		return
	}
	assert false, 'different value accepted'
}

fn test_rtu_rejects_wrong_write_quantity() ! {
	mut fake := &FakeLink{}
	mut client := new_rtu_client_from_link(fake, 7)!
	fake.responses << build_rtu_frame(7, [u8(16), 0, 1, 0, 1])
	client.write_multiple_registers(1, [u16(25), 26]) or {
		assert err.msg().contains('write echo')
		return
	}
	assert false, 'different quantity accepted'
}

fn test_tcp_client_reconnects_after_partial_header_timeout() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	listener.set_accept_timeout(5 * time.second)
	port := listener.addr()!.port()!
	server := spawn fn (mut listener net.TcpListener) ! {
		mut first := listener.accept()!
		defer { first.close() or {} }
		first.set_read_timeout(5 * time.second)
		read_exact(mut first, 12)!
		first.write([u8(0), 1])!
		mut next := listener.accept()!
		defer { next.close() or {} }
		next.set_read_timeout(5 * time.second)
		req := read_exact(mut next, 12)!
		assert req[1] == 2
		assert req[9] == 20
		next.write(build_mbap(2, 1, [u8(3), 2, 0, 42]))!
	}(mut listener)
	mut client := new_tcp_client('127.0.0.1:${port}', 1)!
	defer { client.close() or {} }
	client.set_timeout(250 * time.millisecond)
	if _ := client.read_holding_registers(10, 1) {
		assert false
	}
	client.set_timeout(2 * time.second)
	assert client.read_holding_registers(20, 1)! == [u16(42)]
	server.wait()!
}
