module modbus

import time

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
