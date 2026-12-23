module modbus

import serial
import time

// This file covers the RTU client operations and argument checks that
// modbus_test.v does not exercise, using an in-memory link.

// ScriptedLink is an RtuLink that records written frames and returns queued
// responses, so the request/response path runs without serial hardware.
struct ScriptedLink {
mut:
	written   [][]u8
	responses [][]u8
}

fn (mut l ScriptedLink) write_frame(frame []u8) ! {
	l.written << frame.clone()
}

fn (mut l ScriptedLink) read_frame() ![]u8 {
	if l.responses.len == 0 {
		return error('scripted link: no response queued')
	}
	response := l.responses[0]
	l.responses = l.responses[1..]
	return response
}

fn (mut l ScriptedLink) set_timeout(_ time.Duration) {}

fn (mut l ScriptedLink) close() ! {}

fn test_rtu_client_reads_input_registers() ! {
	mut link := &ScriptedLink{}
	mut client := new_rtu_client_from_link(link, 7)!
	link.responses << build_rtu_frame(7, [u8(4), 2, 0, 11])
	assert client.read_input_registers(2, 1)! == [u16(11)]
	// Pinned request: unit 7, function 4, address 2, count 1, CRC 0x90 0x6C.
	assert link.written[0] == [u8(7), 4, 0, 2, 0, 1, 0x90, 0x6C]
}

fn test_rtu_client_writes_single_coil() ! {
	mut link := &ScriptedLink{}
	mut client := new_rtu_client_from_link(link, 7)!
	link.responses << build_rtu_frame(7, [u8(5), 0, 1, 0xFF, 0])
	client.write_single_coil(1, true)!
	// Pinned request: coil on is 0xFF00, CRC 0xDD 0x9C.
	assert link.written[0] == [u8(7), 5, 0, 1, 0xFF, 0, 0xDD, 0x9C]
	link.responses << build_rtu_frame(7, [u8(5), 0, 1, 0, 0])
	client.write_single_coil(1, false)!
	// Coil off is 0x0000, CRC 0x9C 0x6C.
	assert link.written[1] == [u8(7), 5, 0, 1, 0, 0, 0x9C, 0x6C]
}

fn test_rtu_client_rejects_out_of_range_counts() ! {
	mut link := &ScriptedLink{}
	mut client := new_rtu_client_from_link(link, 1)!
	mut rejected := 0
	client.read_coils(0, 0) or {
		rejected++
		assert err.msg() == err_invalid_count.msg(), err.msg()
	}
	client.read_coils(0, max_read_bits + 1) or {
		rejected++
		assert err.msg() == err_invalid_count.msg(), err.msg()
	}
	client.read_discrete_inputs(0, 0) or {
		rejected++
		assert err.msg() == err_invalid_count.msg(), err.msg()
	}
	client.read_holding_registers(0, 0) or {
		rejected++
		assert err.msg() == err_invalid_count.msg(), err.msg()
	}
	client.read_input_registers(0, max_read_registers + 1) or {
		rejected++
		assert err.msg() == err_invalid_count.msg(), err.msg()
	}
	client.write_multiple_registers(0, []u16{}) or {
		rejected++
		assert err.msg() == err_invalid_count.msg(), err.msg()
	}
	client.write_multiple_coils(0, []bool{}) or {
		rejected++
		assert err.msg() == err_invalid_count.msg(), err.msg()
	}
	assert rejected == 7
	// None of the rejected requests reached the link.
	assert link.written.len == 0
}

fn test_rtu_client_open_failure_is_an_error() {
	config := serial.PortConfig{
		baud_rate: 9600
		data_bits: 8
	}
	if _ := new_rtu_client('v-modbus-no-such-port', config, 1) {
		assert false, 'opened a nonexistent serial port'
	} else {
		assert err.msg().contains('serial'), err.msg()
	}
}
