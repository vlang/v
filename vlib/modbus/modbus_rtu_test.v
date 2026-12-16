module modbus

import time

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
