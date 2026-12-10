module modbus

import time

// max_rtu_adu is the largest RTU frame: unit id + PDU + CRC.
pub const max_rtu_adu = 256

// rtu_bits_per_char is the number of bits one Modbus character occupies:
// one start bit, eight data bits, one parity bit and one stop bit. Frames
// without parity use a second stop bit, so this count holds either way.
const rtu_bits_per_char = 11

// rtu_fixed_delay_baud is the baud rate above which the Modbus serial line
// specification fixes the inter-frame delay instead of computing it.
const rtu_fixed_delay_baud = 19200

// rtu_fixed_delay is the inter-frame delay used above rtu_fixed_delay_baud.
const rtu_fixed_delay = 1750 * time.microsecond

// crc16 returns the Modbus CRC-16 of data: the reflected polynomial 0xA001
// (0x8005 reversed), initial value 0xFFFF. The CRC is transmitted low byte
// first by build_rtu_frame.
pub fn crc16(data []u8) u16 {
	mut crc := u16(0xFFFF)
	for b in data {
		crc ^= u16(b)
		for _ in 0 .. 8 {
			if crc & 1 != 0 {
				crc = (crc >> 1) ^ u16(0xA001)
			} else {
				crc >>= 1
			}
		}
	}
	return crc
}

// build_rtu_frame wraps unit and pdu in an RTU ADU: unit id, PDU, then the
// CRC16 transmitted low byte first.
pub fn build_rtu_frame(unit u8, pdu []u8) []u8 {
	mut frame := []u8{cap: pdu.len + 3}
	frame << unit
	frame << pdu
	crc := crc16(frame)
	frame << u8(crc & 0xff)
	frame << u8(crc >> 8)
	return frame
}

// parse_rtu_frame validates an RTU ADU and splits it into its unit id and PDU.
pub fn parse_rtu_frame(frame []u8) !(u8, []u8) {
	if frame.len < 4 {
		return err_short_frame
	}
	if frame.len > max_rtu_adu {
		return error('modbus: RTU frame is longer than ${max_rtu_adu} bytes')
	}
	expected := crc16(frame[..frame.len - 2])
	received := u16(frame[frame.len - 2]) | (u16(frame[frame.len - 1]) << 8)
	if received != expected {
		return error('modbus: RTU CRC mismatch')
	}
	return frame[0], frame[1..frame.len - 2]
}

// inter_frame_delay returns the minimum silence between two RTU frames: 3.5
// character times, rounded up to whole microseconds. Following the Modbus
// serial line specification, baud rates above 19200 use a fixed 1750 us
// instead of the smaller computed value. A non-positive rate returns 0.
pub fn inter_frame_delay(baud_rate int) time.Duration {
	if baud_rate <= 0 {
		return 0
	}
	if baud_rate > rtu_fixed_delay_baud {
		return rtu_fixed_delay
	}
	// 3.5 characters of rtu_bits_per_char bits, in microseconds, rounded up.
	micros := (7 * rtu_bits_per_char * 1_000_000 + 2 * baud_rate - 1) / (2 * baud_rate)
	return time.Duration(micros) * time.microsecond
}
