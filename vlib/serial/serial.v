// serial provides cross-platform access to serial ports (UART/COM devices).
//
// The platform-independent API lives here; the actual port handling is
// implemented for Windows in serial_windows.c.v and for POSIX systems in
// serial_nix.c.v.
module serial

import time

// Parity is the parity bit setting of a serial port.
pub enum Parity {
	none
	odd
	even
	mark
	space
}

// StopBits is the number of stop bits a serial port sends after every character.
pub enum StopBits {
	one
	two
}

// FlowControl selects how a serial port throttles the data it sends.
pub enum FlowControl {
	none
	hardware
	software
}

// PortConfig configures a serial port when it is opened.
// Every field has a default, so `serial.open(path)` and
// `serial.open(path, baud_rate: 115200)` both work.
@[params]
pub struct PortConfig {
pub mut:
	// baud_rate is the line speed in bits per second.
	baud_rate int = 9600
	// data_bits is the number of data bits per character, from 5 to 8.
	data_bits    int         = 8
	parity       Parity      = .none
	stop_bits    StopBits    = .one
	flow_control FlowControl = .none
	// read_timeout limits how long one read waits for data.
	// Zero waits for the read to complete (see the platform notes in the README).
	read_timeout time.Duration
}

// validate_config checks the settings that do not depend on the platform.
fn validate_config(config PortConfig) ! {
	if config.baud_rate <= 0 {
		return error('serial: baud_rate must be positive, got ${config.baud_rate}')
	}
	if config.data_bits < 5 || config.data_bits > 8 {
		return error('serial: data_bits must be between 5 and 8, got ${config.data_bits}')
	}
}

// duration_to_millis converts a duration to milliseconds, rounding up.
// Non-positive durations become 0; the result is clamped to the largest finite Windows timeout.
fn duration_to_millis(d time.Duration) u32 {
	if d <= 0 {
		return 0
	}
	ms := (i64(d) - 1) / i64(time.millisecond) + 1
	if ms > i64(0xFFFFFFFE) {
		return u32(0xFFFFFFFE)
	}
	return u32(ms)
}

// duration_to_deciseconds converts a duration to termios VTIME units (100 ms).
// A positive duration is rounded up, so a short timeout does not become 0,
// and the result is clamped to the range of u8.
fn duration_to_deciseconds(d time.Duration) u8 {
	ms := i64(duration_to_millis(d))
	if ms == 0 {
		return 0
	}
	mut ds := (ms + 99) / 100
	if ds > 255 {
		ds = 255
	}
	return u8(ds)
}
