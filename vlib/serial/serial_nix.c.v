// serial implementation for POSIX systems, using termios.
module serial

import os
import term.termios
import time

#include <termios.h>
#include <fcntl.h>
#include <unistd.h>

fn C.cfsetispeed(t voidptr, speed u64) int

fn C.cfsetospeed(t voidptr, speed u64) int

fn C.tcdrain(fd int) int
fn C.tcflush(fd int, queue int) int

fn C.fcntl(fd int, cmd int, arg int) int

// macOS spells hardware flow control as two separate flags.
$if darwin {
	const hw_flow_flags = int(C.CCTS_OFLOW) | int(C.CRTS_IFLOW)
} $else {
	const hw_flow_flags = int(C.CRTSCTS)
}

// Port is an open serial port.
pub struct Port {
mut:
	file   os.File
	fd     int
	config PortConfig
}

// baud_to_speed maps a baud rate to the matching termios speed constant.
fn baud_to_speed(baud int) !u64 {
	match baud {
		110 {
			return u64(C.B110)
		}
		300 {
			return u64(C.B300)
		}
		600 {
			return u64(C.B600)
		}
		1200 {
			return u64(C.B1200)
		}
		2400 {
			return u64(C.B2400)
		}
		4800 {
			return u64(C.B4800)
		}
		9600 {
			return u64(C.B9600)
		}
		19200 {
			return u64(C.B19200)
		}
		38400 {
			return u64(C.B38400)
		}
		57600 {
			return u64(C.B57600)
		}
		115200 {
			return u64(C.B115200)
		}
		230400 {
			return u64(C.B230400)
		}
		else {
			return error('serial: unsupported baud rate ${baud}')
		}
	}
}

// make_raw puts the terminal settings into raw mode, with no echo, no line
// editing and no character translation.
fn make_raw(mut t termios.Termios) {
	t.c_iflag &= termios.invert(termios.flag(int(C.IGNBRK) | int(C.BRKINT) | int(C.PARMRK) |
		int(C.ISTRIP) | int(C.INLCR) | int(C.IGNCR) | int(C.ICRNL)))
	t.c_oflag &= termios.invert(termios.flag(int(C.OPOST)))
	t.c_lflag &= termios.invert(termios.flag(int(C.ECHO) | int(C.ECHONL) | int(C.ICANON) |
		int(C.ISIG) | int(C.IEXTEN)))
	t.c_cflag &= termios.invert(termios.flag(int(C.CSIZE) | int(C.PARENB) | int(C.CSTOPB)))
	t.c_cflag |= termios.flag(int(C.CLOCAL) | int(C.CREAD))
}

// apply_data_bits sets the character size.
fn apply_data_bits(mut t termios.Termios, bits int) {
	t.c_cflag &= termios.invert(termios.flag(int(C.CSIZE)))
	match bits {
		5 {
			t.c_cflag |= termios.flag(C.CS5)
		}
		6 {
			t.c_cflag |= termios.flag(C.CS6)
		}
		7 {
			t.c_cflag |= termios.flag(C.CS7)
		}
		else {
			t.c_cflag |= termios.flag(C.CS8)
		}
	}
}

// apply_parity sets the parity mode. termios has no portable mark/space
// parity, so those are rejected.
fn apply_parity(mut t termios.Termios, parity Parity) ! {
	t.c_cflag &= termios.invert(termios.flag(int(C.PARENB) | int(C.PARODD)))
	match parity {
		.none {}
		.odd {
			t.c_cflag |= termios.flag(int(C.PARENB) | int(C.PARODD))
		}
		.even {
			t.c_cflag |= termios.flag(C.PARENB)
		}
		.mark, .space {
			return error('serial: ${parity} parity is not supported on POSIX platforms')
		}
	}
}

// apply_stop_bits sets the number of stop bits.
fn apply_stop_bits(mut t termios.Termios, stop StopBits) {
	t.c_cflag &= termios.invert(termios.flag(int(C.CSTOPB)))
	if stop == .two {
		t.c_cflag |= termios.flag(C.CSTOPB)
	}
}

// apply_flow_control enables hardware (RTS/CTS) or software (XON/XOFF) flow
// control, clearing both first.
fn apply_flow_control(mut t termios.Termios, flow FlowControl) {
	t.c_cflag &= termios.invert(termios.flag(hw_flow_flags))
	t.c_iflag &= termios.invert(termios.flag(int(C.IXON) | int(C.IXOFF) | int(C.IXANY)))
	match flow {
		.none {}
		.hardware {
			t.c_cflag |= termios.flag(hw_flow_flags)
		}
		.software {
			t.c_iflag |= termios.flag(int(C.IXON) | int(C.IXOFF))
		}
	}
}

// apply_timeout stores a read timeout in VMIN/VTIME.
// Zero blocks until at least one byte is available.
fn apply_timeout(mut t termios.Termios, timeout time.Duration) {
	ds := duration_to_deciseconds(timeout)
	if ds == 0 {
		t.c_cc[C.VMIN] = u8(1)
		t.c_cc[C.VTIME] = u8(0)
	} else {
		t.c_cc[C.VMIN] = u8(0)
		t.c_cc[C.VTIME] = ds
	}
}

// open opens the serial port at `path` with `config`.
pub fn open(path string, config PortConfig) !&Port {
	validate_config(config)!
	speed := baud_to_speed(config.baud_rate)!
	// O_NOCTTY keeps the port from becoming the controlling terminal and
	// O_NONBLOCK lets open return before carrier detect; it is cleared below.
	mut file := os.open_file(path, 'r+cn') or {
		return error('serial: cannot open "${path}": ${err}')
	}
	fd := file.fd
	mut t := termios.Termios{}
	if termios.tcgetattr(fd, mut t) != 0 {
		code := C.errno
		file.close()
		return error('serial: "${path}" is not a serial port: ${os.get_error_msg(code)}')
	}
	make_raw(mut t)
	apply_data_bits(mut t, config.data_bits)
	apply_parity(mut t, config.parity) or {
		file.close()
		return err
	}
	apply_stop_bits(mut t, config.stop_bits)
	apply_flow_control(mut t, config.flow_control)
	apply_timeout(mut t, config.read_timeout)
	if C.cfsetispeed(voidptr(&t), speed) != 0 || C.cfsetospeed(voidptr(&t), speed) != 0 {
		code := C.errno
		file.close()
		return error('serial: cannot set baud rate ${config.baud_rate}: ${os.get_error_msg(code)}')
	}
	if termios.tcsetattr(fd, C.TCSANOW, mut t) != 0 {
		code := C.errno
		file.close()
		return error('serial: cannot configure "${path}": ${os.get_error_msg(code)}')
	}
	// VMIN/VTIME only govern reads once the descriptor is blocking again.
	flags := C.fcntl(fd, C.F_GETFL, 0)
	if flags < 0 || C.fcntl(fd, C.F_SETFL, flags & ~C.O_NONBLOCK) < 0 {
		code := C.errno
		file.close()
		return error('serial: cannot enable blocking reads: ${os.get_error_msg(code)}')
	}
	return &Port{
		file:   file
		fd:     fd
		config: config
	}
}

// read reads up to buf.len bytes from the port.
pub fn (mut p Port) read(mut buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	mut res := -1
	for {
		n := C.read(p.fd, buf.data, uint(buf.len))
		if n < 0 {
			if C.errno == C.EINTR {
				continue
			}
			return error('serial: read failed: ${os.get_error_msg(C.errno)}')
		}
		res = int(n)
		break
	}
	return res
}

// write writes buf to the port and returns the number of bytes written.
pub fn (mut p Port) write(buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	mut res := -1
	for {
		n := C.write(p.fd, buf.data, uint(buf.len))
		if n < 0 {
			if C.errno == C.EINTR {
				continue
			}
			return error('serial: write failed: ${os.get_error_msg(C.errno)}')
		}
		res = int(n)
		break
	}
	return res
}

// flush waits until all buffered output has been sent.
pub fn (mut p Port) flush() ! {
	if C.tcdrain(p.fd) != 0 {
		return error('serial: flush failed: ${os.get_error_msg(C.errno)}')
	}
}

// set_timeout changes the timeout used by subsequent reads.
pub fn (mut p Port) set_timeout(d time.Duration) {
	p.config.read_timeout = d
	mut t := termios.Termios{}
	if termios.tcgetattr(p.fd, mut t) != 0 {
		return
	}
	apply_timeout(mut t, d)
	termios.tcsetattr(p.fd, C.TCSANOW, mut t)
}

// close releases the port.
pub fn (mut p Port) close() ! {
	p.file.close()
	p.fd = -1
}

// discard_input drops unread bytes queued by the serial driver without affecting output.
pub fn (mut p Port) discard_input() ! {
	if C.tcflush(p.fd, C.TCIFLUSH) != 0 {
		return error('serial: cannot discard input: ${os.get_error_msg(C.errno)}')
	}
}
