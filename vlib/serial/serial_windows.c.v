// serial implementation for Windows, using the Win32 communications API.
module serial

import os
import time

#include <windows.h>
#include <io.h>

// The Win32 DCB declares its option fields as C bitfields, which V cannot
// represent. Dcb mirrors the C layout (28 bytes) and the bitfield word is
// handled as `flags` through the dcb_f_* masks below.
struct Dcb {
mut:
	dcb_length  u32
	baud_rate   u32
	flags       u32
	w_reserved  u16
	xon_lim     u16
	xoff_lim    u16
	byte_size   u8
	parity      u8
	stop_bits   u8
	xon_char    i8
	xoff_char   i8
	error_char  i8
	eof_char    i8
	evt_char    i8
	w_reserved1 u16
}

// CommTimeouts mirrors the Win32 COMMTIMEOUTS struct.
struct CommTimeouts {
mut:
	read_interval_timeout          u32
	read_total_timeout_multiplier  u32
	read_total_timeout_constant    u32
	write_total_timeout_multiplier u32
	write_total_timeout_constant   u32
}

// The bits of the DCB bitfield word. The order follows the Win32 header.
const dcb_f_binary = u32(1 << 0)
const dcb_f_parity = u32(1 << 1)
const dcb_f_outx_cts = u32(1 << 2)
const dcb_f_outx = u32(1 << 8)
const dcb_f_inx = u32(1 << 9)
const dcb_f_rts_mask = u32(3 << 12)
const dcb_f_rts_enable = u32(1 << 12)
const dcb_f_rts_handshake = u32(2 << 12)

fn C.GetCommState(h_file voidptr, lp_dcb voidptr) int

fn C.SetCommState(h_file voidptr, lp_dcb voidptr) int

fn C.SetCommTimeouts(h_file voidptr, lp_comm_timeouts voidptr) int

fn C.FlushFileBuffers(h_file voidptr) bool
fn C.PurgeComm(handle voidptr, flags u32) int

fn C._get_osfhandle(fd int) voidptr

// Port is an open serial port.
pub struct Port {
mut:
	file   os.File
	handle voidptr
	config PortConfig
}

// parity_to_dcb maps Parity to the DCB Parity byte.
fn parity_to_dcb(parity Parity) u8 {
	return match parity {
		.none { u8(0) } // NOPARITY
		.odd { u8(1) } // ODDPARITY
		.even { u8(2) } // EVENPARITY
		.mark { u8(3) } // MARKPARITY
		.space { u8(4) } // SPACEPARITY
	}
}

// stop_bits_to_dcb maps StopBits to the DCB StopBits byte.
fn stop_bits_to_dcb(stop StopBits) u8 {
	if stop == .two {
		return u8(2) // TWOSTOPBITS
	}
	return u8(0) // ONESTOPBIT
}

// flow_control_flags returns the DCB flags for a flow control mode.
fn flow_control_flags(flow FlowControl) u32 {
	mut flags := dcb_f_rts_enable
	match flow {
		.none {}
		.hardware {
			flags = dcb_f_outx_cts | dcb_f_rts_handshake
		}
		.software {
			flags = dcb_f_outx | dcb_f_inx | dcb_f_rts_enable
		}
	}
	return flags
}

// apply_dcb_config copies a PortConfig into a DCB.
fn apply_dcb_config(mut dcb Dcb, config PortConfig) {
	dcb.baud_rate = u32(config.baud_rate)
	dcb.byte_size = u8(config.data_bits)
	dcb.parity = parity_to_dcb(config.parity)
	dcb.stop_bits = stop_bits_to_dcb(config.stop_bits)
	// fBinary must stay set, otherwise Windows treats ^Z as end of file.
	dcb.flags |= dcb_f_binary
	if config.parity == .none {
		dcb.flags &= ~dcb_f_parity
	} else {
		dcb.flags |= dcb_f_parity
	}
	dcb.flags &= ~(dcb_f_outx_cts | dcb_f_outx | dcb_f_inx | dcb_f_rts_mask)
	dcb.flags |= flow_control_flags(config.flow_control)
}

// build_comm_timeouts converts a read timeout to COMMTIMEOUTS.
// Zero leaves the timeouts blocking; a positive timeout returns as soon as a
// byte arrives, or after the timeout, whichever happens first.
fn build_comm_timeouts(timeout time.Duration) CommTimeouts {
	ms := duration_to_millis(timeout)
	if ms == 0 {
		return CommTimeouts{}
	}
	return CommTimeouts{
		read_interval_timeout:         0xFFFFFFFF
		read_total_timeout_multiplier: 0xFFFFFFFF
		read_total_timeout_constant:   ms
	}
}

// normalize_windows_path adds the `\\.\` device prefix that Windows needs for
// COM ports numbered 10 and above.
fn normalize_windows_path(path string) string {
	if path.starts_with('\\\\.\\') || path.starts_with('\\\\?\\') {
		return path
	}
	upper := path.to_upper()
	if upper.starts_with('COM') {
		number := upper[3..].int()
		if number >= 10 {
			return '\\\\.\\' + path
		}
	}
	return path
}

// open opens the serial port at `path` with `config`.
// Ports numbered 10 and above may be given as `COM10`; the device prefix is
// added automatically.
pub fn open(path string, config PortConfig) !&Port {
	validate_config(config)!
	mut file := os.open_file(normalize_windows_path(path), 'rb+') or {
		return error('serial: cannot open "${path}": ${err}')
	}
	handle := C._get_osfhandle(file.fd)
	if handle == voidptr(-1) {
		file.close()
		return error('serial: "${path}" is not a valid file handle')
	}
	mut dcb := Dcb{}
	dcb.dcb_length = u32(sizeof(Dcb))
	if C.GetCommState(handle, voidptr(&dcb)) == 0 {
		code := int(C.GetLastError())
		file.close()
		return error('serial: GetCommState failed for "${path}" (Windows error ${code})')
	}
	apply_dcb_config(mut dcb, config)
	if C.SetCommState(handle, voidptr(&dcb)) == 0 {
		code := int(C.GetLastError())
		file.close()
		return error('serial: SetCommState failed for "${path}" (Windows error ${code})')
	}
	timeouts := build_comm_timeouts(config.read_timeout)
	if C.SetCommTimeouts(handle, voidptr(&timeouts)) == 0 {
		code := int(C.GetLastError())
		file.close()
		return error('serial: SetCommTimeouts failed for "${path}" (Windows error ${code})')
	}
	return &Port{
		file:   file
		handle: handle
		config: config
	}
}

// read reads up to buf.len bytes from the port.
pub fn (mut p Port) read(mut buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	mut got := u32(0)
	if C.ReadFile(p.handle, buf.data, u32(buf.len), voidptr(&got), unsafe { nil }) ==
		false {
		return error('serial: read failed (Windows error ${int(C.GetLastError())})')
	}
	return int(got)
}

// write writes buf to the port and returns the number of bytes written.
pub fn (mut p Port) write(buf []u8) !int {
	if buf.len == 0 {
		return 0
	}
	mut wrote := u32(0)
	if C.WriteFile(p.handle, buf.data, u32(buf.len), voidptr(&wrote), unsafe { nil }) ==
		false {
		return error('serial: write failed (Windows error ${int(C.GetLastError())})')
	}
	return int(wrote)
}

// flush waits until all buffered output has been sent.
pub fn (mut p Port) flush() ! {
	if !C.FlushFileBuffers(p.handle) {
		return error('serial: flush failed (Windows error ${int(C.GetLastError())})')
	}
}

// set_timeout changes the timeout used by subsequent reads.
pub fn (mut p Port) set_timeout(d time.Duration) {
	p.config.read_timeout = d
	timeouts := build_comm_timeouts(d)
	C.SetCommTimeouts(p.handle, voidptr(&timeouts))
}

// close releases the port.
pub fn (mut p Port) close() ! {
	p.file.close()
	p.handle = voidptr(-1)
}

// discard_input drops unread bytes queued by the serial driver without affecting output.
pub fn (mut p Port) discard_input() ! {
	if C.PurgeComm(p.handle, C.PURGE_RXCLEAR) == 0 {
		return error('serial: cannot discard input (Windows error ${int(C.GetLastError())})')
	}
}
