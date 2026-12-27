module serial

import term.termios
import time

fn test_baud_to_speed_known_rates() ! {
	assert baud_to_speed(9600)! == u64(C.B9600)
	assert baud_to_speed(19200)! == u64(C.B19200)
	assert baud_to_speed(115200)! == u64(C.B115200)
}

fn test_baud_to_speed_rejects_unknown_rates() {
	mut msg := ''
	baud_to_speed(12345) or { msg = err.msg() }
	assert msg.contains('unsupported baud rate 12345')
	msg = ''
	baud_to_speed(0) or { msg = err.msg() }
	assert msg.contains('unsupported baud rate 0')
}

fn test_make_raw_disables_echo_and_canonical_mode() {
	mut t := termios.Termios{}
	t.c_lflag = termios.flag(int(C.ECHO) | int(C.ICANON))
	t.c_oflag = termios.flag(int(C.OPOST))
	make_raw(mut t)
	assert (t.c_lflag & termios.flag(int(C.ECHO) | int(C.ICANON))) == 0
	assert (t.c_oflag & termios.flag(C.OPOST)) == 0
	assert (t.c_cflag & termios.flag(int(C.CREAD) | int(C.CLOCAL))) == termios.flag(int(C.CREAD) | int(C.CLOCAL))
}

fn test_apply_data_bits() {
	mut t := termios.Termios{}
	apply_data_bits(mut t, 5)
	assert (t.c_cflag & termios.flag(C.CSIZE)) == termios.flag(C.CS5)
	apply_data_bits(mut t, 6)
	assert (t.c_cflag & termios.flag(C.CSIZE)) == termios.flag(C.CS6)
	apply_data_bits(mut t, 7)
	assert (t.c_cflag & termios.flag(C.CSIZE)) == termios.flag(C.CS7)
	apply_data_bits(mut t, 8)
	assert (t.c_cflag & termios.flag(C.CSIZE)) == termios.flag(C.CS8)
}

fn test_apply_parity() ! {
	mut t := termios.Termios{}
	apply_parity(mut t, .even)!
	assert (t.c_cflag & termios.flag(C.PARENB)) != 0
	assert (t.c_cflag & termios.flag(C.PARODD)) == 0
	apply_parity(mut t, .odd)!
	assert (t.c_cflag & termios.flag(C.PARENB)) != 0
	assert (t.c_cflag & termios.flag(C.PARODD)) != 0
	apply_parity(mut t, .none)!
	assert (t.c_cflag & termios.flag(C.PARENB)) == 0
	assert (t.c_cflag & termios.flag(C.PARODD)) == 0
}

fn test_apply_parity_rejects_mark_and_space() {
	mut t := termios.Termios{}
	mut msg := ''
	apply_parity(mut t, .mark) or { msg = err.msg() }
	assert msg.contains('not supported')
	msg = ''
	apply_parity(mut t, .space) or { msg = err.msg() }
	assert msg.contains('not supported')
}

fn test_apply_stop_bits() {
	mut t := termios.Termios{}
	apply_stop_bits(mut t, .two)
	assert (t.c_cflag & termios.flag(C.CSTOPB)) != 0
	apply_stop_bits(mut t, .one)
	assert (t.c_cflag & termios.flag(C.CSTOPB)) == 0
}

fn test_apply_flow_control() {
	mut t := termios.Termios{}
	apply_flow_control(mut t, .hardware)
	assert (t.c_cflag & termios.flag(hw_flow_flags)) != 0
	assert (t.c_iflag & termios.flag(C.IXON)) == 0
	apply_flow_control(mut t, .software)
	assert (t.c_cflag & termios.flag(hw_flow_flags)) == 0
	assert (t.c_iflag & termios.flag(C.IXON)) != 0
	assert (t.c_iflag & termios.flag(C.IXOFF)) != 0
	apply_flow_control(mut t, .none)
	assert (t.c_iflag & termios.flag(C.IXON)) == 0
	assert (t.c_iflag & termios.flag(C.IXOFF)) == 0
}

fn test_apply_timeout() {
	mut t := termios.Termios{}
	apply_timeout(mut t, 0)
	assert t.c_cc[C.VMIN] == u8(1)
	assert t.c_cc[C.VTIME] == u8(0)
	apply_timeout(mut t, 250 * time.millisecond)
	assert t.c_cc[C.VMIN] == u8(0)
	assert t.c_cc[C.VTIME] == u8(3)
}

fn test_discard_input_reports_invalid_descriptor() {
	mut port := Port{ fd: -1 }
	port.discard_input() or {
		assert err.msg().contains('cannot discard input')
		return
	}
	assert false
}
