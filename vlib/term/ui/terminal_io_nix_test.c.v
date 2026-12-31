module ui

import os
import time

fn C.fcntl(fd i32, cmd i32, arg ...voidptr) i32

fn nonblocking_pipe_end(fd int) ! {
	flags := C.fcntl(fd, C.F_GETFL)
	if flags < 0 || C.fcntl(fd, C.F_SETFL, flags | C.O_NONBLOCK) < 0 {
		return error('cannot set nonblocking mode')
	}
}

fn test_terminal_input_keeps_buffer_when_no_data_is_available() ! {
	mut pipe := os.pipe()!
	defer { pipe.close() }
	nonblocking_pipe_end(pipe.read_fd)!
	mut ctx := Context{}
	ctx.read_buf = []u8{cap: 16}
	ctx.read_buf << 'abc'.bytes()
	ctx.read_terminal_input(pipe.read_fd)
	assert ctx.read_buf.bytestr() == 'abc'
	pipe.write_string('def')!
	ctx.read_terminal_input(pipe.read_fd)
	assert ctx.read_buf.bytestr() == 'abcdef'
}

fn read_delayed_frame(fd int) string {
	time.sleep(20 * time.millisecond)
	return os.fd_slurp(fd).join('')
}

fn test_terminal_output_finishes_nonblocking_writes() ! {
	mut pipe := os.pipe()!
	defer { pipe.close() }
	nonblocking_pipe_end(pipe.write_fd)!
	frame := '\x1b[32mtext\x1b[0m'.repeat(100000)
	reader := spawn read_delayed_frame(pipe.read_fd)
	write_terminal_frame(pipe.write_fd, frame)
	os.fd_close(pipe.write_fd)
	pipe.write_fd = -1
	got := reader.wait()
	assert got.len == frame.len
	assert got == frame
}
