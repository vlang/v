module os

fn C.siginterrupt(sig i32, flag i32) i32
fn C.alarm(seconds u32) u32
fn C.fcntl(fd i32, cmd i32, arg ...voidptr) i32

// fd_slurp_string collects what os.exec and the slurp methods of os.Process return on Unix.
// process_output_sizes_test.v covers the sizes of the data.
fn test_fd_slurp_string_ends_at_a_read_error() {
	// No open descriptor has this number, so the first read fails.
	_, count := fd_read(987654, 16)
	assert count < 0
	assert fd_slurp_string(987654) == ''
}

fn test_fd_slurp_string_of_no_descriptor_is_empty_and_reads_nothing() {
	// A read of the descriptor -1 would fail and set errno.
	C.errno = 0
	assert fd_slurp_string(-1) == ''
	assert C.errno == 0
	C.errno = 0
	assert fd_read_into(-1, unsafe { nil }, 0) < 0
	assert C.errno != 0
}

fn test_fd_slurp_string_returns_the_data_that_came_before_a_read_error() {
	mut p := pipe()!
	defer {
		p.close()
	}
	assert p.write_string('ten bytes.')! == 10
	// The write end stays open, so after the 10 bytes a read that does not wait fails.
	flags := C.fcntl(p.read_fd, C.F_GETFL)
	assert C.fcntl(p.read_fd, C.F_SETFL, flags | C.O_NONBLOCK) == 0
	assert fd_slurp_string(p.read_fd) == 'ten bytes.'
}

fn test_fd_slurp_string_goes_on_after_a_signal_interrupts_a_read() {
	// SIGALRM arrives while the read waits for the child, and is set to interrupt that read
	// and not to restart it.
	signal_opt(.alrm, fn (_ Signal) {})!
	assert C.siginterrupt(i32(Signal.alrm), 1) == 0
	mut p := new_process('/bin/sh')
	p.set_args(['-c', 'sleep 2; echo late'])
	p.set_redirect_stdio()
	p.run()
	C.alarm(1)
	text := p.stdout_slurp()
	p.wait()
	p.close()
	assert text == 'late\n'
}
