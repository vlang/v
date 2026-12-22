import os

fn testsuite_begin() {
	// The flags of the outer run are not meant for the build below.
	os.unsetenv('VFLAGS')
}

// `$if linux` is false in a Termux build. This reads the C that V generates for one, on any host.
fn test_listen_sets_the_epoll_socket_options_in_a_termux_build() {
	source := os.join_path(os.dir(@FILE), 'listen_test.c.v')
	c_file := os.join_path(os.vtmp_dir(), 'picoev_listen_termux_${os.getpid()}.c')
	defer {
		os.rm(c_file) or {}
	}
	res := os.exec([@VEXE, '-os', 'termux', '-o', c_file, source])
	assert res.exit_code == 0, res.output
	c_code := os.read_file(c_file)!
	for option in ['SO_REUSEPORT', 'TCP_QUICKACK', 'TCP_DEFER_ACCEPT', 'TCP_FASTOPEN'] {
		assert c_code.contains(option), option
	}
}
