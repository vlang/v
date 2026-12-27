import net.unix
import os

#include <signal.h>

fn C.raise(i32) i32

fn testsuite_begin() {
	if os.args.len == 3 && os.args[1] == '--unlink-on-term' {
		mut listener := unix.listen_stream(os.args[2])!
		listener.unlink_on_signal(.term)!
		assert os.exists(os.args[2])
		println('listening')
		flush_stdout()
		C.raise(C.SIGTERM)
		exit(2)
	}
}

fn test_unlink_on_signal_uses_requested_signal() {
	$if windows {
		return
	}
	path := os.join_path(os.temp_dir(), 'unix_term_${os.getpid()}.sock')
	defer {
		os.rm(path) or {}
	}
	result := os.exec([os.executable(), '--unlink-on-term', path])
	assert result.output.contains('listening'), result.output
	assert result.exit_code == 1, result.output
	assert !os.exists(path)
}
