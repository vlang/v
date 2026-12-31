// vtest ownership
// vtest vflags: -ownership
module main

import os

fn move_file(path string) !os.File {
	f := os.open_file(path, 'w')!
	return f
}

fn test_file_closes_after_move_and_scope_exit() ! {
	path := os.join_path(os.vtmp_dir(), 'owned_file_${os.getpid()}')
	defer { os.rm(path) or {} }
	mut fd := -1
	{
		file := move_file(path)!
		mut owner := file
		fd = owner.fd
		owner.writeln('hello')!
		$if linux {
			assert os.is_link('/proc/self/fd/${fd}')
		}
	}
	$if linux {
		assert !os.is_link('/proc/self/fd/${fd}')
	}
	assert os.read_file(path)!.trim_space() == 'hello'
}

fn test_explicit_close_before_drop() ! {
	mut f := os.open(@FILE)!
	f.close()
	f.close()
	assert !f.is_opened
}

fn test_standard_streams_are_borrowed() {
	$if linux {
		{
			input := os.stdin()
			output := os.stdout()
			errors := os.stderr()
			assert input.fd == 0
			assert output.fd == 1
			assert errors.fd == 2
		}
		for fd in 0 .. 3 {
			assert os.is_link('/proc/self/fd/${fd}')
		}
	}
}

fn test_failed_reopen_leaves_no_stream_to_drop() ! {
	mut f := os.open(@FILE)!
	f.reopen(os.join_path(@FILE, 'missing'), 'r') or {
		assert !f.is_opened
		return
	}
	assert false
}
