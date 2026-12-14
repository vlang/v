import os
import rand
import time

fn fifo_path() string {
	$if windows {
		return 'v_test_fifo_' + rand.ulid()
	} $else {
		return os.join_path(os.vtmp_dir(), 'v_test_fifo_' + rand.ulid())
	}
}

// connect_client retries until the server endpoint exists (the server thread
// may not have created it yet when the client starts).
fn connect_client(path string) !&os.Fifo {
	timer := time.new_stopwatch()
	mut delay := time.millisecond
	for {
		if mut c := os.fifo_client(path) {
			return c
		} else {
			if timer.elapsed() >= 5 * time.second {
				return error('client: timed out waiting for server')
			}
			time.sleep(delay)
			delay = 10 * time.millisecond
		}
	}
	return error('unreachable')
}

fn test_fifo_roundtrip() {
	path := fifo_path()
	$if !windows {
		defer {
			os.rm(path) or {}
		}
	}
	got_ch := chan string{cap: 1}
	defer {
		got_ch.close()
	}
	spawn fn [path, got_ch] () {
		mut srv := os.fifo_server(path, 0o600) or { panic('server: ${err}') }
		defer {
			srv.close()
		}
		mut buf := []u8{len: 64}
		n := srv.read(mut buf) or { panic('read: ${err}') }
		got_ch <- buf[..n].bytestr()
	}()

	mut cli := connect_client(path) or { panic('client: ${err}') }
	defer {
		cli.close()
	}
	cli.write('ping'.bytes()) or { panic('write: ${err}') }
	got := <-got_ch
	assert got == 'ping'
}

fn test_fifo_missing_client_does_not_create_file() {
	path := fifo_path()
	os.fifo_client(path) or {
		$if !windows {
			assert !os.exists(path)
		}
		return
	}
	assert false, 'a missing endpoint must fail'
}

fn test_fifo_client_rejects_regular_file_without_truncating() {
	$if !windows {
		path := fifo_path()
		os.write_file(path, 'keep this data')!
		defer { os.rm(path) or {} }
		os.fifo_client(path) or {
			assert os.read_file(path)! == 'keep this data'
			return
		}
		assert false, 'a regular file is not a fifo endpoint'
	}
}

fn test_fifo_accepts_darwin_mkfifo_binding() {
	root := os.join_path(os.vtmp_dir(), 'fifo_mkfifo_abi_' + rand.ulid())
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	// Darwin's mode_t is u16; importing os must preserve a matching C binding.
	os.write_file(source, 'import os\nfn C.mkfifo(path &char, mode u16) i32\nfn main() { _ := os.args }\n')!
	for target in ['macos', 'ios'] {
		// Override an inherited MSVC selection; these are frontend-only Darwin checks.
		result := os.exec([@VEXE, '-no-retry-compilation', '-no-parallel', '-os', target, '-cc',
			'clang', '-check', source])
		assert result.exit_code == 0, '${target}: ${result.output}'
	}
}
