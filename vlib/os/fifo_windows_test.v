import os
import rand
import time

fn C.CreateNamedPipeW(name &u16, open_mode u32, pipe_mode u32, max_instances u32, out_buf u32, in_buf u32, timeout u32, security voidptr) voidptr

// connect_client retries until the server thread has created the pipe.
fn connect_client(path string) !&os.Fifo {
	deadline := time.ticks() + 5000
	for {
		if c := os.fifo_client(path) {
			return c
		}
		if time.ticks() > deadline {
			return error('client: timed out waiting for server')
		}
		time.sleep(10 * time.millisecond)
	}
	return error('unreachable')
}

fn test_fifo_server_reports_a_pipe_name_already_in_use() {
	// A server allows one instance, so CreateNamedPipeW refuses a second one at once
	// (ERROR_PIPE_BUSY), before any client is waited for.
	path := 'v_test_fifo_' + rand.ulid()
	w_name := ('\\\\.\\pipe\\' + path).to_wide()
	held := C.CreateNamedPipeW(w_name, 0x3, 0, 1, 65536, 65536, 0, unsafe { nil })
	unsafe { free(w_name) }
	assert held != voidptr(-1), 'the first instance was refused: ${C.GetLastError()}'
	defer { C.CloseHandle(held) }
	os.fifo_server(path, 0o600) or {
		assert err.msg().starts_with('os: cannot create named pipe'), err.msg()
		return
	}
	assert false, 'fifo_server created a second instance of a pipe that allows one'
}

fn test_fifo_client_writes_reach_the_server() {
	path := 'v_test_fifo_' + rand.ulid()
	got := chan string{cap: 1}
	spawn fn [path, got] () {
		mut srv := os.fifo_server(path, 0o600) or {
			got <- 'server: ${err}'
			return
		}
		defer {
			srv.close()
		}
		mut buf := []u8{len: 64}
		n := srv.read(mut buf) or {
			got <- 'read: ${err}'
			return
		}
		got <- buf[..n].bytestr()
	}()
	mut cli := connect_client(path) or {
		assert false, err.msg()
		return
	}
	defer {
		cli.close()
	}
	written := cli.write('ping'.bytes()) or {
		assert false, 'client write: ${err}'
		return
	}
	assert written == 4
	received := <-got
	assert received == 'ping'
}

fn test_fifo_client_write_fails_after_the_server_closed() {
	path := 'v_test_fifo_' + rand.ulid()
	closed := chan bool{cap: 1}
	spawn fn [path, closed] () {
		mut srv := os.fifo_server(path, 0o600) or {
			closed <- false
			return
		}
		srv.close()
		closed <- true
	}()
	mut cli := connect_client(path) or {
		assert false, err.msg()
		return
	}
	defer {
		cli.close()
	}
	server_closed := <-closed
	assert server_closed
	cli.write('lost'.bytes()) or {
		assert err.msg() == 'os: named pipe write failed'
		return
	}
	assert false, 'a write to a pipe whose server closed succeeded'
}
