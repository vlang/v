module net

import time

struct StalledWriteResult {
	code    int
	elapsed time.Duration
}

fn stalled_write(mut client TcpConn, done chan StalledWriteResult) {
	data := []u8{len: 8 * 1024 * 1024}
	// Winsock can queue a whole send. Keep that data queued and time each retry separately.
	for _ in 0 .. 4 {
		sw := time.new_stopwatch()
		n := client.write(data) or {
			done <- StalledWriteResult{ code: err.code(), elapsed: sw.elapsed() }
			return
		}
		assert n == data.len
		assert client.last_write_sent == n
	}
	panic('peer accepted four 8 MiB writes without backpressure')
}

fn delayed_reply(mut server TcpConn, data string) {
	time.sleep(75 * time.millisecond)
	server.write_string(data) or { panic(err) }
}

fn write_mode_pair(blocking bool) !(&TcpListener, &TcpConn, &TcpConn) {
	mut listener := listen_tcp(.ip, '127.0.0.1:0')!
	mut client := dial_tcp(listener.addr()!.str())!
	mut server := listener.accept()!
	client.set_blocking(blocking)!
	client.sock.set_option_int(.send_buf_size, 8192)!
	client.set_write_timeout(500 * time.millisecond)
	return listener, client, server
}

fn wait_for_stalled_write(done chan StalledWriteResult) {
	select {
		result := <-done {
			assert result.code == err_timed_out_code
			assert result.elapsed >= 250 * time.millisecond
			assert result.elapsed < 3 * time.second
		}
		5 * time.second {
			panic('stalled write did not time out')
		}
	}
}

fn check_recv_mode(client &TcpConn, mut server TcpConn, blocking bool) ! {
	// Bypass TcpConn's cached mode and readiness retries.
	reply := spawn delayed_reply(mut server, 'y')
	mut buf := [1]u8{}
	n := C.recv(client.sock.handle, &buf[0], 1, 0)
	code := error_code()
	reply.wait()
	if blocking {
		assert n == 1
	} else {
		assert n < 0
		assert code in [int(error_ewouldblock), int(error_eagain)]
		client.wait_for_read()!
		assert C.recv(client.sock.handle, &buf[0], 1, 0) == 1
	}
	assert buf[0] == `y`
}

fn test_tcp_read_line_during_stalled_nonblocking_write() ! {
	check_line_during_write(false)!
}

fn test_tcp_read_line_during_stalled_blocking_write() ! {
	check_line_during_write(true)!
}

fn check_line_during_write(blocking bool) ! {
	mut listener, mut client, mut server := write_mode_pair(blocking)!
	defer {
		listener.close() or {}
		client.close() or {}
		server.close() or {}
	}
	done := chan StalledWriteResult{cap: 1}
	writer := spawn stalled_write(mut client, done)
	// The first outgoing bytes prove the timed write has started.
	server.wait_for_read()!
	server.write_string('abc')!
	reply := spawn delayed_reply(mut server, 'def\n')
	line := client.read_line()
	reply.wait()
	// Make room for another send after read_line has returned.
	mut buf := []u8{len: 256 * 1024}
	assert server.read(mut buf)! > 0
	wait_for_stalled_write(done)
	writer.wait()
	assert line == 'abcdef\n'
	check_recv_mode(client, mut server, blocking)!
	assert client.get_blocking() == blocking
}

fn test_tcp_mode_after_successful_and_timed_out_writes() ! {
	for blocking in [false, true] {
		check_write_mode(blocking)!
	}
}

fn check_write_mode(blocking bool) ! {
	mut listener, mut client, mut server := write_mode_pair(blocking)!
	defer {
		listener.close() or {}
		client.close() or {}
		server.close() or {}
	}
	assert client.write_string('x')! == 1
	check_recv_mode(client, mut server, blocking)!
	done := chan StalledWriteResult{cap: 1}
	writer := spawn stalled_write(mut client, done)
	wait_for_stalled_write(done)
	writer.wait()
	check_recv_mode(client, mut server, blocking)!
}
