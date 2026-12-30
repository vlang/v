module net

import time

fn stalled_write(mut client TcpConn, done chan int) {
	client.write([]u8{len: 8 * 1024 * 1024}) or {
		done <- err.code()
		return
	}
	done <- 0
}

fn delayed_reply(mut server TcpConn, data string) {
	time.sleep(75 * time.millisecond)
	server.write_string(data) or { panic(err) }
}

fn write_mode_pair() !(&TcpListener, &TcpConn, &TcpConn) {
	mut listener := listen_tcp(.ip, '127.0.0.1:0')!
	mut client := dial_tcp(listener.addr()!.str())!
	mut server := listener.accept()!
	client.set_blocking(true)!
	client.sock.set_option_int(.send_buf_size, 8192)!
	client.set_write_timeout(500 * time.millisecond)
	return listener, client, server
}

fn wait_for_stalled_write(done chan int) {
	select {
		code := <-done {
			assert code == err_timed_out_code
		}
		5 * time.second {
			panic('stalled write did not time out')
		}
	}
}

fn check_blocking_recv(client &TcpConn, mut server TcpConn) {
	// Bypass TcpConn's cached mode and readiness retries.
	reply := spawn delayed_reply(mut server, 'y')
	mut buf := [1]u8{}
	n := C.recv(client.sock.handle, &buf[0], 1, 0)
	reply.wait()
	assert n == 1
}

fn test_tcp_read_line_during_stalled_write() ! {
	mut listener, mut client, mut server := write_mode_pair()!
	defer {
		listener.close() or {}
		client.close() or {}
		server.close() or {}
	}
	done := chan int{cap: 1}
	writer := spawn stalled_write(mut client, done)
	// The first outgoing bytes prove the timed write has started.
	server.wait_for_read()!
	server.write_string('abc')!
	reply := spawn delayed_reply(mut server, 'def\n')
	line := client.read_line()
	reply.wait()
	wait_for_stalled_write(done)
	writer.wait()
	assert line == 'abcdef\n'
}

fn test_tcp_blocking_after_successful_and_timed_out_writes() ! {
	mut listener, mut client, mut server := write_mode_pair()!
	defer {
		listener.close() or {}
		client.close() or {}
		server.close() or {}
	}
	assert client.write_string('x')! == 1
	check_blocking_recv(client, mut server)
	done := chan int{cap: 1}
	writer := spawn stalled_write(mut client, done)
	wait_for_stalled_write(done)
	writer.wait()
	check_blocking_recv(client, mut server)
}
