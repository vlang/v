import os
import time
import net
import net.unix

fn testsuite_begin() {
	// Relative socket names stay within sun_path even when the CI scratch path is long.
	os.chdir(os.vtmp_dir()) or { panic(err) }
}

fn socket_is_nonblocking(handle int) bool {
	return C.fcntl(handle, C.F_GETFL, 0) & C.O_NONBLOCK != 0
}

// close_peer_if_stuck closes the peer when a timed write ignores its timeout, so the test ends.
fn close_peer_if_stuck(mut server unix.StreamConn, done chan bool) {
	select {
		_ := <-done {
			return
		}
		3 * time.second {
		}
	}
	server.close() or {}
}

// A timed write leaves a blocking socket in blocking mode, whether it times out or completes.
fn test_a_timed_write_restores_blocking_mode() ! {
	path := 'v_unix_timed_write_mode_${os.getpid()}.sock'
	mut listener := unix.listen_stream(path)!
	defer {
		listener.close() or {}
		os.rm(path) or {}
	}
	mut client := unix.connect_stream(path)!
	defer {
		client.close() or {}
	}
	client.sock.set_option_int(.send_buf_size, 4096)!
	mut server := listener.accept()!
	defer {
		server.close() or {}
	}
	assert !socket_is_nonblocking(client.sock.handle)
	client.set_write_timeout(25 * time.millisecond)
	assert client.write_string('small')! == 5
	assert !socket_is_nonblocking(client.sock.handle), 'a completed timed write left the socket nonblocking'
	done := chan bool{cap: 1}
	watchdog := spawn close_peer_if_stuck(mut server, done)
	data := []u8{len: 2 * 1024 * 1024}
	timed_out := if _ := client.write(data) {
		false
	} else {
		err.code() == net.err_timed_out_code
	}
	done <- true
	watchdog.wait()
	assert timed_out, 'expected write() to time out'
	assert !socket_is_nonblocking(client.sock.handle), 'a timed-out write left the socket nonblocking'
}
