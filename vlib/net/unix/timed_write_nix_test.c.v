import os
import time
import net
import net.unix

fn testsuite_begin() {
	// Relative socket names stay within sun_path even when the CI scratch path is long.
	os.chdir(os.vtmp_dir()) or { panic(err) }
}

fn socket_is_nonblocking(handle int) bool {
	flags := C.fcntl(handle, C.F_GETFL, 0)
	assert flags >= 0
	return flags & C.O_NONBLOCK != 0
}

// close_peer_if_stuck closes the peer when a timed write ignores its timeout, so the test ends.
fn close_peer_if_stuck(mut server unix.StreamConn, done chan bool, handle int) !bool {
	server.set_read_timeout(time.second)
	server.wait_for_read() or {
		server.close() or {}
		return err
	}
	// Observe the client once its large write has started, before the peer drains it.
	nonblocking := socket_is_nonblocking(handle)
	select {
		_ := <-done {
			return nonblocking
		}
		3 * time.second {
		}
	}
	server.close() or {}
	return nonblocking
}

fn test_timed_write_preserves_socket_mode() ! {
	check_timed_write(false)!
}

fn test_timed_write_preserves_caller_set_mode() ! {
	check_timed_write(true)!
}

fn check_timed_write(change_mode bool) ! {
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
	mut nonblocking := false
	$if net_nonblocking_sockets ? {
		nonblocking = true
	}
	assert socket_is_nonblocking(client.sock.handle) == nonblocking
	if change_mode {
		nonblocking = !nonblocking
		net.set_blocking(client.sock.handle, !nonblocking)!
	}
	client.set_write_timeout(25 * time.millisecond)
	assert client.write_string('x')! == 1
	mut buf := []u8{len: 1}
	assert server.read(mut buf)! == 1
	assert socket_is_nonblocking(client.sock.handle) == nonblocking
	done := chan bool{cap: 1}
	watchdog := spawn close_peer_if_stuck(mut server, done, client.sock.handle)
	data := []u8{len: 2 * 1024 * 1024}
	timed_out := if _ := client.write(data) {
		false
	} else {
		err.code() == net.err_timed_out_code
	}
	done <- true
	during_write := watchdog.wait()!
	$if !macos {
		assert during_write == nonblocking
	}
	assert timed_out, 'expected write() to time out'
	assert socket_is_nonblocking(client.sock.handle) == nonblocking
}
