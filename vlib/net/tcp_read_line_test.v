module net

import time

// connected_tcp_pair returns a listener with one accepted connection and its
// dialed client, all on loopback with an ephemeral port.
fn connected_tcp_pair() !(&TcpListener, &TcpConn, &TcpConn) {
	mut listener := listen_tcp(.ip, '127.0.0.1:0')!
	mut client := dial_tcp(listener.addr()!.str())!
	mut server := listener.accept()!
	return listener, client, server
}

fn test_read_line_returns_lines_and_the_remainder_at_eof() ! {
	mut listener, mut client, mut server := connected_tcp_pair()!
	defer {
		listener.close() or {}
		client.close() or {}
		server.close() or {}
	}
	client.write_string('one\ntwo\npartial')!
	assert server.read_line() == 'one\n'
	assert server.read_line() == 'two\n'
	client.close() or {}
	// A final line without a newline is returned when the stream ends.
	assert server.read_line() == 'partial'
	assert server.read_line() == ''
}

fn test_read_line_returns_a_leading_empty_line() ! {
	mut listener, mut client, mut server := connected_tcp_pair()!
	defer {
		listener.close() or {}
		client.close() or {}
		server.close() or {}
	}
	// A timeout turns a lost line into a failure instead of a hang.
	server.set_read_timeout(5 * time.second)
	client.write_string('\nabc\ndef\n')!
	assert server.read_line() == '\n'
	assert server.read_line() == 'abc\n'
	assert server.read_line() == 'def\n'
}

fn test_read_line_max_stops_reading_a_long_line() ! {
	mut listener, mut client, mut server := connected_tcp_pair()!
	defer {
		listener.close() or {}
		client.close() or {}
		server.close() or {}
	}
	client.write_string('a'.repeat(64))!
	line := server.read_line_max(8)
	assert line.len > 8
	assert line == 'a'.repeat(line.len)
}

fn test_get_and_set_blocking() ! {
	mut listener, mut client, mut server := connected_tcp_pair()!
	defer {
		listener.close() or {}
		client.close() or {}
		server.close() or {}
	}
	assert server.get_blocking()
	server.set_blocking(false)!
	assert !server.get_blocking()
	server.set_blocking(true)!
	assert server.get_blocking()
	// Setting the mode the connection already has is a no-op.
	server.set_blocking(true)!
	assert server.get_blocking()
}

fn test_dialer_interface_dials_loopback() ! {
	mut listener := listen_tcp(.ip, '127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	dialer := default_tcp_dialer()
	mut conn := dialer.dial(listener.addr()!.str())!
	defer {
		conn.close() or {}
	}
	mut server := listener.accept()!
	defer {
		server.close() or {}
	}
	_ := conn.write('ping'.bytes())!
	mut buf := []u8{len: 4}
	read := server.read(mut buf)!
	assert read == 4
	assert buf.bytestr() == 'ping'
}

fn test_timeout_accessors_reflect_what_was_set() ! {
	mut listener, mut client, mut server := connected_tcp_pair()!
	defer {
		listener.close() or {}
		client.close() or {}
		server.close() or {}
	}
	assert listener.accept_timeout() == infinite_timeout
	listener.set_accept_timeout(2 * time.second)
	assert listener.accept_timeout() == 2 * time.second
	// An accepted connection inherits the documented TCP defaults.
	assert server.read_timeout() == tcp_default_read_timeout
	assert server.write_timeout() == tcp_default_write_timeout
	client.set_read_timeout(123 * time.millisecond)
	client.set_write_timeout(456 * time.millisecond)
	assert client.read_timeout() == 123 * time.millisecond
	assert client.write_timeout() == 456 * time.millisecond
}

fn test_wait_for_write_returns_on_a_writable_socket() ! {
	mut listener, mut client, mut server := connected_tcp_pair()!
	defer {
		listener.close() or {}
		client.close() or {}
		server.close() or {}
	}
	client.wait_for_write()!
	server.wait_for_write()!
}
