// A dial that fails must close only a socket that it opened itself. An SSLConn whose connect()
// failed still holds the number of the caller's socket, and a later dial on it has to leave
// that socket alone.
import net
import net.mbedtls
import time

// answer_without_tls answers every connection with bytes that are no TLS record, so that the
// handshake of the client fails, and keeps the connection open until the client closes it.
fn answer_without_tls(mut listener net.TcpListener, connections int) {
	for _ in 0 .. connections {
		mut conn := listener.accept() or { return }
		conn.set_read_timeout(20 * time.second)
		conn.write_string('this is no TLS record\r\n') or {}
		mut buf := []u8{len: 256}
		for {
			n := conn.read(mut buf) or { break }
			if n <= 0 {
				break
			}
		}
		conn.close() or {}
	}
}

// free_port returns a port of 127.0.0.1 that nothing listens on.
fn free_port() !int {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := listener.addr()!.port()!
	listener.close()!
	return int(port)
}

// check_failed_dial_keeps_the_callers_socket fails a connect() on a socket of the caller, then
// fails a dial to `host`:`port` on the same SSLConn, and expects the caller's socket to be open.
fn check_failed_dial_keeps_the_callers_socket(host string, port int) ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	server_port := int(listener.addr()!.port()!)
	server := spawn answer_without_tls(mut listener, 1)
	defer {
		server.wait()
		listener.close() or {}
	}
	mut tcp := net.dial_tcp('127.0.0.1:${server_port}')!
	defer {
		tcp.close() or {}
	}
	mut conn := mbedtls.new_ssl_conn(validate: false)!
	mut connect_error := ''
	conn.connect(mut tcp, 'localhost') or { connect_error = err.msg() }
	assert connect_error != '', 'the handshake with a server that speaks no TLS should have failed'
	// Control: the failed connect() itself leaves the caller's socket open.
	tcp.peer_addr() or {
		assert false, 'the failed connect() closed the socket of the caller: ${err}'
	}
	mut dial_error := ''
	conn.dial(host, port) or { dial_error = err.msg() }
	assert dial_error != '', 'dialing `${host}:${port}` should have failed'
	tcp.peer_addr() or {
		assert false, 'the failed dial to `${host}:${port}` closed the socket of the caller: ${err}'
	}
}

fn test_a_refused_dial_leaves_the_socket_of_an_earlier_failed_connect_open() ! {
	// Nothing listens at the port.
	check_failed_dial_keeps_the_callers_socket('127.0.0.1', free_port()!)!
}

fn test_a_dial_to_an_unknown_host_leaves_the_socket_of_an_earlier_failed_connect_open() ! {
	check_failed_dial_keeps_the_callers_socket('no-such-host.invalid', 443)!
}

fn test_a_dial_to_a_name_that_is_too_long_leaves_the_socket_of_an_earlier_failed_connect_open() ! {
	// This one fails before any address is looked up.
	check_failed_dial_keeps_the_callers_socket('a'.repeat(300), 443)!
}

fn test_a_dial_to_a_port_that_is_not_one_leaves_the_socket_of_an_earlier_failed_connect_open() ! {
	check_failed_dial_keeps_the_callers_socket('127.0.0.1', -1)!
}
