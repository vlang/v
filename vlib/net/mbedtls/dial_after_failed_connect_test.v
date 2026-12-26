// A dial that fails must close only a socket that it opened itself. An SSLConn still holds the
// number of the socket of an earlier connect(), failed or shut down, or of an earlier dial() that
// was shut down, and a later dial on it has to leave that number alone.
import net
import net.mbedtls
import time

const test_cert = $embed_file('../testdata/localhost_test_cert.pem').to_string()
const test_key = $embed_file('../testdata/localhost_test_key.pem').to_string()

fn testsuite_begin() {
	// The TLS server threads below use mbedtls. With tcc on Windows a collection has hung such a
	// thread (see client_socket_windows_test.c.v), and nothing here needs a collection.
	gc_disable()
}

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

// free_port returns a port of 127.0.0.1 that nothing listens on. Nothing holds the port after the
// call, so a test asks for a port that has to stay closed after it has bound its own listeners.
fn free_port() !int {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := listener.addr()!.port()!
	listener.close()!
	return int(port)
}

// check_failed_dial_keeps_the_callers_socket fails a connect() on a socket of the caller, then
// fails a dial to `host`:`port` on the same SSLConn, and expects the caller's socket to be open.
// With `requested_port` 0 it dials a port that nothing listens on.
fn check_failed_dial_keeps_the_callers_socket(host string, requested_port int) ! {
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
	// The listener above still holds its port, so this one is another.
	port := if requested_port == 0 { free_port()! } else { requested_port }
	mut dial_error := ''
	conn.dial(host, port) or { dial_error = err.msg() }
	assert dial_error != '', 'dialing `${host}:${port}` should have failed'
	tcp.peer_addr() or {
		assert false, 'the failed dial to `${host}:${port}` closed the socket of the caller: ${err}'
	}
}

fn test_a_refused_dial_leaves_the_socket_of_an_earlier_failed_connect_open() ! {
	check_failed_dial_keeps_the_callers_socket('127.0.0.1', 0)!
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

// serve_tls_until_closed accepts one TLS connection and reads from it until the client is gone.
fn serve_tls_until_closed(mut listener mbedtls.SSLListener) {
	mut conn := listener.accept() or { return }
	mut buf := []u8{len: 16}
	for {
		n := conn.read(mut buf) or { break }
		if n <= 0 {
			break
		}
	}
	conn.shutdown() or {}
}

// new_tls_listener returns a TLS listener on a port of 127.0.0.1, and that port.
fn new_tls_listener() !(&mbedtls.SSLListener, int) {
	port := free_port()!
	listener := mbedtls.new_ssl_listener('127.0.0.1:${port}', mbedtls.SSLConnectConfig{
		cert:                   test_cert
		cert_key:               test_key
		in_memory_verification: true
	})!
	return listener, port
}

// check_failed_dial_after_a_shutdown_keeps_the_callers_socket makes a TLS connection over a socket
// of the caller with connect(), shuts it down, then fails a dial to `host`:`port` on the same
// SSLConn, and expects the caller's socket to be open. With `requested_port` 0 it dials a port that
// nothing listens on.
fn check_failed_dial_after_a_shutdown_keeps_the_callers_socket(host string, requested_port int) ! {
	mut listener, server_port := new_tls_listener()!
	server := spawn serve_tls_until_closed(mut listener)
	defer {
		server.wait()
		listener.shutdown() or {}
	}
	mut tcp := net.dial_tcp('127.0.0.1:${server_port}')!
	defer {
		tcp.close() or {}
	}
	mut conn := mbedtls.new_ssl_conn(validate: false)!
	conn.connect(mut tcp, 'localhost')!
	conn.shutdown()!
	// Control: the shutdown itself leaves the caller's socket open.
	tcp.peer_addr() or { assert false, 'the shutdown closed the socket of the caller: ${err}' }
	// The TLS listener still holds its port, so this one is another.
	port := if requested_port == 0 { free_port()! } else { requested_port }
	mut dial_error := ''
	conn.dial(host, port) or { dial_error = err.msg() }
	assert dial_error != '', 'dialing `${host}:${port}` should have failed'
	tcp.peer_addr() or {
		assert false, 'the failed dial to `${host}:${port}` closed the socket of the caller: ${err}'
	}
}

fn test_a_refused_dial_leaves_the_socket_of_an_earlier_connect_and_shutdown_open() ! {
	check_failed_dial_after_a_shutdown_keeps_the_callers_socket('127.0.0.1', 0)!
}

fn test_a_dial_to_a_name_that_is_too_long_leaves_the_socket_of_an_earlier_connect_and_shutdown_open() ! {
	check_failed_dial_after_a_shutdown_keeps_the_callers_socket('a'.repeat(300), 443)!
}

fn test_a_failed_dial_leaves_a_socket_open_that_took_the_number_of_an_earlier_dial() ! {
	mut listener, server_port := new_tls_listener()!
	server := spawn serve_tls_until_closed(mut listener)
	mut conn := mbedtls.new_ssl_conn(validate: false)!
	conn.dial('127.0.0.1', server_port)!
	number := conn.handle
	conn.shutdown()!
	server.wait()
	listener.shutdown()!
	// The system can give the number of a closed socket to a new one. This test can only see a
	// wrong close when that happens here.
	mut others := []&net.TcpListener{}
	defer {
		for mut other in others {
			other.close() or {}
		}
	}
	mut reused := false
	for _ in 0 .. 200 {
		others << net.listen_tcp(.ip, '127.0.0.1:0')!
		if others.last().sock.handle == number {
			reused = true
			break
		}
	}
	mut dial_error := ''
	conn.dial('a'.repeat(300), 443) or { dial_error = err.msg() }
	assert dial_error != ''
	if !reused {
		eprintln('> no new socket took the number of the dialed one, so nothing was checked')
		return
	}
	others.last().addr() or {
		assert false, 'the failed dial closed a socket that had taken the number of an earlier dial: ${err}'
	}
}
