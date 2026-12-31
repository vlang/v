// A dial that fails must close only a socket that it opened itself. An SSLConn still holds the
// number of the socket of an earlier connect(), failed or shut down, or of an earlier dial() that
// was shut down, and a later dial on it has to leave that number alone.
//
// Each of those three ways to leave a number behind has a test, and each test goes through every
// row of `failing_dials`. The last test is for the dial that is refused because the connection is
// open: it must leave the number of the open socket where it is.
import net
import net.mbedtls
import time

const test_cert = $embed_file('../testdata/localhost_test_cert.pem').to_string()
const test_key = $embed_file('../testdata/localhost_test_key.pem').to_string()

// The codes of mbedtls/net_sockets.h and mbedtls/ssl.h that a failing dial returns.
const err_net_connect_failed = -0x0044
const err_net_unknown_host = -0x0052
const err_ssl_bad_input_data = -0x7100

// FailingDial is one way for SSLConn.dial to fail.
struct FailingDial {
	name string
	host string
	port int    // 0 stands for a port of 127.0.0.1 that nothing listens on
	step string // the dial's error message names the step that failed
	code int
}

const failing_dials = [
	FailingDial{
		name: 'a refused connection'
		host: '127.0.0.1'
		port: 0
		step: 'failed to connect to host'
		code: err_net_connect_failed
	},
	FailingDial{
		name: 'an unknown host'
		host: 'no-such-host.invalid'
		port: 443
		step: 'failed to connect to host'
		code: err_net_unknown_host
	},
	// This one fails before any address is looked up.
	FailingDial{
		name: 'a name that is too long'
		host: 'a'.repeat(300)
		port: 443
		step: 'failed to set hostname'
		code: err_ssl_bad_input_data
	},
	FailingDial{
		name: 'a port that is not one'
		host: '127.0.0.1'
		port: -1
		step: 'failed to connect to host'
		code: err_net_unknown_host
	},
]

fn testsuite_begin() {
	// The TLS server threads below use mbedtls. With tcc on Windows a collection has hung such a
	// thread (see client_socket_windows_test.c.v), and nothing here needs a collection.
	gc_disable()
}

// free_port returns a port of 127.0.0.1 that nothing listens on. Nothing holds the port after the
// call, so a test asks for a port that has to stay closed after it has bound its own listeners.
fn free_port() !int {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := listener.addr()!.port()!
	listener.close()!
	return int(port)
}

// fail_dial makes the dial of `failure` on `conn`, and expects it to fail at the step and with the
// code that `failure` names. The caller has bound its listeners by now.
fn fail_dial(mut conn mbedtls.SSLConn, failure FailingDial) ! {
	port := if failure.port == 0 { free_port()! } else { failure.port }
	conn.dial(failure.host, port) or {
		assert err.msg().contains(failure.step), '${failure.name}: the dial failed at another step: ${err}'
		assert err.code() == failure.code, '${failure.name}: the dial failed with code ${err.code()}: ${err}'
		return
	}
	assert false, '${failure.name}: the dial should have failed'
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

// check_after_a_failed_connect fails a connect() on a socket of the caller, then fails a dial on
// the same SSLConn, and expects the caller's socket to be open.
fn check_after_a_failed_connect(failure FailingDial) ! {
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
	fail_dial(mut conn, failure)!
	tcp.peer_addr() or {
		assert false, '${failure.name}: the failed dial closed the socket of the caller: ${err}'
	}
}

fn test_a_failed_dial_leaves_the_socket_of_an_earlier_failed_connect_open() ! {
	for failure in failing_dials {
		check_after_a_failed_connect(failure)!
	}
}

// echo_tls_until_closed accepts one TLS connection and sends back what it reads from it, until the
// client is gone.
fn echo_tls_until_closed(mut listener mbedtls.SSLListener) {
	mut conn := listener.accept() or { return }
	mut buf := []u8{len: 16}
	for {
		n := conn.read(mut buf) or { break }
		if n <= 0 {
			break
		}
		conn.write(buf[..n]) or { break }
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

// check_after_a_connect_and_shutdown makes a TLS connection over a socket of the caller with
// connect(), shuts it down, then fails a dial on the same SSLConn, and expects the caller's socket
// to be open.
fn check_after_a_connect_and_shutdown(failure FailingDial) ! {
	mut listener, server_port := new_tls_listener()!
	server := spawn echo_tls_until_closed(mut listener)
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
	fail_dial(mut conn, failure)!
	tcp.peer_addr() or {
		assert false, '${failure.name}: the failed dial closed the socket of the caller: ${err}'
	}
}

fn test_a_failed_dial_leaves_the_socket_of_an_earlier_connect_and_shutdown_open() ! {
	for failure in failing_dials {
		check_after_a_connect_and_shutdown(failure)!
	}
}

// check_after_a_dial_and_shutdown dials a TLS connection, shuts it down, opens sockets until one
// takes the number of the dialed one, then fails a dial on the same SSLConn and expects that new
// socket to be open. It returns false when no new socket took the number, as it then saw nothing.
fn check_after_a_dial_and_shutdown(failure FailingDial) !bool {
	mut listener, server_port := new_tls_listener()!
	server := spawn echo_tls_until_closed(mut listener)
	mut conn := mbedtls.new_ssl_conn(validate: false)!
	conn.dial('127.0.0.1', server_port)!
	number := conn.handle
	conn.shutdown()!
	server.wait()
	listener.shutdown()!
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
	fail_dial(mut conn, failure)!
	if !reused {
		return false
	}
	others.last().addr() or {
		assert false, '${failure.name}: the failed dial closed a socket that had taken the number of an earlier dial: ${err}'
	}
	return true
}

fn test_a_failed_dial_leaves_a_socket_open_that_took_the_number_of_an_earlier_dial() ! {
	for failure in failing_dials {
		if !check_after_a_dial_and_shutdown(failure)! {
			eprintln('> ${failure.name}: no new socket took the number of the dialed one, so nothing was checked')
		}
	}
}

fn test_a_dial_on_an_open_connection_fails_and_leaves_it_working() ! {
	mut listener, server_port := new_tls_listener()!
	server := spawn echo_tls_until_closed(mut listener)
	mut conn := mbedtls.new_ssl_conn(validate: false)!
	conn.dial('127.0.0.1', server_port)!
	mut second_dial := ''
	conn.dial('127.0.0.1', server_port) or { second_dial = err.msg() }
	assert second_dial.contains('already open'), second_dial
	conn.write_string('ping')!
	mut buf := []u8{len: 16}
	n := conn.read(mut buf)!
	assert buf[..n].bytestr() == 'ping'
	conn.shutdown()!
	server.wait()
	listener.shutdown()!
}
