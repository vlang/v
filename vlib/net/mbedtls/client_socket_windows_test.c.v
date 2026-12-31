// vtest build: windows

// On Windows, SSLConn.dial opens its socket in V, so that child processes do not inherit it.
// Hosts and error codes have to stay those of mbedtls_net_connect, which other systems use.
import net
import net.mbedtls
import time

const test_cert = $embed_file('../testdata/localhost_test_cert.pem').to_string()
const test_key = $embed_file('../testdata/localhost_test_key.pem').to_string()

fn C.GetHandleInformation(hObject voidptr, lpdwFlags voidptr) bool

// The hooks wrap four calls of the generated code: the TLS handshake, which can then be told to
// ask for a retry, closesocket, whose failures are counted, WSASocketW, which can be told
// to refuse a socket, remembers the sockets it made and counts those asked for without
// WSA_FLAG_NO_HANDLE_INHERIT, and mbedtls_net_free, where a context whose socket is closed
// already is counted.
#include "@VMODROOT/vlib/net/mbedtls/testdata/client_socket_windows_hooks.h"

fn C.v_mbedtls_test_ask_for_retries(ssl &C.mbedtls_ssl_context, code int, times int)
fn C.v_mbedtls_test_retries_not_asked_yet() int
fn C.v_mbedtls_test_failed_close_count() int
fn C.v_mbedtls_test_refuse_sockets(times int)
fn C.v_mbedtls_test_sockets_not_refused_yet() int
fn C.v_mbedtls_test_open_socket_count() int
fn C.v_mbedtls_test_inheritable_socket_count() int
fn C.v_mbedtls_test_stale_free_count() int

fn testsuite_begin() {
	// A collection suspends the other threads. Seen with tcc: it suspended one that was inside
	// the C runtime's calloc, which mbedtls uses, and then waited for the heap lock that this
	// thread held, so the test hung until the test runner ended it. Nothing here needs a
	// collection.
	gc_disable()
}

fn is_inheritable(handle int) bool {
	mut flags := u32(0)
	assert C.GetHandleInformation(voidptr(uint(handle)), voidptr(&flags)), 'handle ${handle} is not valid'
	return flags & u32(C.HANDLE_FLAG_INHERIT) != 0
}

// open_socket_count counts the open sockets among those that V code of this process made, which
// includes the ones that SSLConn.dial makes on Windows.
fn open_socket_count() int {
	return C.v_mbedtls_test_open_socket_count()
}

// free_port returns a port of the loopback address of `family`, that nothing listens on.
fn free_port(family net.AddrFamily) !int {
	mut listener := net.listen_tcp(family, if family == .ip6 { '[::1]:0' } else { '127.0.0.1:0' })!
	port := listener.addr()!.port()!
	listener.close()!
	return int(port)
}

fn accept_one(mut listener mbedtls.SSLListener) {
	mut conn := listener.accept() or { return }
	mut buf := []u8{len: 16}
	n := conn.read(mut buf) or { 0 }
	conn.write(buf[..n]) or {}
	conn.shutdown() or {}
}

// check_dial makes a full TLS connection to `host` and sends some data both ways.
// With `retry_code` set, the first two handshake calls of the client return that code.
fn check_dial(family net.AddrFamily, host string, retry_code int) ! {
	before := open_socket_count()
	port := free_port(family)!
	saddr := if family == .ip6 { '[::1]:${port}' } else { '127.0.0.1:${port}' }
	mut listener := mbedtls.new_ssl_listener(saddr, mbedtls.SSLConnectConfig{
		cert:                   test_cert
		cert_key:               test_key
		in_memory_verification: true
	})!
	server := spawn accept_one(mut listener)
	mut conn := mbedtls.new_ssl_conn(validate: false)!
	// Without a code this takes back what an earlier, failed check may have left.
	C.v_mbedtls_test_ask_for_retries(&conn.ssl, retry_code, if retry_code != 0 { 2 } else { 0 })
	conn.dial(host, port) or {
		listener.shutdown() or {}
		return error('dialing `${host}` failed: ${err}')
	}
	assert C.v_mbedtls_test_retries_not_asked_yet() == 0
	inheritable := is_inheritable(conn.handle)
	mut second_dial := ''
	conn.dial(host, free_port(family)!) or { second_dial = err.msg() }
	assert second_dial.contains('already open'), second_dial
	conn.write_string('ping')!
	mut buf := []u8{len: 16}
	n := conn.read(mut buf)!
	conn.shutdown()!
	server.wait()
	listener.shutdown()!
	assert buf[..n].bytestr() == 'ping', host
	assert !inheritable, 'the socket dialed to `${host}` is inheritable'
	assert C.v_mbedtls_test_inheritable_socket_count() == 0, 'a socket was made inheritable for `${host}`, whatever its flag says now'
	assert open_socket_count() == before, 'a socket is still open after dialing `${host}`'
}

fn test_dialed_ip_socket_is_not_inheritable() ! {
	check_dial(.ip, '127.0.0.1', 0)!
}

fn test_dialed_ip6_socket_is_not_inheritable() ! {
	check_dial(.ip6, '::1', 0)!
	check_dial(.ip6, '[::1]', 0)!
}

fn test_dial_goes_on_when_the_handshake_asks_for_a_retry() ! {
	check_dial(.ip, '127.0.0.1', C.MBEDTLS_ERR_SSL_WANT_READ)!
	check_dial(.ip, '127.0.0.1', C.MBEDTLS_ERR_SSL_WANT_WRITE)!
}

fn test_dial_tries_every_address_of_a_host() ! {
	// localhost has an IPv6 and an IPv4 address, and only one of them has a listener.
	check_dial(.ip, 'localhost', 0)!
	check_dial(.ip6, 'localhost', 0)!
}

// accept_and_close accepts one connection on either listener and returns the family of that one.
fn accept_and_close(mut listener6 net.TcpListener, mut listener4 net.TcpListener) !net.AddrFamily {
	mut family := net.AddrFamily.ip6
	mut conn := listener6.accept() or {
		family = .ip
		listener4.accept()!
	}
	conn.close()!
	return family
}

fn test_dial_takes_the_address_that_mbedtls_takes_and_a_failed_handshake_leaves_no_socket() ! {
	before := open_socket_count()
	mut listener4 := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := int(listener4.addr()!.port()!)
	mut listener6 := net.listen_tcp(.ip6, '[::1]:${port}')!
	listener4.set_accept_timeout(10 * time.second)
	listener6.set_accept_timeout(2 * time.second)

	mut ctx := C.mbedtls_net_context{}
	C.mbedtls_net_init(&ctx)
	port_str := port.str()
	assert C.mbedtls_net_connect(&ctx, c'localhost', &char(port_str.str), C.MBEDTLS_NET_PROTO_TCP) == 0
	expected := accept_and_close(mut listener6, mut listener4)!
	C.mbedtls_net_free(&ctx)

	server := spawn accept_and_close(mut listener6, mut listener4)
	mut conn := mbedtls.new_ssl_conn(validate: false)!
	mut message := ''
	failed_closes := C.v_mbedtls_test_failed_close_count()
	stale_frees := C.v_mbedtls_test_stale_free_count()
	conn.dial('localhost', port) or { message = err.msg() }
	closed_twice := C.v_mbedtls_test_failed_close_count() - failed_closes +
		C.v_mbedtls_test_stale_free_count() - stale_frees
	family := server.wait()!
	listener4.close()!
	listener6.close()!
	assert message.contains('mbedtls_ssl_handshake failed'), message
	assert conn.handle == 0
	assert closed_twice == 0, 'the socket of the failed handshake was closed twice'
	assert family == expected
	assert open_socket_count() == before, 'the failed handshake left a socket open'
}

// check_failed_dial expects a dial to fail with `code`, after the first `refused_sockets` sockets
// that it asks for were refused.
fn check_failed_dial(host string, port int, refused_sockets int, code int) ! {
	mut conn := mbedtls.new_ssl_conn(validate: false)!
	before := open_socket_count()
	failed_closes := C.v_mbedtls_test_failed_close_count()
	stale_frees := C.v_mbedtls_test_stale_free_count()
	C.v_mbedtls_test_refuse_sockets(refused_sockets)
	conn.dial(host, port) or {
		not_refused := C.v_mbedtls_test_sockets_not_refused_yet()
		C.v_mbedtls_test_refuse_sockets(0)
		assert err.code() == code, '`${host}:${port}`: ${err}'
		assert not_refused == 0, '`${host}`: the dial asked for fewer sockets than were to be refused'
		assert C.v_mbedtls_test_failed_close_count() == failed_closes, '`${host}`: the failed dial closed something that is not an open socket'
		assert C.v_mbedtls_test_stale_free_count() == stale_frees, '`${host}`: the failed dial freed a socket that was closed already'
		assert C.v_mbedtls_test_inheritable_socket_count() == 0, '`${host}`: a socket was made inheritable'
		assert open_socket_count() == before, '`${host}`: the failed dial left a socket open'
		return
	}
	C.v_mbedtls_test_refuse_sockets(0)
	conn.shutdown() or {}
	assert false, 'dialing `${host}:${port}` should have failed'
}

fn test_failed_dials_keep_the_mbedtls_error_codes_and_leave_no_socket() ! {
	// Make the counter prove that it sees a socket, or the checks below would show nothing.
	before := open_socket_count()
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	assert open_socket_count() == before + 1
	handle := listener.sock.handle
	listener.close()!
	// The same for the counter of failed closes.
	failed_closes := C.v_mbedtls_test_failed_close_count()
	net.close(handle) or {}
	assert C.v_mbedtls_test_failed_close_count() == failed_closes + 1

	check_failed_dial('127.0.0.1', free_port(.ip)!, 0, C.MBEDTLS_ERR_NET_CONNECT_FAILED)!
	check_failed_dial('::1', free_port(.ip6)!, 0, C.MBEDTLS_ERR_NET_CONNECT_FAILED)!
	check_failed_dial('no-such-host.invalid', 443, 0, C.MBEDTLS_ERR_NET_UNKNOWN_HOST)!
	check_failed_dial('a'.repeat(300), 443, 0, C.MBEDTLS_ERR_SSL_BAD_INPUT_DATA)!
}

fn test_a_port_that_is_not_one_is_refused() ! {
	// Here the code differs from mbedtls_net_connect on purpose. With the port taken modulo 65536,
	// these two would end as refused connections.
	check_failed_dial('127.0.0.1', 65536 + free_port(.ip)!, 0, C.MBEDTLS_ERR_NET_UNKNOWN_HOST)!
	check_failed_dial('127.0.0.1', -1, 0, C.MBEDTLS_ERR_NET_UNKNOWN_HOST)!
}

fn test_dial_goes_on_to_the_next_address_when_a_socket_is_refused() ! {
	check_failed_dial('127.0.0.1', free_port(.ip)!, 1, C.MBEDTLS_ERR_NET_SOCKET_FAILED)!
	// localhost has two addresses. The socket for the first one is refused, and nothing listens
	// at the second one, so the code of the second one is what the dial reports.
	check_failed_dial('localhost', free_port(.ip)!, 1, C.MBEDTLS_ERR_NET_CONNECT_FAILED)!
}

// A dial and a shutdown leave the number of the closed socket in the SSLConn. A later dial that
// fails must not hand that number to mbedtls_net_free, which would close whatever has it by then.
fn test_a_failed_dial_after_a_dial_and_a_shutdown_frees_no_closed_socket() ! {
	stale_frees := C.v_mbedtls_test_stale_free_count()
	before := open_socket_count()
	port := free_port(.ip)!
	mut listener := mbedtls.new_ssl_listener('127.0.0.1:${port}', mbedtls.SSLConnectConfig{
		cert:                   test_cert
		cert_key:               test_key
		in_memory_verification: true
	})!
	server := spawn accept_one(mut listener)
	mut conn := mbedtls.new_ssl_conn(validate: false)!
	conn.dial('127.0.0.1', port)!
	conn.write_string('ping')!
	mut buf := []u8{len: 16}
	conn.read(mut buf)!
	conn.shutdown()!
	server.wait()
	listener.shutdown()!
	mut dial_error := ''
	conn.dial('127.0.0.1', free_port(.ip)!) or { dial_error = err.msg() }
	assert dial_error != '', 'dialing a port that nothing listens on should have failed'
	assert C.v_mbedtls_test_stale_free_count() == stale_frees, 'the failed dial freed the socket of the dial before it'
	assert open_socket_count() == before
}

// The two counters that the tests above expect to stand still have to count. This test comes
// last, because it leaves both of them above zero.
fn test_the_hooks_count_an_inheritable_socket_and_a_free_of_a_closed_socket() ! {
	inheritable := C.v_mbedtls_test_inheritable_socket_count()
	handle := int(C.WSASocketW(i32(net.AddrFamily.ip), i32(net.SocketType.tcp), 0, 0,
		0, u32(C.WSA_FLAG_OVERLAPPED)))
	assert handle > 0
	assert C.v_mbedtls_test_inheritable_socket_count() == inheritable + 1
	net.close(handle)!
	stale_frees := C.v_mbedtls_test_stale_free_count()
	mut ctx := C.mbedtls_net_context{}
	ctx.fd = handle
	C.mbedtls_net_free(&ctx)
	assert C.v_mbedtls_test_stale_free_count() == stale_frees + 1
}
