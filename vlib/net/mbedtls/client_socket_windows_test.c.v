// vtest build: windows

// On Windows, SSLConn.dial opens its socket in V, so that child processes do not inherit it.
// Hosts and error codes have to stay those of mbedtls_net_connect, which other systems use.
import net
import net.mbedtls
import time

const test_cert = $embed_file('../testdata/localhost_test_cert.pem').to_string()
const test_key = $embed_file('../testdata/localhost_test_key.pem').to_string()

fn C.GetHandleInformation(hObject voidptr, lpdwFlags voidptr) bool

fn is_inheritable(handle int) bool {
	mut flags := u32(0)
	assert C.GetHandleInformation(voidptr(uint(handle)), voidptr(&flags)), 'handle ${handle} is not valid'
	return flags & u32(C.HANDLE_FLAG_INHERIT) != 0
}

// open_socket_count counts the sockets among the handles of this process.
fn open_socket_count() int {
	mut count := 0
	for handle := 4; handle < 20_000; handle += 4 {
		mut typ := i32(0)
		mut size := u32(sizeof(typ))
		if C.getsockopt(handle, C.SOL_SOCKET, C.SO_TYPE, voidptr(&typ), &size) == 0 {
			count++
		}
	}
	return count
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
fn check_dial(family net.AddrFamily, host string) ! {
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
	conn.dial(host, port) or {
		listener.shutdown() or {}
		return error('dialing `${host}` failed: ${err}')
	}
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
	assert open_socket_count() == before, 'a socket is still open after dialing `${host}`'
}

fn test_dialed_ip_socket_is_not_inheritable() ! {
	check_dial(.ip, '127.0.0.1')!
}

fn test_dialed_ip6_socket_is_not_inheritable() ! {
	check_dial(.ip6, '::1')!
	check_dial(.ip6, '[::1]')!
}

fn test_dial_tries_every_address_of_a_host() ! {
	// localhost has an IPv6 and an IPv4 address, and only one of them has a listener.
	check_dial(.ip, 'localhost')!
	check_dial(.ip6, 'localhost')!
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
	conn.dial('localhost', port) or { message = err.msg() }
	family := server.wait()!
	listener4.close()!
	listener6.close()!
	assert message.contains('mbedtls_ssl_handshake failed'), message
	assert conn.handle == 0
	assert family == expected
	assert open_socket_count() == before, 'the failed handshake left a socket open'
}

fn check_failed_dial(host string, port int, code int) ! {
	mut conn := mbedtls.new_ssl_conn(validate: false)!
	before := open_socket_count()
	conn.dial(host, port) or {
		assert err.code() == code, '`${host}`: ${err}'
		assert open_socket_count() == before, '`${host}`: the failed dial left a socket open'
		return
	}
	conn.shutdown() or {}
	assert false, 'dialing `${host}:${port}` should have failed'
}

fn test_failed_dials_keep_the_mbedtls_error_codes_and_leave_no_socket() ! {
	// Make the counter prove that it sees a socket, or the checks below would show nothing.
	before := open_socket_count()
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	assert open_socket_count() == before + 1
	listener.close()!

	check_failed_dial('127.0.0.1', free_port(.ip)!, C.MBEDTLS_ERR_NET_CONNECT_FAILED)!
	check_failed_dial('::1', free_port(.ip6)!, C.MBEDTLS_ERR_NET_CONNECT_FAILED)!
	check_failed_dial('no-such-host.invalid', 443, C.MBEDTLS_ERR_NET_UNKNOWN_HOST)!
	check_failed_dial('a'.repeat(300), 443, C.MBEDTLS_ERR_SSL_BAD_INPUT_DATA)!
}
