module websocket

import io
import net
import net.mbedtls
import time

fn test_dispose_releases_only_initialized_tls_contexts() {
	for address in ['ws://127.0.0.1:1', 'wss://127.0.0.1:1'] {
		mut client := new_client(address) or { panic(err) }
		client.dispose()
		client.dispose()
		assert client.get_state() == .closed
		assert isnil(client.conn)
		if client.is_ssl {
			$if use_openssl ? {
				assert isnil(client.ssl_conn.ssl)
				assert isnil(client.ssl_conn.sslctx)
			}
		} else {
			assert isnil(client.ssl_conn)
		}
	}
}

fn test_dispose_releases_failed_custom_dial_initial_context() {
	mut client := new_client('wss://127.0.0.1:1') or { panic(err) }
	for _ in 0 .. 2 {
		mut rejected := false
		client.connect_with_dialer(fn (_ string) !&net.TcpConn {
			return error('injected dial failure')
		}) or {
			rejected = true
			assert err.msg() == 'injected dial failure'
		}
		assert rejected
		assert isnil(client.conn)
		assert client.get_state() == .closed
	}
	client.dispose()
	client.dispose()
	$if use_openssl ? {
		assert isnil(client.ssl_conn.ssl)
		assert isnil(client.ssl_conn.sslctx)
	}
}

fn test_custom_dialer_rejects_proxy_before_attempt_instead_of_bypassing_it() {
	mut client := new_client('ws://127.0.0.1:1', proxy_url: 'http://127.0.0.1:2') or { panic(err) }
	defer { client.dispose() }
	mut rejected := false
	client.connect_with_dialer(fn (_ string) !&net.TcpConn {
		panic('proxy bypassed')
	}) or {
		rejected = true
		assert err.msg() == 'custom websocket dialer cannot use proxy_url'
	}
	assert rejected
	assert client.get_state() == .closed
}

fn owner_upgrade_peer(mut listener net.TcpListener) string {
	mut peer := listener.accept() or { panic(err) }
	defer { peer.close() or {} }
	peer.set_read_timeout(2 * time.second)
	mut buf := []u8{len: 4096}
	mut head := ''
	for !head.contains('\r\n\r\n') {
		n := peer.read(mut buf) or { panic(err) }
		head += buf[..n].bytestr()
	}
	key := head.all_after('Sec-WebSocket-Key: ').all_before('\r\n')
	challenge := create_key_challenge_response(key) or { panic(err) }
	peer.write_string('HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: ${challenge}\r\n\r\n') or { panic(err) }
	mut received := []u8{}
	for {
		n := peer.read(mut buf) or {
			assert err is io.Eof
			break
		}
		received << buf[..n]
	}
	assert received.len >= 6
	assert received[0] == 0x88 // close frame precedes EOF
	return head
}

fn test_custom_dialer_upgrade_and_dispose_closes_owned_socket() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	port := listener.addr()!.port()!
	peer := spawn owner_upgrade_peer(mut listener)
	mut client := new_client('ws://127.0.0.1:${port}',
		read_timeout:  time.second
		write_timeout: time.second
	)!
	client.connect_with_dialer(fn (address string) !&net.TcpConn { return net.dial_tcp(address) })!
	assert client.get_state() == .open
	client.dispose()
	client.dispose()
	assert client.get_state() == .closed
	head := peer.wait()
	assert head.starts_with('GET / HTTP/1.1\r\nHost: 127.0.0.1:${port}\r\n')
}

fn test_client_uri_keeps_question_marks_in_query() ! {
	uri := parse_uri('ws://localhost:8080/chat?next=/a?b=1')!
	assert uri.resource == '/chat'
	assert uri.querystring == '?next=/a?b=1'
	assert parse_uri('ws://localhost/?')!.querystring == '?'
}

fn test_custom_dialer_and_handshake_use_bracketed_ipv6() ! {
	// Redirect the dial to an IPv4 loopback fixture on hosts without IPv6.
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	local := listener.addr()!.str()
	peer := spawn owner_upgrade_peer(mut listener)
	mut client := new_client('ws://[::1]:8080/chat?next=/a?b=1',
		read_timeout:  time.second
		write_timeout: time.second
	)!
	addresses := chan string{cap: 1}
	client.connect_with_dialer(fn [local, addresses] (address string) !&net.TcpConn {
		addresses <- address
		return net.dial_tcp(local)
	})!
	client.dispose()
	head := peer.wait()
	address := <-addresses
	assert address == '[::1]:8080'
	assert head.starts_with('GET /chat?next=/a?b=1 HTTP/1.1\r\nHost: [::1]:8080\r\n')
}

fn test_dispose_zero_value_client() {
	mut client := Client{}
	client.dispose()
	client.dispose()
	assert client.get_state() == .closed
}

fn owner_tls_peer(mut listener mbedtls.SSLListener) {
	mut conn := listener.accept() or { panic(err) }
	defer { conn.shutdown() or {} }
	mut buf := []u8{len: 16}
	// A clean TLS shutdown must reach the peer without application data.
	n := conn.read(mut buf) or { return }
	assert n == 0
}

fn test_configured_tls_socket_is_owned_until_shutdown() ! {
	cert_dir := @VEXEROOT + '/vlib/net/websocket/tests/tls_test_certs/'
	mut reservation := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := reservation.addr()!.port()!
	reservation.close()!
	mut listener := mbedtls.new_ssl_listener('127.0.0.1:${port}', mbedtls.SSLConnectConfig{
		cert:     cert_dir + 'server.crt'
		cert_key: cert_dir + 'server.key'
		validate: false
	})!
	defer { listener.shutdown() or {} }
	peer := spawn owner_tls_peer(mut listener)
	mut client := new_client('wss://127.0.0.1:${port}',
		read_timeout:  time.second
		write_timeout: time.second
		verify:        cert_dir + 'ca.crt'
	)!
	mut tcp := net.dial_tcp('127.0.0.1:${port}')!
	client.conn = client.configure_socket(mut tcp)!
	assert client.ssl_conn.owns_socket
	client.ssl_conn.shutdown()!
	if _ := client.conn.peer_addr() {
		assert false, 'TLS shutdown left the owned TCP socket open'
	}
	peer.wait()
}

fn test_direct_ipv6_loopback_handshake() ! {
	mut listener := net.listen_tcp(.ip6, '[::1]:0') or { return }
	defer { listener.close() or {} }
	port := listener.addr()!.port()!
	peer := spawn owner_upgrade_peer(mut listener)
	mut client := new_client('ws://[::1]:${port}/',
		read_timeout:  time.second
		write_timeout: time.second
	)!
	client.connect()!
	client.dispose()
	head := peer.wait()
	assert head.starts_with('GET / HTTP/1.1\r\nHost: [::1]:${port}\r\n')
}

fn test_client_scheme_is_case_insensitive() ! {
	for address, port in {
		'WSS://localhost':      '443'
		'Wss://localhost:8443': '8443'
		'Ws://localhost':       '80'
		'Ws://localhost:443':   '443'
		'WSS://localhost:80':   '80'
	} {
		mut client := new_client(address)!
		defer { client.dispose() }
		assert client.uri.port == port
		assert client.is_ssl == !address.starts_with('Ws://')
		assert client.uri.str() == address
	}
}

fn test_client_retries_failed_dial() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	address := listener.addr()!.str()
	listener.close()!
	mut client := new_client('ws://${address}')!
	defer { client.dispose() }
	for _ in 0 .. 2 {
		client.connect() or {
			assert !err.msg().contains('websocket is connecting')
			assert client.get_state() == .closed
			continue
		}
		assert false, 'unexpected connection to closed listener'
	}
}

fn reject_upgrade_peer(mut listener net.TcpListener) ! {
	mut peer := listener.accept()!
	defer { peer.close() or {} }
	peer.set_read_timeout(2 * time.second)
	mut buf := []u8{len: 4096}
	mut head := ''
	for !head.contains('\r\n\r\n') {
		n := peer.read(mut buf)!
		head += buf[..n].bytestr()
	}
	peer.write_string('HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nBad header\r\n\r\n')!
	peer.read(mut buf) or {
		assert err is io.Eof
		return
	}
	assert false, 'failed upgrade should close TCP without a WebSocket close frame'
}

fn test_retry_after_rejected_upgrade() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut client := new_client('ws://${listener.addr()!}', read_timeout: time.second)!
	defer { client.dispose() }
	rejected := spawn reject_upgrade_peer(mut listener)
	client.connect() or {
		assert err.code() == 9
		assert client.get_state() == .closed
		assert !client.has_socket()
		assert client.flags.len == 0
		rejected.wait()!
		peer := spawn owner_upgrade_peer(mut listener)
		client.connect()!
		assert client.get_state() == .open
		client.dispose()
		peer.wait()
		return
	}
	assert false, 'expected invalid handshake to fail'
}
