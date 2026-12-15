module http

import net
import net.mbedtls
import net.ssl
import time

const write_timeout_test_cert = $embed_file('../testdata/localhost_test_cert.pem').to_string()
const write_timeout_test_key = $embed_file('../testdata/localhost_test_key.pem').to_string()
const tls_write_test_timeout = 125 * time.millisecond
const tls_write_test_handshake_limit = 10 * time.second
const tls_write_test_peer_limit = 3 * time.second

fn new_write_timeout_test_listener() !(&mbedtls.SSLListener, int) {
	mut port_listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := port_listener.addr()!.port()!
	port_listener.close()!
	listener := mbedtls.new_ssl_listener('127.0.0.1:${port}', mbedtls.SSLConnectConfig{
		cert:                   write_timeout_test_cert
		cert_key:               write_timeout_test_key
		in_memory_verification: true
		write_timeout:          time.second
	})!
	return listener, port
}

fn hold_write_timeout_test_peer(mut listener mbedtls.SSLListener, release chan bool) !time.Time {
	mut peer := listener.accept_with_timeouts(tls_write_test_handshake_limit, tls_write_test_handshake_limit)!
	ready := time.now()
	defer { peer.shutdown() or {} }
	assert peer.write_timeout() == time.second
	select {
		<-release {
		}
		tls_write_test_peer_limit {
		}
	}
	return ready
}

fn test_ssl_write_timeout_is_independent_of_read_timeout() ! {
	mut conn := ssl.new_ssl_conn(write_timeout: tls_write_test_timeout)!
	defer { conn.shutdown() or {} }
	assert conn.write_timeout() == tls_write_test_timeout
	conn.set_read_timeout(2 * time.second)
	assert conn.write_timeout() == tls_write_test_timeout
	conn.set_write_timeout(0)
	assert conn.read_timeout() == 2 * time.second
	assert conn.write_timeout() == 0
	conn.set_write_timeout(net.infinite_timeout)
	conn.set_read_timeout(time.second)
	assert conn.write_timeout() == net.infinite_timeout
}

fn assert_stalled_tls_write_times_out(pooled bool) ! {
	mut listener, port := new_write_timeout_test_listener()!
	defer { listener.shutdown() or {} }
	mut conn := ssl.new_ssl_conn(write_timeout: tls_write_test_timeout)!
	defer { conn.shutdown() or {} }
	release := chan bool{}
	server := spawn hold_write_timeout_test_peer(mut listener, release)
	defer {
		release.close()
		server.wait() or { panic(err) }
	}
	conn.dial('127.0.0.1', port)!
	assert conn.write_timeout() == tls_write_test_timeout
	conn.set_read_timeout(2 * time.second)
	mut socket := net.tcp_socket_from_handle_raw(conn.handle)
	socket.set_option_int(.send_buf_size, 4096)!
	payload := []u8{len: 2 * 1024 * 1024, init: u8(65)}
	mut code := 0
	start := time.now()
	if pooled {
		mut transport := new_h2_pooled_transport(mut conn)
		transport.write(payload) or { code = err.code() }
		assert conn.read_timeout() == h2_pooled_io_timeout
		assert conn.write_timeout() == tls_write_test_timeout
	} else {
		conn.write(payload) or { code = err.code() }
		assert conn.read_timeout() == 2 * time.second
	}
	elapsed := time.since(start)
	assert code == net.err_timed_out_code, 'write returned ${code} instead of a timeout'
	assert elapsed < tls_write_test_peer_limit / 2, 'write waited ${elapsed} for the peer to close'
}

fn test_ssl_write_times_out_before_a_stalled_peer_closes() ! {
	assert_stalled_tls_write_times_out(false)!
}

fn test_h2_pooled_tls_write_uses_its_own_timeout() ! {
	assert_stalled_tls_write_times_out(true)!
}

fn test_https_request_write_timeout_with_and_without_reuse() ! {
	for disable_reuse in [false, true] {
		mut listener, port := new_write_timeout_test_listener()!
		release := chan bool{}
		mut req := new_request(.post, 'https://127.0.0.1:${port}/upload', 'A'.repeat(16 * 1024 * 1024))
		req.validate = false
		req.max_retries = 1
		req.read_timeout = tls_write_test_handshake_limit
		req.write_timeout = tls_write_test_timeout
		req.disable_connection_reuse = disable_reuse
		mut message := ''
		mut code := 0
		server := spawn hold_write_timeout_test_peer(mut listener, release)
		req.do() or {
			message = err.msg()
			code = err.code()
		}
		finished := time.now()
		release.close()
		ready := server.wait()!
		listener.shutdown()!
		// Measure the stall after TLS setup, which is slow under MemorySanitizer.
		elapsed := finished - ready
		assert message.contains('timed out'), message
		if disable_reuse {
			assert code == net.err_timed_out_code
		}
		assert elapsed < tls_write_test_peer_limit / 2, 'HTTPS write waited ${elapsed} for peer close'
	}
}

fn test_h1_tls_pool_refreshes_write_timeout() ! {
	mut conn := ssl.new_ssl_conn(write_timeout: time.second)!
	defer { conn.shutdown() or {} }
	mut pooled := H1PooledConn{
		ssl: conn
	}
	pooled.refresh_timeouts(&Request{
		read_timeout:  2 * time.second
		write_timeout: tls_write_test_timeout
	})
	assert conn.read_timeout() == 2 * time.second
	assert conn.write_timeout() == tls_write_test_timeout
	pooled.refresh_timeouts(&Request{
		read_timeout:  0
		write_timeout: 0
	})
	assert conn.read_timeout() == 2 * time.second
	assert conn.write_timeout() == 0
}

fn test_h2_pool_separates_connection_write_timeouts() {
	mut first := Request{
		enable_http2:  true
		write_timeout: tls_write_test_timeout
	}
	mut second := Request{
		enable_http2:  true
		write_timeout: time.second
	}
	assert transport_pool_key(&first, 'https', 'localhost', 443) != transport_pool_key(&second,
		'https', 'localhost', 443)
	assert transport_pool_key(&first, 'http', 'localhost', 80) == transport_pool_key(&second,
		'http', 'localhost', 80)
	first.enable_http2 = false
	second.enable_http2 = false
	assert transport_pool_key(&first, 'https', 'localhost', 443) == transport_pool_key(&second,
		'https', 'localhost', 443)
}
