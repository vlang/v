module http

import io
import net
import time
import net.mbedtls
import net.ssl

fn test_idle_probe_does_not_consume_pending_bytes() {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	mut client := net.dial_tcp(listener.addr()!.str())!
	defer {
		client.close() or {}
	}
	mut server := listener.accept()!
	mut server_closed := false
	defer {
		if !server_closed {
			server.close() or {}
		}
	}
	pooled := &H1PooledConn{
		tcp: client
	}
	assert !pooled.idle_tcp_closed()
	server.write_string('pending')!
	client.set_read_timeout(time.second)
	client.wait_for_read()!
	assert !pooled.idle_tcp_closed()
	mut buf := []u8{len: 1}
	mut received := []u8{}
	for _ in 0 .. 7 {
		assert client.read(mut buf)! == 1
		received << buf[0]
	}
	assert received.bytestr() == 'pending'
	server.close()!
	server_closed = true
	if _ := client.read(mut buf) {
		assert false, 'expected EOF after the peer closed'
	} else {
		assert err is io.Eof
	}
	assert pooled.idle_tcp_closed()
}

fn wait_idle_reaper_stopped(mut transport Transport) {
	deadline := time.now().add(3 * time.second)
	for time.now() < deadline {
		transport.mu.lock()
		running := transport.idle_reaper_running
		transport.mu.unlock()
		if !running {
			return
		}
		time.sleep(time.millisecond)
	}
	assert false, 'idle reaper did not stop after draining the pool'
}

fn test_idle_connections_expire_without_another_request() {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut transport := new_transport()
	transport.idle_timeout = 20 * time.millisecond
	mut servers := []&net.TcpConn{}
	for key in ['first origin', 'second origin'] {
		client := net.dial_tcp(listener.addr()!.str())!
		mut server := listener.accept()!
		server.set_read_timeout(3 * time.second)
		servers << server
		mut pooled := &H1PooledConn{
			key: key
			tcp: client
		}
		transport.checkin(mut pooled)
	}
	defer { transport.close_idle() }
	// No checkout or request runs after checkin. EOF proves the descriptors closed.
	mut buf := []u8{len: 1}
	for mut server in servers {
		if _ := server.read(mut buf) {
			assert false, 'expected EOF after the idle timeout'
		} else {
			assert err is io.Eof
		}
		server.close()!
	}
	wait_idle_reaper_stopped(mut transport)
	transport.mu.lock()
	assert transport.h1_idle.len == 0
	transport.mu.unlock()
}

fn test_idle_reaper_preserves_checked_out_connections_and_can_restart() {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut transport := new_transport()
	transport.idle_timeout = 20 * time.millisecond
	client := net.dial_tcp(listener.addr()!.str())!
	mut server := listener.accept()!
	defer { server.close() or {} }
	mut pooled := &H1PooledConn{
		key: 'active'
		tcp: client
	}
	transport.checkin(mut pooled)
	mut active := transport.checkout('active')
	assert active != unsafe { nil }
	wait_idle_reaper_stopped(mut transport)
	server.write_string('still open')!
	active.tcp.set_read_timeout(time.second)
	mut buf := []u8{len: 10}
	assert active.tcp.read(mut buf)! == 10
	assert buf.bytestr() == 'still open'
	transport.checkin(mut active)
	server.set_read_timeout(3 * time.second)
	if _ := server.read(mut buf) {
		assert false, 'expected EOF after the restarted reaper expires the connection'
	} else {
		assert err is io.Eof
	}
	wait_idle_reaper_stopped(mut transport)
}

struct IdleReaperH2Transport {}

fn (mut t IdleReaperH2Transport) read(mut _buf []u8) !int {
	return error('idle reaper test does not perform network I/O')
}

fn (mut t IdleReaperH2Transport) write(_buf []u8) !int {
	return error('idle reaper test does not perform network I/O')
}

fn test_idle_reaper_expires_h2_pool_entries_and_preserves_active_streams() {
	mut transport := new_transport()
	transport.idle_timeout = 20 * time.millisecond
	mut expired := &H2MuxConn{
		transport:  IdleReaperH2Transport{}
		idle_since: time.now().add(-time.hour)
	}
	mut active := &H2MuxConn{
		transport:      IdleReaperH2Transport{}
		idle_since:     time.now().add(-time.hour)
		active_streams: 1
	}
	transport.mu.lock()
	transport.h2_conns['expired'] = expired
	transport.h2_dial_id['expired'] = 1
	transport.h2_conns['active'] = active
	transport.h2_dial_id['active'] = 2
	transport.start_idle_reaper_locked()
	transport.mu.unlock()
	deadline := time.now().add(3 * time.second)
	mut removed := false
	for time.now() < deadline {
		transport.mu.lock()
		removed = 'expired' !in transport.h2_conns
		assert 'active' in transport.h2_conns
		transport.mu.unlock()
		if removed {
			break
		}
		time.sleep(time.millisecond)
	}
	assert removed
	active.smu.lock()
	assert !active.shutting_down
	assert active.refs == 1
	active.active_streams = 0
	active.smu.unlock()
	wait_idle_reaper_stopped(mut transport)
	expired.smu.lock()
	assert expired.shutting_down
	assert expired.refs == 0
	assert expired.transport_torn_down
	expired.smu.unlock()
	active.smu.lock()
	assert active.shutting_down
	assert active.refs == 0
	assert active.transport_torn_down
	active.smu.unlock()
	transport.mu.lock()
	assert transport.h2_dial_id.len == 0
	transport.mu.unlock()
}

struct FailingErrorCodeConnection {
	fail_write bool
	error_code int = net.err_timed_out_code
}

fn (mut c FailingErrorCodeConnection) read(mut buf []u8) !int {
	_ = buf
	return error_with_code('read failed', c.error_code)
}

fn (mut c FailingErrorCodeConnection) write(buf []u8) !int {
	if c.fail_write {
		return error_with_code('write failed', c.error_code)
	}
	return buf.len
}

fn (mut c FailingErrorCodeConnection) close() {}

fn (mut c FailingErrorCodeConnection) set_timeouts(read_timeout time.Duration, write_timeout time.Duration) {
	_ = read_timeout
	_ = write_timeout
}

fn test_non_idempotent_transport_failure_preserves_its_cause_code() {
	// An arbitrary code proves that the no-retry marker remains independent of
	// the timeout codes that also suppress retries.
	for cause_code in [net.err_timed_out_code, 1234] {
		for write_failure in [false, true] {
			mut transport := &Transport{}
			request := Request{}
			key := transport_pool_key(&request, 'http', 'localhost', 80)
			transport.h1_idle[key] = [&H1PooledConn{
				key:        key
				vsc:        FailingErrorCodeConnection{
					fail_write: write_failure
					error_code: cause_code
				}
				idle_since: time.now()
			}]
			transport.round_trip(&request, .post, 'http', 'localhost', 80, '/', '', Header{}) or {
				assert err.code() == cause_code
				assert err.msg().contains(if write_failure { 'write failed' } else { 'read failed' })
				assert is_no_need_retry(err)
				continue
			}
			assert false, 'the failing transport must return its error'
		}
	}
}

fn test_http_refused_connection_uses_stable_error_code() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	address := listener.addr()!
	listener.close()!
	for method in [Method.get, .post] {
		fetch(method: method, url: 'http://${address}/', max_retries: 1) or {
			assert err.code() == net.err_connection_refused.code()
			continue
		}
		assert false, 'dialing a closed port must fail'
	}
}

fn hold_silent_error_code_peer(mut listener net.TcpListener, release chan bool) {
	mut peer := listener.accept() or { return }
	defer { peer.close() or {} }
	_ = <-release
}

fn assert_http_read_timeout_code(method Method) ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	listener.set_accept_timeout(2 * time.second)
	address := listener.addr()!
	release := chan bool{cap: 1}
	server := spawn hold_silent_error_code_peer(mut listener, release)
	mut received_code := 0
	fetch(
		method:       method
		url:          'http://${address}/'
		read_timeout: 100 * time.millisecond
		max_retries:  1
	) or { received_code = err.code() }
	release <- true
	server.wait()
	assert received_code == net.err_timed_out_code
}

fn test_http_read_timeout_uses_same_code_for_get_and_post() ! {
	for method in [Method.get, .post] {
		assert_http_read_timeout_code(method)!
	}
}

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
