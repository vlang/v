import net
import time

fn wrap_error_is_ok(c int) bool {
	net.wrap_error(c) or { return false }
	return true
}

fn test_wrap_error_accepts_zero() {
	assert wrap_error_is_ok(0)
}

fn test_wrap_error_reports_the_socket_error() {
	// 1 is not a WSA code, and on the POSIX side the code is rendered directly,
	// so both platforms produce the same message.
	net.wrap_error(1) or {
		assert err.msg() == 'net: socket error: 1'
		assert err.code() == 1
		return
	}
	assert false, 'wrap_error(1) should have failed'
}

fn test_wrap_error_renders_a_known_windows_socket_code() {
	$if windows {
		net.wrap_error(10057) or {
			assert err.msg() == 'net: socket error: wsaenotconn'
			assert err.code() == 10057
			return
		}
		assert false, 'wrap_error(10057) should have failed'
	} $else {
		net.wrap_error(10057) or {
			assert err.msg() == 'net: socket error: 10057'
			assert err.code() == 10057
			return
		}
		assert false, 'wrap_error(10057) should have failed'
	}
}

fn test_socket_error_message_passes_non_negative_codes_through() {
	assert net.socket_error_message(0, 'ignored')! == 0
	assert net.socket_error_message(7, 'ignored')! == 7
}

fn test_socket_error_message_appends_the_caller_context() {
	// The code is negative, so the underlying socket error is fetched and the
	// caller's context is appended to whatever message it produced.
	net.socket_error_message(-1, 'peer_addr_from_socket_handle failed') or {
		assert err.msg().starts_with('net: socket error:')
		assert err.msg().ends_with('; peer_addr_from_socket_handle failed')
		return
	}
	assert false, 'socket_error_message(-1) should have failed'
}

$if windows {
	fn test_wsa_error_casts_known_windows_socket_codes() {
		assert net.wsa_error(10057) == .wsaenotconn
		assert net.wsa_error(10035) == .wsaewouldblock
		assert int(net.wsa_error(10057)) == 10057
		// An unknown code round-trips as the number it was given.
		assert net.wsa_error(1).str() == '1'
	}
}

// A failed dial exposes a stable net error code so callers can distinguish a
// refused connection from a timeout without parsing platform-specific messages.
// The native socket error remains available in the diagnostic text.

// free_port returns a port on 127.0.0.1, that nothing is listening on, so that
// dialing it fails fast and deterministically (ECONNREFUSED: 111 on Linux, 61
// on macOS, WSAECONNREFUSED 10061 on Windows).
fn free_port() !int {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := l.addr()!.port()!
	l.close()!
	return port
}

fn test_dial_tcp_failure_preserves_the_error_code() {
	port := free_port()!
	mut conn := net.dial_tcp('127.0.0.1:${port}') or {
		assert err.code() == net.err_connection_refused.code(), 'dial_tcp should classify a refused connection, got: ${err}'
		assert err.msg().contains('dial_tcp failed for address'), 'unexpected message: ${err}'
		assert err.msg().contains('socket code:'), 'missing native socket error: ${err}'
		return
	}
	conn.close() or {}
	assert false, 'dialing a port, that nothing listens on, should have failed'
}

fn test_dial_tcp_with_bind_failure_preserves_the_error_code() {
	port := free_port()!
	mut conn := net.dial_tcp_with_bind('127.0.0.1:${port}', '0.0.0.0:0') or {
		assert err.code() == net.err_connection_refused.code(), 'dial_tcp_with_bind should classify a refused connection, got: ${err}'
		assert err.msg().contains('dial_tcp_with_bind failed for address'), 'unexpected message: ${err}'
		assert err.msg().contains('socket code:'), 'missing native socket error: ${err}'
		return
	}
	conn.close() or {}
	assert false, 'dialing a port, that nothing listens on, should have failed'
}

fn test_validate() {
	assert net.validate_port(0)! == 0
	assert net.validate_port(1)! == 1
	assert net.validate_port(0xFFFF)! == 0xFFFF
	if _ := net.validate_port(0xFFFF + 1) {
		assert false
	} else {
		assert true
	}
	if x := net.validate_port(-2) {
		dump(x)
		assert false
	} else {
		assert true
	}
}

fn test_resolve() {
	x := net.resolve_addrs_fuzzy('[::1]:10093', .udp)!
	assert x.len > 0
	assert x[0].str() == '[::1]:10093'
	assert x[0].port()! == 10093
}

fn test_resolve_port_without_brackets() {
	x := net.resolve_addrs_fuzzy('::1:48872', .udp)!
	assert x.len > 0
	assert x[0].port()! == 48872
}

fn test_resolve_invalid_host_reports_getaddrinfo_error() {
	if _ := net.resolve_addrs_fuzzy('definitely-not-a-real-hostname-for-v-tests.invalid:12345',
		.tcp)
	{
		assert false
	} else {
		msg := err.msg()
		$if windows {
			assert msg.len > 0
		} $else {
			assert msg.starts_with('net: getaddrinfo failed:')
			assert !msg.contains('socket error')
		}
	}
}

const deadline_fallback_timeout = $if windows { 20 * time.millisecond } $else { 10 * time.millisecond }
const deadline_delay_margin = deadline_fallback_timeout

fn tcp_write_after_deadline_delay(addr string, read_ready chan bool) ! {
	time.sleep(deadline_fallback_timeout + deadline_delay_margin)
	mut client := net.dial_tcp(addr)!
	defer {
		client.close() or {}
	}
	select {
		_ := <-read_ready {
		}
		2 * time.second {
			return error('TCP reader did not become ready')
		}
	}
	time.sleep(deadline_fallback_timeout + deadline_delay_margin)
	client.write_string('future')!
}

fn test_far_future_tcp_deadlines_allow_delayed_readiness() ! {
	deadline := time.parse_iso8601('9999-12-31T23:59:59Z')!
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	listener.set_accept_timeout(deadline_fallback_timeout)
	listener.set_accept_deadline(deadline)
	read_ready := chan bool{cap: 1}
	writer := spawn tcp_write_after_deadline_delay(listener.addr()!.str(), read_ready)
	mut server := listener.accept()!
	defer {
		server.close() or {}
	}
	server.set_read_timeout(deadline_fallback_timeout)
	server.set_read_deadline(deadline)
	mut buf := []u8{len: 16}
	read_ready <- true
	read := server.read(mut buf)!
	writer.wait()!
	assert buf[..read].bytestr() == 'future'
	assert listener.accept_deadline()! == deadline
	assert server.read_deadline()! == deadline
}

fn udp_write_after_deadline_delay(addr string, payload string, delay time.Duration) ! {
	time.sleep(delay)
	mut sender := net.dial_udp(addr)!
	defer {
		sender.close() or {}
	}
	sender.write_string(payload)!
}

struct UdpDeadlineResult {
	payload  string
	deadline time.Time
}

fn read_udp_after_timeout(use_default_timeout bool, deadline time.Time, payload string) !UdpDeadlineResult {
	mut listener := net.listen_udp('127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	if !use_default_timeout {
		listener.set_read_timeout(deadline_fallback_timeout)
	}
	listener.set_read_deadline(deadline)
	mut buf := []u8{len: payload.len}
	// Deliver the packet after the configured timeout would have expired.
	delay := listener.read_timeout() + deadline_delay_margin
	writer := spawn udp_write_after_deadline_delay(listener.sock.address()!.str(), payload, delay)
	read, _ := listener.read(mut buf)!
	writer.wait()!
	return UdpDeadlineResult{
		payload:  buf[..read].bytestr()
		deadline: listener.read_deadline()!
	}
}

fn test_far_future_udp_deadlines_allow_delayed_readiness() ! {
	deadline := time.parse_iso8601('9999-12-31T23:59:59Z')!
	payload := 'future udp packet'
	mut readers := []thread !UdpDeadlineResult{cap: 2}
	for use_default_timeout in [true, false] {
		readers << spawn read_udp_after_timeout(use_default_timeout, deadline, payload)
	}
	results := readers.wait()!
	for result in results {
		assert result.payload == payload
		assert result.deadline == deadline
	}
}
