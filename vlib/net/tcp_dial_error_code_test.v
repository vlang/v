import net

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
