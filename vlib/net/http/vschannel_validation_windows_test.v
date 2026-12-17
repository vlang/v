module http

import net
import net.mbedtls
import time

const vschannel_test_cert_path = @VEXEROOT +
	'/vlib/net/websocket/tests/autobahn/fuzzing_server_wss/config/server.crt'
const vschannel_test_key_path = @VEXEROOT +
	'/vlib/net/websocket/tests/autobahn/fuzzing_server_wss/config/server.key'
// vschannel_test_untrusted_ca_path is a trust anchor that did not issue the
// server's certificate. With -d no_vschannel the client is net.mbedtls, which
// does not read the Windows certificate store: `validate: true` without
// `verify` fails in SSLConn.init before it dials (no store found, or a bundle
// named by SSL_CERT_FILE it cannot parse), so the rejection under test would
// never be reached. The vschannel backend ignores
// `verify` and validates against the Windows certificate store.
const vschannel_test_untrusted_ca_path = @VEXEROOT + '/vlib/net/testdata/localhost_test_cert.pem'
// vschannel_test_server_timeout bounds how long a test waits for the server's
// single connection to finish, so a client that fails before it connects ends
// the test with an error instead of leaving it blocked.
const vschannel_test_server_timeout = time.Duration(30 * time.second)

fn start_vschannel_test_https_server() !(int, chan bool) {
	mut port_listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := port_listener.addr()!.port()!
	port_listener.close()!
	mut listener := mbedtls.new_ssl_listener('127.0.0.1:${port}', mbedtls.SSLConnectConfig{
		cert:     vschannel_test_cert_path
		cert_key: vschannel_test_key_path
		validate: false
	})!
	request_seen := chan bool{cap: vschannel_test_https_max_accepts}
	spawn serve_vschannel_test_https_server(mut listener, request_seen)
	return port, request_seen
}

// serve_vschannel_test_https_server accepts one connection, then returns
// (triggering the deferred listener.shutdown()). Every configuration --
// including native Windows without -d no_vschannel -- reuses the ALPN probe
// connection directly for an h2-enabled request that turns out to be
// h1-only (h2_dial_probe_vschannel/h2_dial_probe_ssl's vsc_probe/ssl_probe,
// #27879), so exactly one connection is ever made here.
//
// Deliberately bounded rather than an unbounded loop: a client that aborts
// mid-handshake (what the mbedtls client does in the certificate-rejection
// test below) fails INSIDE accept() itself (which performs the full TCP
// accept AND handshake as one blocking call, per SSLListener.accept's
// implementation) -- listener.shutdown() only frees the LISTENING socket, so
// it cannot unblock an accept() already stuck processing one specific
// connection's handshake. The vschannel client validates the certificate only
// after the handshake completes (SCH_CRED_MANUAL_CRED_VALIDATION), so there
// accept() succeeds and the connection closes before any request is sent.
// Either way the server's part of the rejection is its first connection.
//
// For each connection the server sends on `request_seen` whether an HTTP
// request arrived on it.
const vschannel_test_https_max_accepts = 1

fn serve_vschannel_test_https_server(mut listener mbedtls.SSLListener, request_seen chan bool) {
	defer {
		listener.shutdown() or {}
	}
	for _ in 0 .. vschannel_test_https_max_accepts {
		mut conn := listener.accept() or {
			request_seen <- false
			return
		}
		request_seen <- serve_vschannel_test_https_conn(mut conn)
	}
}

// serve_vschannel_test_https_conn answers one request and returns whether a
// request arrived before the connection closed.
fn serve_vschannel_test_https_conn(mut conn mbedtls.SSLConn) bool {
	defer {
		conn.shutdown() or {}
	}
	mut request_buf := []u8{len: 2048}
	n := conn.read(mut request_buf) or { return false }
	if n <= 0 {
		return false
	}
	conn.write_string('HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok') or {
		return true
	}
	return true
}

// wait_vschannel_test_server returns whether the server's connection carried
// an HTTP request, or an error when no client reached the server in time.
fn wait_vschannel_test_server(request_seen chan bool) !bool {
	select {
		seen := <-request_seen {
			return seen
		}
		vschannel_test_server_timeout {
			return error('no TLS client reached the test server within ${vschannel_test_server_timeout.seconds()} s')
		}
	}
	return error('select on the test server ended without a result')
}

fn test_vschannel_accepts_self_signed_certificate_when_validation_is_disabled() {
	port, request_seen := start_vschannel_test_https_server()!
	resp := fetch(
		url:      'https://127.0.0.1:${port}/'
		validate: false
	)!
	assert wait_vschannel_test_server(request_seen)!
	assert resp.status_code == 200
	assert resp.body == 'ok'
}

fn test_vschannel_rejects_self_signed_certificate_when_validation_is_enabled() {
	port, request_seen := start_vschannel_test_https_server()!
	fetch(
		url:      'https://127.0.0.1:${port}/'
		validate: true
		verify:   vschannel_test_untrusted_ca_path
	) or {
		fetch_err := err.msg()
		// The client must reject the certificate on the connection, not fail
		// before it connects: the server has to have seen that connection end
		// without a request.
		seen := wait_vschannel_test_server(request_seen) or {
			assert false, 'fetch failed before reaching the server (${fetch_err}): ${err}'
			return
		}
		assert !seen, 'fetch failed (${fetch_err}) after it sent its request over the untrusted connection'
		return
	}
	assert false, 'expected certificate validation to reject the self-signed certificate'
}
