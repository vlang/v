module http

import net
import net.mbedtls
import time

// The server's certificate names `localhost` and was issued by
// vschannel_test_trusted_ca_path, so a client that connects to `localhost`
// passes the hostname check, and whether it accepts the certificate depends
// only on the trust anchor it is given.
const vschannel_test_cert_path = @VEXEROOT + '/examples/ssl_server/cert/server.crt'
const vschannel_test_key_path = @VEXEROOT + '/examples/ssl_server/cert/server.key'
const vschannel_test_trusted_ca_path = @VEXEROOT + '/examples/ssl_server/cert/ca.crt'
// vschannel_test_untrusted_ca_path is a trust anchor that did not issue the
// server's certificate. With -d no_vschannel the client is net.mbedtls: given
// `verify`, it trusts only this file. Without `verify` it would look up the
// machine's trust store (SSL_CERT_FILE, then SSL_CERT_DIR, then the Windows
// ROOT store), and a store it cannot read or parse fails SSLConn.init before it
// dials, so the test would depend on the machine. The vschannel backend
// validates against the Windows certificate store, which does not hold the
// server's issuer either, and reads `verify` only when its handshake fails with
// SEC_E_INVALID_TOKEN and it redoes the request through net.ssl (net.mbedtls
// by default).
const vschannel_test_untrusted_ca_path = @VEXEROOT + '/vlib/net/testdata/localhost_test_cert.pem'
const vschannel_test_url_host = 'localhost'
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
// request arrived on it. A connection that ends without a request for any
// reason reads as false, so the rejection test also checks why fetch failed:
// the error's code.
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

fn test_vschannel_accepts_untrusted_certificate_when_validation_is_disabled() {
	port, request_seen := start_vschannel_test_https_server()!
	resp := fetch(
		url:      'https://${vschannel_test_url_host}:${port}/'
		validate: false
	)!
	assert wait_vschannel_test_server(request_seen)!
	assert resp.status_code == 200
	assert resp.body == 'ok'
}

// test_vschannel_accepts_certificate_from_trusted_issuer_when_validation_is_enabled
// is the control for the rejection test below: the same server, URL and
// `validate: true`, with the issuer as the trust anchor, must succeed. It runs
// only with -d no_vschannel, because the vschannel backend does not take the
// issuer from `verify` and the issuer is not in the Windows certificate store.
// So no test here shows that vschannel accepts a good certificate: a vschannel
// build that rejected every certificate while validating would still pass this
// file.
fn test_vschannel_accepts_certificate_from_trusted_issuer_when_validation_is_enabled() {
	$if no_vschannel ? {
		port, request_seen := start_vschannel_test_https_server()!
		resp := fetch(
			url:      'https://${vschannel_test_url_host}:${port}/'
			validate: true
			verify:   vschannel_test_trusted_ca_path
		)!
		assert wait_vschannel_test_server(request_seen)!
		assert resp.status_code == 200
		assert resp.body == 'ok'
	}
}

fn test_vschannel_rejects_certificate_from_untrusted_issuer_when_validation_is_enabled() {
	port, request_seen := start_vschannel_test_https_server()!
	fetch(
		url:      'https://${vschannel_test_url_host}:${port}/'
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
		// Both backends give a certificate rejection this code, and fetch does
		// not retry it, so the error is the rejection itself and not the result
		// of a later attempt against a server that has stopped accepting.
		// On the vschannel backend this also shows that the rejection came from
		// vschannel and not from its net.mbedtls fallback: the fallback would need a
		// second connection, which the server does not accept, so it would fail to
		// connect instead.
		assert err.code() == net.err_tls_certificate_invalid_code, 'fetch failed for another reason: ${fetch_err}'
		$if !no_vschannel ? {
			// The README says the message keeps the Schannel status.
			assert fetch_err.contains('vschannel request failed: 0x'), fetch_err
		}
		return
	}
	assert false, 'expected certificate validation to reject a certificate from an untrusted issuer'
}
