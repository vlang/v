module http

import net
import net.mbedtls
import time

// These tests send a fatal TLS alert from the server after it has read the
// request, the case where a certificate verdict reaches vschannel through a read
// on an open connection and not through its handshake. SChannel reports
// unknown_ca (48) as SEC_E_UNTRUSTED_ROOT (0x80090325), a certificate rejection,
// and handshake_failure (40) as SEC_E_ILLEGAL_MESSAGE, which says nothing about a
// certificate. They test the vschannel backend, so under -d no_vschannel their
// bodies do not run.

fn C.mbedtls_ssl_send_alert_message(ssl &C.mbedtls_ssl_context, level u8, message u8) int

const alert_test_cert_path = @VEXEROOT + '/examples/ssl_server/cert/server.crt'
const alert_test_key_path = @VEXEROOT + '/examples/ssl_server/cert/server.key'
const alert_test_level_fatal = u8(2)
const alert_test_unknown_ca = u8(48)
const alert_test_untrusted_root = '0x80090325'
// alert_test_max_accepts bounds the connections a server accepts. It is above
// the attempts one fetch makes, so a client that retries is counted, not blocked.
const alert_test_max_accepts = 16

struct AlertTestServer {
	alert u8
	// answered is how many requests on each connection get a reply before the
	// next one gets the alert.
	answered int
	alpn     []string
}

// start returns the server's port and a channel that gets one value for each
// connection it accepts. The value is sent once the TLS handshake is done and
// before the request is read, so a client that has received the alert has been
// counted.
fn (s AlertTestServer) start() !(int, chan int) {
	mut port_listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := port_listener.addr()!.port()!
	port_listener.close()!
	mut listener := mbedtls.new_ssl_listener('127.0.0.1:${port}', mbedtls.SSLConnectConfig{
		cert:           alert_test_cert_path
		cert_key:       alert_test_key_path
		validate:       false
		alpn_protocols: s.alpn
	})!
	accepted := chan int{cap: alert_test_max_accepts}
	spawn serve_alert_test_server(mut listener, s, accepted)
	return port, accepted
}

fn serve_alert_test_server(mut listener mbedtls.SSLListener, s AlertTestServer, accepted chan int) {
	for i in 0 .. alert_test_max_accepts {
		mut conn := listener.accept() or { return }
		accepted <- i + 1
		answer_then_alert(mut conn, s)
	}
}

fn answer_then_alert(mut conn mbedtls.SSLConn, s AlertTestServer) {
	defer {
		conn.shutdown() or {}
	}
	mut buf := []u8{len: 4096}
	for i := 0; true; i++ {
		n := conn.read(mut buf) or { return }
		if n <= 0 {
			return
		}
		if i < s.answered {
			conn.write_string('HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok') or { return }
			continue
		}
		C.mbedtls_ssl_send_alert_message(&conn.ssl, alert_test_level_fatal, s.alert)
		// Keep the connection open until the client ends it. Closing at once can
		// make a client that is still writing (the HTTP/2 client sends its
		// frames in several writes) fail that write before it reads the alert,
		// and a failed write carries no certificate status.
		for {
			m := conn.read(mut buf) or { return }
			if m <= 0 {
				return
			}
		}
	}
}

fn alert_test_url(port int) string {
	return 'https://localhost:${port}/'
}

// assert_certificate_rejection checks that a fetch ended with the certificate
// code, that the message keeps the SChannel status, and that the request went
// out on one connection only.
fn assert_certificate_rejection(err IError, accepted chan int) {
	assert err.code() == net.err_tls_certificate_invalid_code, 'expected a certificate rejection, got ${err.code()}: ${err.msg()}'
	assert err.msg().contains(alert_test_untrusted_root), err.msg()
	assert accepted.len == 1, 'the request was retried on ${accepted.len} connections'
}

// AlertRoute names the ways a fetch reaches a fresh vschannel connection.
enum AlertRoute {
	// pooled is Transport.round_trip's HTTP/1.1 route.
	pooled
	// one_shot is vschannel_h1_do, with connection reuse disabled.
	one_shot
	// http2_no_alpn is the pooled route with HTTP/2 enabled, on a server that
	// offers no ALPN: it speaks HTTP/1.1 on the connection its probe opened.
	http2_no_alpn
	// one_shot_http2 is vschannel_h2_do on a server that selects h2, so the
	// alert arrives through VSchannelH2Transport.read.
	one_shot_http2
}

struct AlertRow {
	alert  u8
	status u32
}

// alert_rows are the alerts the README names, with the SChannel status each
// gives. 48 names a certificate problem; 40, 49 and 51 name none.
const alert_rows = [
	AlertRow{48, 0x80090325},
	AlertRow{40, 0x80090326},
	AlertRow{49, 0x8009030c},
	AlertRow{51, 0x80090330},
]

fn alert_route_fetch(route AlertRoute, port int) !Response {
	return match route {
		.pooled {
			fetch(url: alert_test_url(port), validate: false)
		}
		.one_shot {
			fetch(url: alert_test_url(port), validate: false, disable_connection_reuse: true)
		}
		.http2_no_alpn {
			fetch(url: alert_test_url(port), validate: false, enable_http2: true)
		}
		.one_shot_http2 {
			fetch(
				url:                      alert_test_url(port)
				validate:                 false
				enable_http2:             true
				disable_connection_reuse: true
			)
		}
	}
}

// Each row of this table backs a sentence of the README section "Windows TLS
// handshake compatibility": a certificate alert gives the certificate code with
// its status on one connection, on every route. An alert that names no
// certificate is retried; a one-shot HTTP/1.1 request keeps its status as the
// code and in the message, and the other routes report only that the read
// failed.
fn test_vschannel_alert_after_request_by_route_and_alert() {
	$if !no_vschannel ? {
		for route in [AlertRoute.pooled, .one_shot, .http2_no_alpn, .one_shot_http2] {
			for row in alert_rows {
				port, accepted := AlertTestServer{
					alert: row.alert
					alpn:  if route == .one_shot_http2 { ['h2'] } else { []string{} }
				}.start()!
				where := 'route ${route}, alert ${row.alert}'
				status := '0x${row.status.hex()}'
				alert_route_fetch(route, port) or {
					if row.alert == alert_test_unknown_ca {
						assert err.code() == net.err_tls_certificate_invalid_code, '${where}: ${err.code()}: ${err.msg()}'
						assert err.msg().contains(status), '${where}: ${err.msg()}'
						assert accepted.len == 1, '${where}: retried on ${accepted.len} connections'
						continue
					}
					assert accepted.len > 1, '${where}: not retried, error: ${err.msg()}'
					if route == .one_shot {
						assert err.code() == int(i32(row.status)), '${where}: ${err.code()}: ${err.msg()}'
						assert err.msg().contains(status), '${where}: ${err.msg()}'
					} else {
						assert err.code() == 0, '${where}: ${err.code()}: ${err.msg()}'
						assert err.msg().contains('vschannel_read failed'), '${where}: ${err.msg()}'
						assert !err.msg().contains(status), '${where}: ${err.msg()}'
					}
					continue
				}
				assert false, '${where}: expected the alert to fail the request'
			}
		}
	}
}

// A reused pooled connection that fails is redialed once, for a connection the
// server closed while it was idle. A certificate rejection must not be: here the
// second connection would answer, so a redial hides the rejection.
fn test_vschannel_alert_on_reused_connection_is_not_redialed() {
	$if !no_vschannel ? {
		port, accepted := AlertTestServer{
			alert:    alert_test_unknown_ca
			answered: 1
		}.start()!
		first := fetch(url: alert_test_url(port), validate: false)!
		assert first.body == 'ok'
		fetch(url: alert_test_url(port), validate: false) or {
			assert_certificate_rejection(err, accepted)
			return
		}
		assert false, 'expected the alert on the reused connection to fail the request, connections: ${accepted.len}'
	}
}

// With HTTP/2 enabled, the first request learns that the origin speaks
// HTTP/1.1, and the second skips the HTTP/2 path and reuses the pooled
// connection in round_trip's own loop.
fn test_vschannel_alert_on_reused_connection_with_http2_enabled_is_not_redialed() {
	$if !no_vschannel ? {
		port, accepted := AlertTestServer{
			alert:    alert_test_unknown_ca
			answered: 1
		}.start()!
		first := fetch(url: alert_test_url(port), validate: false, enable_http2: true)!
		assert first.body == 'ok'
		fetch(url: alert_test_url(port), validate: false, enable_http2: true) or {
			assert_certificate_rejection(err, accepted)
			return
		}
		assert false, 'expected the alert on the reused connection to fail the request, connections: ${accepted.len}'
	}
}

// h2_use_h1_pool_or_dial serves a request that waited behind another request's
// HTTP/2 dial to an origin that turned out to speak HTTP/1.1. Like round_trip,
// it redials a pooled connection that fails, and must not for a certificate
// rejection. Which request waits depends on timing, so the test calls it
// directly, with a connection that round_trip left in the pool.
fn test_vschannel_alert_in_h2_use_h1_pool_or_dial_is_not_redialed() {
	$if !no_vschannel ? {
		port, accepted := AlertTestServer{
			alert:    alert_test_unknown_ca
			answered: 1
		}.start()!
		host := 'localhost'
		req := prepare(url: alert_test_url(port), validate: false)!
		mut t := new_transport()
		first := t.round_trip(req, .get, 'https', host, port, '/', '', req.header)!
		assert first.body == 'ok'
		key := transport_pool_key(req, 'https', host, port)
		raw := req.build_request_headers_opts(.get, host, port, 443, '/', '', req.header,
			false)!
		t.h2_use_h1_pool_or_dial(req, key, raw, .get, host, port, '/', '', req.header) or {
			assert_certificate_rejection(err, accepted)
			return
		}
		assert false, 'expected the alert on the pooled connection to fail the request, connections: ${accepted.len}'
	}
}

// The read and write errors keep a timeout and other statuses as they were, and
// turn a certificate rejection into the certificate code with the status.
fn test_vschannel_read_and_write_errors_classify_a_certificate_status() {
	untrusted_root := int(i32(u32(0x80090325)))
	timed_out := int(net.WsaError.wsaetimedout)
	reset := int(net.WsaError.wsaeconnreset)
	for err in [vschannel_read_error(untrusted_root, true), vschannel_read_error(untrusted_root,
		false), vschannel_write_status_error(untrusted_root)] {
		assert err.code() == net.err_tls_certificate_invalid_code, err.msg()
		assert err.msg().contains(alert_test_untrusted_root), err.msg()
	}
	assert vschannel_read_error(timed_out, true).msg() == 'http: vschannel read timed out'
	assert vschannel_read_error(timed_out, false).msg() == 'http: vschannel_read failed'
	assert vschannel_read_error(reset, true).msg() == 'http: vschannel_read failed'
	assert vschannel_read_error(reset, true).code() == 0
	assert vschannel_write_status_error(timed_out).code() == net.err_timed_out_code
	assert vschannel_write_status_error(reset).msg() == 'http: vschannel_write failed'
	assert vschannel_write_status_error(reset).code() == 0
}

// alert_test_read_timeout is the read timeout of the timeout tests below, whose
// server finishes the handshake and then sends nothing.
const alert_test_read_timeout = 300 * time.millisecond

// A pooled HTTP/2 connection's reader treats a read that times out as an idle
// connection and keeps it (is_transport_timeout_error); any other read error
// closes it. So the pooled read must report a timeout as one.
fn test_vschannel_pooled_read_reports_a_timeout() {
	$if !no_vschannel ? {
		port, _ := AlertTestServer{
			alert: alert_test_unknown_ca
		}.start()!
		mut t := new_vschannel_pooled_transport('localhost', port, false, []string{},
			alert_test_read_timeout, time.second)!
		defer {
			t.close()
		}
		mut buf := []u8{len: 64}
		t.read(mut buf) or {
			assert err.msg() == 'http: vschannel read timed out'
			assert is_transport_timeout_error(err), err.msg()
			return
		}
		assert false, 'expected the read to time out'
	}
}

// A one-shot HTTP/2 read keeps the plain message for a timeout, as it did before
// it learned to report a certificate status.
fn test_vschannel_one_shot_http2_read_keeps_its_timeout_message() {
	$if !no_vschannel ? {
		port, _ := AlertTestServer{
			alert: alert_test_unknown_ca
		}.start()!
		mut ctx := C.new_tls_context()
		C.vschannel_init(&ctx, C.BOOL(0))
		wide_host := 'localhost'.to_wide()
		defer { unsafe { free(wide_host) } }
		assert C.vschannel_h2_connect(&ctx, port, wide_host) == 0
		defer {
			C.vschannel_cleanup(&ctx)
		}
		vschannel_set_timeouts(&ctx, alert_test_read_timeout, time.second)
		mut tr := VSchannelH2Transport{
			ctx: &ctx
		}
		mut buf := []u8{len: 64}
		tr.read(mut buf) or {
			assert err.msg() == 'http: vschannel_read failed'
			assert err.code() == 0
			return
		}
		assert false, 'expected the read to time out'
	}
}
