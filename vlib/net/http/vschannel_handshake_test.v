module http

import net
import net.mbedtls
import time

const handshake_fallback_cert = @VEXEROOT +
	'/vlib/net/websocket/tests/autobahn/fuzzing_server_wss/config/server.crt'
const handshake_fallback_key = @VEXEROOT +
	'/vlib/net/websocket/tests/autobahn/fuzzing_server_wss/config/server.key'

fn test_vschannel_fallback_is_only_for_invalid_token_during_handshake() {
	status := -2146893048
	assert vschannel_handshake_retry_allowed(vschannel_handshake_error(status))
	assert vschannel_handshake_error(status).code() == status
	assert vschannel_handshake_error(status).msg() == vschannel_request_error(status).msg()
	// The same status while sending or reading application data is not replayable.
	assert !vschannel_handshake_retry_allowed(vschannel_request_error(status))
	for other in [0, -2146893019, -2146893022, -2146893042, -2146893044] {
		assert !vschannel_handshake_retry_allowed(vschannel_handshake_error(other))
	}
}

fn handshake_fallback_server(mut listener mbedtls.SSLListener) !string {
	defer {
		listener.shutdown() or {}
	}
	mut conn := listener.accept_with_timeouts(5 * time.second, 5 * time.second)!
	defer {
		conn.shutdown() or {}
	}
	conn.set_read_timeout(5 * time.second)
	mut data := []u8{}
	mut buf := []u8{len: 4096}
	for {
		n := conn.read(mut buf)!
		if n <= 0 {
			return error('request closed')
		}
		data << buf[..n]
		if data.bytestr().contains('\r\n\r\npayload') {
			break
		}
	}
	conn.write_string('HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok')!
	return data.bytestr()
}

fn test_vschannel_handshake_retry_preserves_request_and_validation() {
	for validate in [false, true] {
		mut reserved := net.listen_tcp(.ip, '127.0.0.1:0')!
		port := reserved.addr()!.port()!
		reserved.close()!
		mut listener := mbedtls.new_ssl_listener('127.0.0.1:${port}', mbedtls.SSLConnectConfig{
			cert:     handshake_fallback_cert
			cert_key: handshake_fallback_key
			validate: false
		})!
		server := spawn handshake_fallback_server(mut listener)
		mut req := Request{
			validate:     validate
			enable_http2: false
			max_retries:  1
			read_timeout: 5 * time.second
		}
		req.header.add_custom('X-Fallback-Probe', 'preserved')!
		response := vschannel_retry_handshake(&req, port, .post, '127.0.0.1', '/probe?q=1',
			'payload', req.header, vschannel_handshake_error(-2146893048)) or {
			server.wait() or {}
			assert validate, 'validation disabled must allow the local self-signed certificate: ${err}'
			continue
		}
		assert !validate, 'fallback must retain certificate validation'
		assert response.body == 'ok'
		request := server.wait()!
		assert request.starts_with('POST /probe?q=1 HTTP/1.1\r\n')
		assert request.contains('X-Fallback-Probe: preserved\r\n')
		assert request.ends_with('\r\n\r\npayload')
	}
}

fn test_vschannel_retry_does_not_replay_post_send_or_certificate_errors() {
	// SEC_E_INVALID_TOKEN keeps its code; SEC_E_UNTRUSTED_ROOT is a certificate
	// rejection, reported with the code net.mbedtls uses for one.
	codes := [-2146893048, net.err_tls_certificate_invalid_code]
	for i, err in [vschannel_request_error(-2146893048), vschannel_handshake_error(-2146893019)] {
		vschannel_retry_handshake(&Request{ max_retries: 1 }, 1, .post, '127.0.0.1', '/',
			'payload', Header{}, err) or {
			assert err.code() == codes[i]
			continue
		}
		assert false, 'a non-handshake invalid token or certificate error must propagate'
	}
}

fn serve_response_buffer_growth(mut listener mbedtls.SSLListener, body []u8) bool {
	defer {
		listener.shutdown() or {}
	}
	mut conn := listener.accept_with_timeout(5 * time.second) or { return false }
	defer {
		conn.shutdown() or {}
	}
	conn.set_read_timeout(5 * time.second)
	mut request := []u8{}
	mut buf := []u8{len: 2048}
	for !request.bytestr().contains('\r\n\r\n') {
		n := conn.read(mut buf) or { return false }
		if n <= 0 || request.len + n > 8192 {
			return false
		}
		request << buf[..n]
	}
	header := 'HTTP/1.1 200 OK\r\nContent-Length: ${body.len}\r\nConnection: close\r\n\r\n'
	conn.write_string(header) or { return false }
	mut offset := 0
	for offset < body.len {
		end := if offset + 4096 < body.len { offset + 4096 } else { body.len }
		n := conn.write(body[offset..end]) or { return false }
		if n <= 0 {
			return false
		}
		offset += n
	}
	return true
}

fn check_response_buffer_growth(enable_http2 bool) ! {
	mut port_listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := port_listener.addr()!.port()!
	port_listener.close()!
	mut listener := mbedtls.new_ssl_listener('127.0.0.1:${port}', mbedtls.SSLConnectConfig{
		cert:           @VEXEROOT + '/vlib/net/websocket/tests/autobahn/fuzzing_server_wss/config/server.crt'
		cert_key:       @VEXEROOT + '/vlib/net/websocket/tests/autobahn/fuzzing_server_wss/config/server.key'
		validate:       false
		alpn_protocols: ['http/1.1']
	})!
	// Exceed SChannel's initial 44000-byte buffer and include all byte values.
	body := []u8{len: 128 * 1024 + 17, init: u8(index % 256)}
	server := spawn serve_response_buffer_growth(mut listener, body)
	defer {
		assert server.wait()
	}
	req := Request{
		validate:      false
		enable_http2:  enable_http2
		read_timeout:  5 * time.second
		write_timeout: 5 * time.second
		max_retries:   1
	}
	// Exercise the one-shot backend and its ALPN-to-HTTP/1.1 fallback directly.
	resp := req.ssl_do(port, .get, '127.0.0.1', '/', '', Header{})!
	assert resp.status_code == 200
	assert resp.body.bytes() == body
}

fn test_response_buffer_growth_http1() ! {
	check_response_buffer_growth(false)!
}

fn test_response_buffer_growth_http1_alpn_fallback() ! {
	check_response_buffer_growth(true)!
}
