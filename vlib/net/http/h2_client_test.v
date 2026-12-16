module http

import compress.gzip
import net
import net.mbedtls
import time

// Tests for the HTTP/2 <-> net.http conversion glue (h2_client.v). The
// request/response conversions are pure and need no socket; the end-to-end
// positive fetch test uses a loopback TLS server. Only the external-server
// interoperability smoke test requires `-d network`.

fn test_to_h2_request_pseudo_headers_and_body() {
	req := Request{
		user_agent: 'v.http'
	}
	h2req := req.to_h2_request(.post, 'example.com', '/p?q=1', 'hello', new_header())
	assert h2req.method == 'POST'
	assert h2req.scheme == 'https'
	assert h2req.authority == 'example.com'
	assert h2req.path == '/p?q=1'
	assert h2req.body.bytestr() == 'hello'
	// user-agent (from the request) and a synthesized content-length.
	assert h2req.headers.any(it.name == 'user-agent' && it.value == 'v.http')
	assert h2req.headers.any(it.name == 'content-length' && it.value == '5')
}

fn test_to_h2_request_lowercases_and_keeps_custom_headers() {
	mut h := new_header()
	h.add_custom('Accept', 'application/json') or {}
	h.add(.content_type, 'text/plain')
	req := Request{}
	h2req := req.to_h2_request(.get, 'h.example', '/', '', h)
	assert h2req.headers.any(it.name == 'accept' && it.value == 'application/json')
	assert h2req.headers.any(it.name == 'content-type' && it.value == 'text/plain')
	assert h2req.headers.any(it.name == 'content-length' && it.value == '0')
}

fn test_to_h2_request_does_not_add_content_length_to_trace() {
	req := Request{}
	h2req := req.to_h2_request(.trace, 'h.example', '/', '', new_header())
	assert !h2req.headers.any(it.name == 'content-length')
}

fn test_to_h2_request_deduplicates_header_name_casing() {
	mut h := new_header()
	h.add_custom('X-Foo', 'a')!
	h.add_custom('x-foo', 'b')!
	req := Request{}
	h2req := req.to_h2_request(.get, 'h.example', '/', '', h)
	values := h2req.headers.filter(it.name == 'x-foo')
	assert values.len == 2
	assert values[0].value == 'a'
	assert values[1].value == 'b'
}

fn test_to_h2_request_strips_hop_by_hop_and_host() {
	mut h := new_header()
	h.add(.connection, 'keep-alive')
	h.add(.host, 'example.com')
	h.add_custom('Transfer-Encoding', 'chunked') or {}
	req := Request{}
	h2req := req.to_h2_request(.get, 'example.com', '/', '', h)
	assert !h2req.headers.any(it.name == 'connection')
	assert !h2req.headers.any(it.name == 'host')
	assert !h2req.headers.any(it.name == 'transfer-encoding')
}

fn test_to_h2_request_te_only_trailers() {
	// RFC 9113 §8.2.2: TE may be sent on an HTTP/2 request but only with the
	// value 'trailers'; any other value must be dropped.
	req := Request{}
	mut h := new_header()
	h.add_custom('TE', 'gzip') or {}
	h2req := req.to_h2_request(.get, 'h.example', '/', '', h)
	assert !h2req.headers.any(it.name == 'te'), 'a non-trailers TE must be dropped'

	mut h2 := new_header()
	h2.add_custom('TE', 'trailers') or {}
	h2req2 := req.to_h2_request(.get, 'h.example', '/', '', h2)
	te := h2req2.headers.filter(it.name == 'te')
	assert te.len == 1 && te[0].value == 'trailers', 'te: trailers must be kept'
}

fn test_to_h2_request_collapses_cookies() {
	mut h := new_header()
	h.add(.cookie, 'a=1')
	req := Request{
		cookies: {
			'sid': 'abc'
		}
	}
	h2req := req.to_h2_request(.get, 'h.example', '/', '', h)
	cookie := h2req.headers.filter(it.name == 'cookie')
	assert cookie.len == 1
	// Both the request cookie map and the Cookie header value are present.
	assert cookie[0].value.contains('sid=abc')
	assert cookie[0].value.contains('a=1')
}

fn test_to_h2_request_preserves_present_empty_cookie_field() {
	mut h := new_header()
	h.add(.cookie, '')
	req := Request{}
	h2req := req.to_h2_request(.get, 'h.example', '/', '', h)
	cookie := h2req.headers.filter(it.name == 'cookie')
	assert cookie.len == 1
	assert cookie[0].value == ''
}

fn test_h2_response_to_http() {
	h2resp := H2ClientResponse{
		status:  200
		headers: [H2HeaderField{'content-type', 'text/plain'}, H2HeaderField{'x-foo', 'bar'}]
		body:    'hi'.bytes()
	}
	resp := h2_response_to_http(h2resp)!
	assert resp.status_code == 200
	assert resp.http_version == '2.0'
	assert resp.version() == .v2_0
	assert resp.body == 'hi'
	assert (resp.header.get_custom('content-type') or { '' }) == 'text/plain'
	assert (resp.header.get_custom('x-foo') or { '' }) == 'bar'
}

fn test_h2_authority_omits_default_port() {
	assert h2_authority('example.com', 443) == 'example.com'
	assert h2_authority('example.com', 0) == 'example.com'
	assert h2_authority('example.com', 8443) == 'example.com:8443'
	assert h2_authority('2001:db8::1', 443) == '[2001:db8::1]'
	assert h2_authority('2001:db8::1', 8443) == '[2001:db8::1]:8443'
}

const h2_fetch_body = 'local HTTP/2 response'

struct H2FetchHandler {}

fn (mut _ H2FetchHandler) handle(_ Request) Response {
	return Response{ status_code: 200, body: h2_fetch_body }
}

// Use mbedTLS explicitly for the test server so it can also exercise an
// OpenSSL or native Windows SChannel client.
fn h2_fetch_loopback_server(mut listener mbedtls.SSLListener, protocols chan string) {
	for _ in 0 .. 2 {
		mut conn := listener.accept_with_timeout(5 * time.second) or {
			protocols <- 'accept failed: ${err}'
			return
		}
		conn.set_read_timeout(5 * time.second)
		protocol := conn.negotiated_alpn()
		protocols <- protocol
		if protocol == 'h2' {
			mut transport := H2Transport(conn)
			mut handler := Handler(H2FetchHandler{})
			serve_h2_conn(mut transport, mut handler, '127.0.0.1') or {}
		} else {
			mut request := ''
			mut buf := []u8{len: 4096}
			for !request.contains('\r\n\r\n') {
				n := conn.read(mut buf) or { break }
				if n == 0 { break }
				request += buf[..n].bytestr()
			}
			conn.write_string('HTTP/1.1 200 OK\r\nContent-Length: ${h2_fetch_body.len}\r\nConnection: close\r\n\r\n${h2_fetch_body}') or {}
		}
		conn.shutdown() or {}
	}
}

// A controlled origin must negotiate HTTP/2 and return a known 200 body.
// Public servers can rate-limit CI, which says nothing about this contract.
fn test_http2_fetch_local_server() ! {
	mut port_listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := port_listener.addr()!.port()!
	port_listener.close()!
	mut listener := mbedtls.new_ssl_listener('127.0.0.1:${port}', mbedtls.SSLConnectConfig{
		cert:                   $embed_file('../testdata/localhost_test_cert.pem').to_string()
		cert_key:               $embed_file('../testdata/localhost_test_key.pem').to_string()
		in_memory_verification: true
		alpn_protocols:         ['h2', 'http/1.1']
	})!
	protocols := chan string{cap: 2}
	server := spawn h2_fetch_loopback_server(mut listener, protocols)
	defer {
		close_idle_connections()
		// Accepted TLS connections share configuration owned by the listener.
		server.wait()
		listener.shutdown() or {}
	}
	url := 'https://127.0.0.1:${port}/'
	plain := fetch(url: url, validate: false, read_timeout: 5 * time.second)!
	assert plain.version() == .v1_1
	assert plain.status_code == 200
	assert plain.body == h2_fetch_body
	plain_protocol := <-protocols
	assert plain_protocol in ['', 'http/1.1'], plain_protocol
	resp := fetch(url: url, validate: false, enable_http2: true, read_timeout: 5 * time.second)!
	assert resp.version() == .v2_0
	assert resp.status_code == 200
	assert resp.body.len > 0
	assert resp.body == h2_fetch_body
	protocol := <-protocols
	assert protocol == 'h2'
}

// Optional interoperability smoke: the remote origin controls its status.
// The positive status/body contract is asserted against the local server above.
fn test_http2_fetch_remote_server() ! {
	$if !network ? {
		return
	}
	plain := get('https://www.google.com/')!
	assert plain.version() == .v1_1
	resp := fetch(url: 'https://www.google.com/', enable_http2: true)!
	assert resp.version() == .v2_0
	server := resp.header.get(.server) or { '<absent>' }
	retry_after := resp.header.get(.retry_after) or { '<absent>' }
	via := resp.header.get(.via) or { '<absent>' }
	eprintln('remote HTTP/2 smoke: status=${resp.status_code}, server=${server}, retry-after=${retry_after}, via=${via}, body=${resp.body.len} bytes')
}

fn test_to_h2_request_authority_from_host_header() {
	mut h := new_header()
	h.add(.host, 'override.example:8443')
	req := Request{}
	// The URL host is origin.example, but an explicit Host header must win.
	h2req := req.to_h2_request(.get, 'origin.example', '/', '', h)
	assert h2req.authority == 'override.example:8443'
	assert !h2req.headers.any(it.name == 'host')
}

fn test_to_h2_request_trims_authority_from_host_header() {
	mut h := new_header()
	h.add(.host, ' override.example:8443 ')
	req := Request{}
	h2req := req.to_h2_request(.get, 'origin.example', '/', '', h)
	assert h2req.authority == 'override.example:8443'
}

fn test_h2_proxy_preserves_content_encoded_body() {
	compressed := gzip.compress('encoded upstream body'.bytes())!
	upstream := H2ClientResponse{
		status:  200
		headers: [H2HeaderField{'content-encoding', 'gzip'}]
		body:    compressed
	}
	assert h2_response_to_http(upstream)!.body == 'encoded upstream body'
	assert h2_response_to_http(upstream, raw_body: true)!.body.bytes() == compressed
}

fn test_h2_response_to_http_preserves_truncated_encoded_prefix() {
	compressed := gzip.compress('decoded body'.repeat(100).bytes())!
	partial := compressed[..compressed.len - 4]
	upstream := H2ClientResponse{
		status:         200
		headers:        [H2HeaderField{'content-encoding', 'gzip'}]
		body:           partial
		body_truncated: true
	}
	assert h2_response_to_http(upstream)!.body.bytes() == partial
}

fn test_h2_response_to_http_enforces_decoded_byte_limit() {
	compressed := gzip.compress('decoded body'.repeat(100).bytes())!
	upstream := H2ClientResponse{
		status:  200
		headers: [H2HeaderField{'content-encoding', 'gzip'}]
		body:    compressed
	}
	h2_response_to_http(upstream, max_total_decompressed_bytes: 32) or {
		assert err is ResponseDecompressionLimitError, err.msg()
		return
	}
	assert false, 'expected HTTP/2 decoded-byte limit to be enforced'
}

// End-to-end test for prior-knowledge cleartext HTTP/2 (RFC 9113 §3.4) on the
// plain (non-TLS) http.Server listener: a real TCP socket, driven with raw h2
// frames on one connection and a plain HTTP/1.1 request on another, against
// the same `enable_http2: true` server.
const h2c_atimeout = 500 * time.millisecond

struct H2cEchoHandler {}

fn (mut h H2cEchoHandler) handle(req Request) Response {
	mut resp_header := new_header()
	resp_header.add_custom('content-type', 'text/plain') or {}
	return Response{
		status_code: 200
		header:      resp_header
		body:        'h2c: ${req.method} ${req.url}'
	}
}

// server_h2c_frame_reader reads HTTP/2 frames one at a time off a real TCP
// connection, buffering any leftover bytes between frames. Same shape as
// h2_server_test.v's FrameReader, backed by net.TcpConn instead of the
// hermetic in-memory PipeEnd.
struct ServerH2cFrameReader {
mut:
	conn &net.TcpConn
	buf  []u8
}

fn (mut r ServerH2cFrameReader) next() !H2Frame {
	for {
		if r.buf.len >= h2_frame_header_len {
			hdr := h2_parse_frame_header(r.buf)!
			total := h2_frame_header_len + int(hdr.length)
			if r.buf.len >= total {
				f := h2_parse_frame(hdr, r.buf[h2_frame_header_len..total])!
				r.buf = r.buf[total..].clone()
				return f
			}
		}
		mut tmp := []u8{len: 4096}
		n := r.conn.read(mut tmp)!
		r.buf << tmp[..n]
	}
	return error('unreachable')
}

fn start_h2c_test_server(handler Handler) !(&Server, thread) {
	mut server := &Server{
		accept_timeout:       h2c_atimeout
		worker_num:           1
		handler:              handler
		addr:                 ''
		show_startup_message: false
		enable_http2:         true
	}
	t := start_h2c_listener(mut server, none)!
	return server, t
}

fn start_h2c_listener(mut server Server, observer ?fn (string)) !thread {
	ready := chan bool{}
	cancel := chan bool{cap: 1}
	server.on_running = fn [ready, cancel] (mut srv Server) {
		select {
			ready <- true {
			}
			_ := <-cancel {
				srv.stop()
			}
		}
	}
	t := if observe := observer {
		spawn server.listen_and_serve_with_head_observer(observe)
	} else {
		spawn server.listen_and_serve()
	}
	select {
		_ := <-ready {
		}
		time.second {
			// Stop a late listener before it enters the accept loop.
			cancel <- true
			t.wait()
			return error('h2c test server did not start')
		}
	}
	return t
}

// test_server_h2c_prior_knowledge drives a raw HTTP/2 client preface at a
// plain `enable_http2: true` listener and confirms it is served by the h2
// driver (try_serve_h2c in server_h2c.v), with no TLS involved at all.
fn test_server_h2c_prior_knowledge() {
	mut server, t := start_h2c_test_server(H2cEchoHandler{})!
	defer {
		server.close()
		t.wait()
	}

	mut conn := net.dial_tcp(server.addr)!
	defer {
		conn.close() or {}
	}
	conn.set_read_timeout(5 * time.second)
	conn.set_write_timeout(5 * time.second)

	mut enc := H2HpackEncoder{}
	block := enc.encode([
		H2HeaderField{':method', 'GET'},
		H2HeaderField{':scheme', 'http'},
		H2HeaderField{':authority', server.addr},
		H2HeaderField{':path', '/h2c'},
	])
	mut out := []u8{}
	out << h2_client_preface.bytes()
	out << H2Frame(H2SettingsFrame{}).encode()
	out << H2Frame(H2HeadersFrame{
		stream_id:   1
		fragment:    block
		end_headers: true
		end_stream:  true
	}).encode()
	conn.write(out)!

	mut fr := ServerH2cFrameReader{
		conn: conn
	}
	mut dec := H2HpackDecoder{}
	mut status := 0
	mut body := []u8{}
	mut got_end := false
	for !got_end {
		f := fr.next() or {
			assert false, 'frame read failed: ${err}'
			return
		}
		match f {
			H2HeadersFrame {
				for hf in dec.decode(f.fragment) or { []H2HeaderField{} } {
					if hf.name == ':status' {
						status = hf.value.int()
					}
				}
				if f.end_stream {
					got_end = true
				}
			}
			H2DataFrame {
				body << f.data
				if f.end_stream {
					got_end = true
				}
			}
			else {}
		}
	}
	assert status == 200
	assert body.bytestr() == 'h2c: GET /h2c'
}

// test_server_h2c_does_not_break_http1 confirms enabling h2c on the plain
// listener does not disturb ordinary HTTP/1.1 traffic on the same listener —
// try_serve_h2c must be a true no-op (peek only, nothing consumed) whenever
// the connection is not an h2 preface.
fn test_server_h2c_does_not_break_http1() {
	mut server, t := start_h2c_test_server(H2cEchoHandler{})!
	defer {
		server.close()
		t.wait()
	}

	mut conn := net.dial_tcp(server.addr)!
	defer {
		conn.close() or {}
	}
	conn.set_read_timeout(5 * time.second)
	conn.set_write_timeout(5 * time.second)

	conn.write('GET /plain HTTP/1.1\r\nHost: ${server.addr}\r\nConnection: close\r\n\r\n'.bytes())!
	mut resp := []u8{}
	mut tmp := []u8{len: 4096}
	for {
		n := conn.read(mut tmp) or { break }
		if n <= 0 {
			break
		}
		resp << tmp[..n]
	}
	text := resp.bytestr()
	assert text.starts_with('HTTP/1.1 200')
	assert text.contains('h2c: GET /plain')
}

const h2c_drip_interval = $if windows { 150 * time.millisecond } $else { 75 * time.millisecond }

fn drip_h2c_prefix(mut conn net.TcpConn, tail string, stop chan bool) {
	for i in 0 .. tail.len {
		select {
			_ := <-stop {
				return
			}
			h2c_drip_interval {
			}
		}
		conn.write_string(tail[i..i + 1]) or { return }
	}
}

fn h2c_response_after_slow_prefix(prefix string, tail string) !string {
	mut server := &Server{
		accept_timeout:       h2c_atimeout
		read_timeout:         5 * time.second
		read_header_timeout:  2 * h2c_drip_interval
		worker_num:           1
		handler:              H2cEchoHandler{}
		addr:                 '127.0.0.1:0'
		enable_http2:         true
		show_startup_message: false
	}
	ready := chan string{cap: 2}
	observer := fn [ready] (peer string) {
		ready <- peer
	}
	t := start_h2c_listener(mut server, observer)!
	defer {
		server.close()
		t.wait()
	}

	mut slow := net.dial_tcp(server.addr)!
	defer { slow.close() or {} }
	slow.write_string(prefix)!
	peer := slow.addr()!.str()
	// Admission is not part of the request-head deadline. Wait for the actual
	// worker to install that deadline before starting the one-second client budget.
	select {
		started := <-ready {
			if started != peer {
				return error('unexpected connection ${started}, expected ${peer}')
			}
		}
		10 * time.second {
			return error('slow connection did not reach its request-head deadline')
		}
	}
	stop := chan bool{cap: 1}
	drip := spawn drip_h2c_prefix(mut slow, tail, stop)
	defer {
		stop <- true
		drip.wait()
	}

	// The lone worker must finish with the slow client before serving this one.
	mut legitimate := net.dial_tcp(server.addr)!
	defer { legitimate.close() or {} }
	legitimate.set_read_timeout(1 * time.second)
	legitimate.write_string('GET /deadline HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n')!
	mut response := []u8{}
	mut buffer := []u8{len: 1024}
	for {
		n := legitimate.read(mut buffer)!
		if n <= 0 {
			break
		}
		response << buffer[..n]
		if response.bytestr().contains('\r\n') {
			break
		}
	}
	return response.bytestr()
}

fn test_server_h2c_sniff_uses_request_head_deadline() {
	// Each prefix needs its own single worker so the slow connections can overlap.
	mut checks := []thread !string{cap: 2}
	// Supply over a second of bytes without completing either request.
	tail := h2_client_preface[4..h2_client_preface.len - 1]
	checks << spawn h2c_response_after_slow_prefix('G', 'G'.repeat(tail.len))
	checks << spawn h2c_response_after_slow_prefix(h2_client_preface[..4], tail)
	responses := checks.wait()!
	for response in responses {
		assert response.starts_with('HTTP/1.1 200 OK\r\n')
	}
}

struct H2cRemoteAddrHandler {}

fn (mut h H2cRemoteAddrHandler) handle(req Request) Response {
	return Response{
		status_code: 200
		body:        '${req.remote_addr}|${req.remote_ip()}|${req.header.get_custom('Remote-Addr') or { '<none>' }}'
	}
}

// test_server_h2c_sets_remote_addr confirms Request.remote_addr is filled in on
// the HTTP/2 path too, not just HTTP/1.1, and that a `remote-addr` field the
// client puts in its HPACK block cannot shadow the real peer address.
fn test_server_h2c_sets_remote_addr() {
	mut server, t := start_h2c_test_server(H2cRemoteAddrHandler{})!
	defer {
		server.close()
		t.wait()
	}

	mut conn := net.dial_tcp(server.addr)!
	defer {
		conn.close() or {}
	}
	conn.set_read_timeout(5 * time.second)
	conn.set_write_timeout(5 * time.second)

	mut enc := H2HpackEncoder{}
	block := enc.encode([
		H2HeaderField{':method', 'GET'},
		H2HeaderField{':scheme', 'http'},
		H2HeaderField{':authority', server.addr},
		H2HeaderField{':path', '/whoami'},
		H2HeaderField{'remote-addr', '6.6.6.6'},
	])
	mut out := []u8{}
	out << h2_client_preface.bytes()
	out << H2Frame(H2SettingsFrame{}).encode()
	out << H2Frame(H2HeadersFrame{
		stream_id:   1
		fragment:    block
		end_headers: true
		end_stream:  true
	}).encode()
	conn.write(out)!

	mut fr := ServerH2cFrameReader{
		conn: conn
	}
	mut body := []u8{}
	mut got_end := false
	for !got_end {
		f := fr.next() or {
			assert false, 'frame read failed: ${err}'
			return
		}
		match f {
			H2HeadersFrame {
				if f.end_stream {
					got_end = true
				}
			}
			H2DataFrame {
				body << f.data
				if f.end_stream {
					got_end = true
				}
			}
			else {}
		}
	}
	parts := body.bytestr().split('|')
	assert parts.len == 3
	assert parts[0].starts_with('127.0.0.1:'), 'h2c remote_addr: ${parts[0]}'
	assert parts[1] == '127.0.0.1'
	assert parts[2] == '127.0.0.1'
}
