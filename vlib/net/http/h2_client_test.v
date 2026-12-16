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

// Tests for the synchronous HTTP/2 client connection, driven over an in-memory
// transport so no socket is required.

// MockTransport plays a fixed script of server->client bytes and records what
// the client writes.
struct MockTransport {
mut:
	inbound  []u8 // server -> client; the client reads these
	rpos     int
	outbound []u8 // client -> server; what the client wrote
}

fn (mut m MockTransport) read(mut buf []u8) !int {
	if m.rpos >= m.inbound.len {
		return error('eof')
	}
	mut n := m.inbound.len - m.rpos
	if n > buf.len {
		n = buf.len
	}
	for i in 0 .. n {
		buf[i] = m.inbound[m.rpos + i]
	}
	m.rpos += n
	return n
}

fn (mut m MockTransport) write(buf []u8) !int {
	m.outbound << buf
	return buf.len
}

// build_server_stream encodes a server-side response on stream 1: SETTINGS, an
// ACK of our SETTINGS, a HEADERS frame, and optional DATA frames.
fn build_server_stream(resp_fields []H2HeaderField, body_chunks [][]u8) []u8 {
	mut senc := H2HpackEncoder{}
	hdr := senc.encode(resp_fields)
	mut out := []u8{}
	out << H2Frame(H2SettingsFrame{}).encode()
	out << H2Frame(H2SettingsFrame{
		ack: true
	}).encode()
	last_is_headers := body_chunks.len == 0
	out << H2Frame(H2HeadersFrame{
		stream_id:   1
		fragment:    hdr
		end_headers: true
		end_stream:  last_is_headers
	}).encode()
	for i, chunk in body_chunks {
		out << H2Frame(H2DataFrame{
			stream_id:  1
			data:       chunk
			end_stream: i == body_chunks.len - 1
		}).encode()
	}
	return out
}

fn test_h2_conn_basic_get() {
	inbound := build_server_stream([
		H2HeaderField{':status', '200'},
		H2HeaderField{'content-type', 'text/plain'},
	], [' hello'.bytes()])
	mut t := &MockTransport{
		inbound: inbound
	}
	mut c := new_h2_conn(t)
	resp := c.do(H2ClientRequest{
		method:    'GET'
		authority: 'example.com'
		path:      '/'
	})!
	assert resp.status == 200
	assert resp.body.bytestr() == ' hello'
	assert resp.headers.any(it.name == 'content-type' && it.value == 'text/plain')

	// The client must open with the connection preface.
	assert t.outbound.len > h2_client_preface.len
	assert t.outbound[..h2_client_preface.len].bytestr() == h2_client_preface

	// First client frame after the preface is its SETTINGS.
	f1, n1 := h2_read_frame(t.outbound[h2_client_preface.len..])!
	assert f1 is H2SettingsFrame

	// Next is the request HEADERS on stream 1; decode and check pseudo-headers.
	f2, _ := h2_read_frame(t.outbound[h2_client_preface.len + n1..])!
	headers := f2 as H2HeadersFrame
	assert headers.stream_id == 1
	assert headers.end_stream // GET with no body
	mut dec := H2HpackDecoder{}
	req_fields := dec.decode(headers.fragment)!
	assert req_fields.any(it.name == ':method' && it.value == 'GET')
	assert req_fields.any(it.name == ':scheme' && it.value == 'https')
	assert req_fields.any(it.name == ':authority' && it.value == 'example.com')
	assert req_fields.any(it.name == ':path' && it.value == '/')
}

fn test_h2_conn_multi_data_frames() {
	inbound := build_server_stream([H2HeaderField{':status', '200'}], [
		'foo'.bytes(),
		'bar'.bytes(),
		'baz'.bytes(),
	])
	mut t := &MockTransport{
		inbound: inbound
	}
	mut c := new_h2_conn(t)
	resp := c.do(H2ClientRequest{ authority: 'h.example' })!
	assert resp.status == 200
	assert resp.body.bytestr() == 'foobarbaz'
}

fn test_h2_conn_post_body() {
	inbound := build_server_stream([H2HeaderField{':status', '201'}], [])
	mut t := &MockTransport{
		inbound: inbound
	}
	mut c := new_h2_conn(t)
	resp := c.do(H2ClientRequest{
		method:    'POST'
		authority: 'h.example'
		path:      '/submit'
		body:      'payload-data'.bytes()
	})!
	assert resp.status == 201

	// Walk the client's frames and confirm a DATA frame carried the body with
	// END_STREAM, after a HEADERS frame that did not end the stream.
	mut pos := h2_client_preface.len
	mut saw_headers_open := false
	mut data_payload := []u8{}
	mut data_end := false
	for pos < t.outbound.len {
		frame, n := h2_read_frame(t.outbound[pos..])!
		pos += n
		match frame {
			H2HeadersFrame {
				if frame.stream_id == 1 {
					assert !frame.end_stream
					saw_headers_open = true
				}
			}
			H2DataFrame {
				if frame.stream_id == 1 {
					data_payload << frame.data
					if frame.end_stream {
						data_end = true
					}
				}
			}
			else {}
		}
	}
	assert saw_headers_open
	assert data_end
	assert data_payload.bytestr() == 'payload-data'
}

fn test_h2_conn_goaway_errors() {
	mut inbound := []u8{}
	inbound << H2Frame(H2SettingsFrame{}).encode()
	inbound << H2Frame(H2GoawayFrame{
		last_stream_id: 0
		error_code:     u32(H2ErrorCode.protocol_error)
	}).encode()
	mut t := &MockTransport{
		inbound: inbound
	}
	mut c := new_h2_conn(t)
	c.do(H2ClientRequest{ authority: 'h.example' }) or {
		assert err.msg().contains('GOAWAY')
		assert err.msg().contains('PROTOCOL_ERROR')
		return
	}
	assert false, 'expected GOAWAY error'
}

fn test_h2_conn_rst_stream_errors() {
	mut senc := H2HpackEncoder{}
	mut inbound := []u8{}
	inbound << H2Frame(H2SettingsFrame{}).encode()
	inbound << H2Frame(H2HeadersFrame{
		stream_id:   1
		fragment:    senc.encode([H2HeaderField{':status', '200'}])
		end_headers: true
	}).encode()
	inbound << H2Frame(H2RstStreamFrame{
		stream_id:  1
		error_code: u32(H2ErrorCode.internal_error)
	}).encode()
	mut t := &MockTransport{
		inbound: inbound
	}
	mut c := new_h2_conn(t)
	c.do(H2ClientRequest{ authority: 'h.example' }) or {
		assert err.msg().contains('reset')
		return
	}
	assert false, 'expected RST_STREAM error'
}

fn test_h2_conn_continuation() {
	// Split the response header block across HEADERS + CONTINUATION.
	mut senc := H2HpackEncoder{}
	full := senc.encode([
		H2HeaderField{':status', '200'},
		H2HeaderField{'x-test', 'continued'},
	])
	split := full.len / 2
	mut inbound := []u8{}
	inbound << H2Frame(H2SettingsFrame{}).encode()
	inbound << H2Frame(H2HeadersFrame{
		stream_id:   1
		fragment:    full[..split]
		end_headers: false
	}).encode()
	inbound << H2Frame(H2ContinuationFrame{
		stream_id:   1
		fragment:    full[split..]
		end_headers: true
	}).encode()
	inbound << H2Frame(H2DataFrame{
		stream_id:  1
		data:       'ok'.bytes()
		end_stream: true
	}).encode()
	mut t := &MockTransport{
		inbound: inbound
	}
	mut c := new_h2_conn(t)
	resp := c.do(H2ClientRequest{ authority: 'h.example' })!
	assert resp.status == 200
	assert resp.body.bytestr() == 'ok'
	assert resp.headers.any(it.name == 'x-test' && it.value == 'continued')
}

fn test_h2_conn_ping_ack() {
	// A server PING before the response must be answered with a PING ACK.
	mut senc := H2HpackEncoder{}
	mut inbound := []u8{}
	inbound << H2Frame(H2SettingsFrame{}).encode()
	inbound << H2Frame(H2PingFrame{
		data: [u8(1), 2, 3, 4, 5, 6, 7, 8]
	}).encode()
	inbound << H2Frame(H2HeadersFrame{
		stream_id:   1
		fragment:    senc.encode([H2HeaderField{':status', '204'}])
		end_headers: true
		end_stream:  true
	}).encode()
	mut t := &MockTransport{
		inbound: inbound
	}
	mut c := new_h2_conn(t)
	resp := c.do(H2ClientRequest{ authority: 'h.example' })!
	assert resp.status == 204

	// Find a PING ACK in the client's output carrying the same opaque data.
	mut pos := h2_client_preface.len
	mut saw_ping_ack := false
	for pos < t.outbound.len {
		frame, n := h2_read_frame(t.outbound[pos..])!
		pos += n
		if frame is H2PingFrame {
			if frame.ack && frame.data == [u8(1), 2, 3, 4, 5, 6, 7, 8] {
				saw_ping_ack = true
			}
		}
	}
	assert saw_ping_ack
}

fn test_h2_conn_splits_large_request_headers() {
	inbound := build_server_stream([H2HeaderField{':status', '200'}], [])
	mut t := &MockTransport{
		inbound: inbound
	}
	mut c := new_h2_conn(t)
	// A header value larger than the default 16 KiB max frame size forces the
	// request header block to be split across HEADERS + CONTINUATION frames.
	big := u8(`x`).repeat(20_000)
	resp := c.do(H2ClientRequest{
		authority: 'h.example'
		headers:   [H2HeaderField{'x-big', big}]
	})!
	assert resp.status == 200

	mut pos := h2_client_preface.len
	mut headers_open := false
	mut continuation_end := false
	mut block := []u8{}
	for pos < t.outbound.len {
		frame, n := h2_read_frame(t.outbound[pos..])!
		pos += n
		match frame {
			H2HeadersFrame {
				if frame.stream_id == 1 {
					assert !frame.end_headers // split, so END_HEADERS not on HEADERS
					headers_open = true
					block << frame.fragment
				}
			}
			H2ContinuationFrame {
				if frame.stream_id == 1 {
					block << frame.fragment
					if frame.end_headers {
						continuation_end = true
					}
				}
			}
			else {}
		}
	}
	assert headers_open
	assert continuation_end
	// The reassembled block must decode back to the original header.
	mut dec := H2HpackDecoder{}
	fields := dec.decode(block)!
	assert fields.any(it.name == 'x-big' && it.value == big)
}

fn test_h2_conn_large_body_flow_control() {
	// Body larger than the initial 64 KiB window: the client sends up to the
	// window, waits, then resumes once the peer grows both the connection and
	// stream windows.
	body := 'a'.repeat(1_000).bytes().repeat(70)
	mut inbound := []u8{}
	inbound << H2Frame(H2SettingsFrame{}).encode()
	inbound << H2Frame(H2WindowUpdateFrame{
		stream_id:             0
		window_size_increment: 70000
	}).encode()
	inbound << H2Frame(H2WindowUpdateFrame{
		stream_id:             1
		window_size_increment: 70000
	}).encode()
	mut senc := H2HpackEncoder{}
	inbound << H2Frame(H2HeadersFrame{
		stream_id:   1
		fragment:    senc.encode([H2HeaderField{':status', '200'}])
		end_headers: true
		end_stream:  true
	}).encode()
	mut t := &MockTransport{
		inbound: inbound
	}
	mut c := new_h2_conn(t)
	resp := c.do(H2ClientRequest{
		method:    'POST'
		authority: 'h.example'
		path:      '/upload'
		body:      body
	})!
	assert resp.status == 200

	// The client must have sent the entire body, ending with END_STREAM, and no
	// single DATA frame may exceed the max frame size.
	mut pos := h2_client_preface.len
	mut sent := 0
	mut ended := false
	for pos < t.outbound.len {
		frame, n := h2_read_frame(t.outbound[pos..])!
		pos += n
		if frame is H2DataFrame {
			if frame.stream_id == 1 {
				assert frame.data.len <= int(h2_default_max_frame_size)
				sent += frame.data.len
				if frame.end_stream {
					ended = true
				}
			}
		}
	}
	assert sent == body.len
	assert ended
}

fn test_h2_fetch_glue_roundtrip() {
	// Drive the full conversion glue (Request -> H2 -> Response) over the mock
	// transport, without a socket.
	inbound := build_server_stream([
		H2HeaderField{':status', '200'},
		H2HeaderField{'content-type', 'text/plain'},
	], [' world'.bytes()])
	mut t := &MockTransport{
		inbound: inbound
	}
	req := Request{
		user_agent: 'v.http'
	}
	h2req := req.to_h2_request(.get, 'example.com', '/', '', new_header())
	mut c := new_h2_conn(t)
	h2resp := c.do(h2req)!
	resp := h2_response_to_http(h2resp)!
	assert resp.status_code == 200
	assert resp.version() == .v2_0
	assert resp.body == ' world'
	assert (resp.header.get_custom('content-type') or { '' }) == 'text/plain'
}

// build_streamed_response builds a server stream that delivers the response
// body in fixed-size chunks, useful for streaming tests.
fn build_streamed_response(status string, content_length string, chunks [][]u8) []u8 {
	mut senc := H2HpackEncoder{}
	mut fields := [H2HeaderField{':status', status}]
	if content_length != '' {
		fields << H2HeaderField{'content-length', content_length}
	}
	hdr := senc.encode(fields)
	mut out := []u8{}
	out << H2Frame(H2SettingsFrame{}).encode()
	out << H2Frame(H2SettingsFrame{
		ack: true
	}).encode()
	last_is_headers := chunks.len == 0
	out << H2Frame(H2HeadersFrame{
		stream_id:   1
		fragment:    hdr
		end_headers: true
		end_stream:  last_is_headers
	}).encode()
	for i, chunk in chunks {
		out << H2Frame(H2DataFrame{
			stream_id:  1
			data:       chunk
			end_stream: i == chunks.len - 1
		}).encode()
	}
	return out
}

// ChunkCapture records on_data invocations via a reference captured by the
// returned closure.
struct ChunkCapture {
mut:
	chunks   [][]u8
	running  []u64
	expected []u64
	status   []int
}

fn make_capture_fn(cap &ChunkCapture) H2DataFn {
	return fn [cap] (chunk []u8, body_so_far u64, body_expected u64, status int) ! {
		unsafe {
			cap.chunks << chunk.clone()
			cap.running << body_so_far
			cap.expected << body_expected
			cap.status << status
		}
	}
}

fn test_h2_on_data_fires_per_chunk() {
	mut cap := &ChunkCapture{}
	inbound := build_streamed_response('200', '14', [
		'foo'.bytes(),
		'bar'.bytes(),
		'baz quux'.bytes(),
	])
	mut t := &MockTransport{
		inbound: inbound
	}
	mut c := new_h2_conn(t)
	resp := c.do(H2ClientRequest{
		authority: 'h.example'
		on_data:   make_capture_fn(cap)
	})!
	assert resp.status == 200
	assert resp.body.bytestr() == 'foobarbaz quux'
	// Three DATA frames -> three callback invocations.
	assert cap.chunks.len == 3
	assert cap.chunks[0].bytestr() == 'foo'
	assert cap.chunks[1].bytestr() == 'bar'
	assert cap.chunks[2].bytestr() == 'baz quux'
	// body_so_far is cumulative including the current chunk.
	assert cap.running == [u64(3), u64(6), u64(14)]
	// content-length is reported.
	assert cap.expected == [u64(14), u64(14), u64(14)]
	// Status was known by the first callback (headers arrived first).
	assert cap.status == [200, 200, 200]
}

fn test_h2_stop_copying_limit_caps_body_but_keeps_callback() {
	mut cap := &ChunkCapture{}
	inbound := build_streamed_response('200', '', [
		'AAAA'.bytes(),
		'BBBB'.bytes(),
		'CCCC'.bytes(),
	])
	mut t := &MockTransport{
		inbound: inbound
	}
	mut c := new_h2_conn(t)
	resp := c.do(H2ClientRequest{
		authority:          'h.example'
		on_data:            make_capture_fn(cap)
		stop_copying_limit: 6
	})!
	// Body is capped at 6 bytes (4 from first chunk + 2 from second).
	assert resp.body.bytestr() == 'AAAABB'
	assert resp.body_truncated
	// All three chunks still produced callbacks.
	assert cap.chunks.len == 3
	assert cap.chunks[0].bytestr() == 'AAAA'
	assert cap.chunks[1].bytestr() == 'BBBB'
	assert cap.chunks[2].bytestr() == 'CCCC'
	// body_so_far still reports the true cumulative size.
	assert cap.running == [u64(4), u64(8), u64(12)]
}

fn test_h2_stop_receiving_limit_breaks_early() {
	mut cap := &ChunkCapture{}
	inbound := build_streamed_response('200', '', [
		'XXXX'.bytes(),
		'YYYY'.bytes(),
		'ZZZZ'.bytes(), // should never be delivered
	])
	mut t := &MockTransport{
		inbound: inbound
	}
	mut c := new_h2_conn(t)
	resp := c.do(H2ClientRequest{
		authority:            'h.example'
		on_data:              make_capture_fn(cap)
		stop_receiving_limit: 6
	})!
	// Loop breaks after the second DATA frame (8 bytes >= limit 6); body
	// contains both chunks delivered so far.
	assert resp.body.bytestr() == 'XXXXYYYY'
	assert resp.body_truncated
	assert cap.chunks.len == 2
	assert cap.chunks[1].bytestr() == 'YYYY'

	// On early termination the client must send RST_STREAM(CANCEL) on the
	// stream, and the connection must refuse further requests.
	mut saw_cancel := false
	mut pos := h2_client_preface.len
	for pos < t.outbound.len {
		frame, n := h2_read_frame(t.outbound[pos..])!
		pos += n
		if frame is H2RstStreamFrame {
			if frame.stream_id == 1 && frame.error_code == u32(H2ErrorCode.cancel) {
				saw_cancel = true
			}
		}
	}
	assert saw_cancel, 'expected RST_STREAM(CANCEL) on early termination'
	c.do(H2ClientRequest{ authority: 'h.example' }) or {
		assert err.msg().contains('no longer usable')
		return
	}
	assert false, 'expected error on reuse after early termination'
}

// RFC 9113 §8.2: the synchronous client must reject a response carrying a
// malformed field (connection-specific header or uppercase field name) rather
// than delivering it — parity with the mux path. Conformance gap G1.
fn test_h2_conn_rejects_malformed_response_fields() {
	// A connection-specific header (§8.2.2) is forbidden in HTTP/2.
	inbound1 := build_server_stream([H2HeaderField{':status', '200'},
		H2HeaderField{'transfer-encoding', 'chunked'}], [])
	mut c1 := new_h2_conn(&MockTransport{ inbound: inbound1 })
	if _ := c1.do(H2ClientRequest{ authority: 'h.example' }) {
		assert false, 'connection-specific response header was accepted'
	} else {
		assert err.msg().contains('transfer-encoding'), 'unexpected error: ${err.msg()}'
	}
	// An uppercase field name (§8.2.1) is malformed.
	inbound2 := build_server_stream([H2HeaderField{':status', '200'},
		H2HeaderField{'Content-Type', 'text/plain'}], [])
	mut c2 := new_h2_conn(&MockTransport{ inbound: inbound2 })
	if _ := c2.do(H2ClientRequest{ authority: 'h.example' }) {
		assert false, 'uppercase response header name was accepted'
	} else {
		assert err.msg().contains('uppercase'), 'unexpected error: ${err.msg()}'
	}
	// TE is connection-specific (RFC 9113 §8.2.2); only a REQUEST may carry it
	// (as "trailers"), so a response carrying it -- even "te: trailers" -- is
	// malformed.
	inbound3 := build_server_stream([H2HeaderField{':status', '200'}, H2HeaderField{'te', 'trailers'}], [])
	mut c3 := new_h2_conn(&MockTransport{ inbound: inbound3 })
	if _ := c3.do(H2ClientRequest{ authority: 'h.example' }) {
		assert false, 'TE response header was accepted'
	} else {
		assert err.msg().contains('only in requests'), 'unexpected error: ${err.msg()}'
	}
}

// h2_response_field_error is the one predicate all four received-field sites
// share (sync + mux, headers + trailers), so rejecting TE here covers each.
fn test_h2_response_field_error_rejects_te() {
	assert h2_response_field_error('te').contains('only in requests')
	assert h2_response_field_error('trailer') == '', 'the Trailer field (not TE) is valid in a response'
	assert h2_response_field_error('x-te') == ''
}

// build_server_interim_stream encodes a server-side response on stream 1 that
// sends a 1xx informational HEADERS block (`interim`, without END_STREAM) before
// a final 200 HEADERS block that ends the stream.
fn build_server_interim_stream(interim []H2HeaderField) []u8 {
	mut senc := H2HpackEncoder{}
	mut out := []u8{}
	out << H2Frame(H2SettingsFrame{}).encode()
	out << H2Frame(H2SettingsFrame{
		ack: true
	}).encode()
	out << H2Frame(H2HeadersFrame{
		stream_id:   1
		fragment:    senc.encode(interim)
		end_headers: true
	}).encode()
	out << H2Frame(H2HeadersFrame{
		stream_id:   1
		fragment:    senc.encode([H2HeaderField{':status', '200'}])
		end_headers: true
		end_stream:  true
	}).encode()
	return out
}

// RFC 9113 §8.2.2 exempts TE only in requests, so a 1xx informational response
// carrying it is malformed too: it must fail the request rather than be dropped
// unvalidated before the final response is accepted.
fn test_h2_conn_rejects_te_in_informational_response() {
	mut ok := new_h2_conn(&MockTransport{
		inbound: build_server_interim_stream([H2HeaderField{':status', '103'},
			H2HeaderField{'link', '</style.css>; rel=preload'}])
	})
	resp := ok.do(H2ClientRequest{ authority: 'h.example' })!
	assert resp.status == 200
	assert !resp.headers.any(it.name == 'link'), 'interim fields leaked into the final response'

	mut c := new_h2_conn(&MockTransport{
		inbound: build_server_interim_stream([H2HeaderField{':status', '103'},
			H2HeaderField{'te', 'trailers'}])
	})
	if r := c.do(H2ClientRequest{ authority: 'h.example' }) {
		assert false, 'TE in a 103 response was accepted: status=${r.status}'
	} else {
		assert err.msg().contains('only in requests'), 'unexpected error: ${err.msg()}'
	}
}

// RFC 9113 §6.5.2: the client honors the peer's advisory
// SETTINGS_MAX_HEADER_LIST_SIZE and refuses an over-limit request rather than
// emitting it. Conformance gap G4 (set white-box: on the sync path the peer's
// SETTINGS arrive only with the response, after the request is built).
fn test_h2_conn_respects_peer_max_header_list_size() {
	mut c := new_h2_conn(&MockTransport{
		inbound: build_server_stream([H2HeaderField{':status', '200'}], [])
	})
	c.peer.max_header_list_size = 40 // tiny: even the pseudo-headers exceed it
	if _ := c.do(H2ClientRequest{
		method:    'GET'
		scheme:    'https'
		authority: 'example.com'
		path:      '/a-fairly-long-path-to-exceed-the-limit'
	})
	{
		assert false, 'over-limit request was sent'
	} else {
		assert err.msg().contains('MAX_HEADER_LIST_SIZE'), 'unexpected error: ${err.msg()}'
	}
}

// Dial selection must not perform I/O or inspect a connection while holding
// the transport mutex. These inert connections model publication by a dialer.
struct H2UnusedDialTransport {}

fn (mut t H2UnusedDialTransport) read(mut buf []u8) !int {
	return error('unexpected read during dial selection')
}

fn (mut t H2UnusedDialTransport) write(buf []u8) !int {
	return error('unexpected write during dial selection')
}

fn test_h2_dial_selection_reuses_connection_published_after_previous_check() {
	mut t := new_transport()
	key := 'newly-published'
	conn := &H2MuxConn{ transport: H2UnusedDialTransport{} }
	// Another dial completed after the caller saw an empty pool.
	t.h2_conns[key] = conn
	t.key_proto[key] = 2
	selected := t.h2_select_dial(key, unsafe { nil })
	assert selected.pooled == conn
	assert selected.call == unsafe { nil }
	assert key !in t.dialing
}

fn test_h2_dial_selection_rechecks_replacement_of_rejected_connection() {
	mut t := new_transport()
	key := 'replaced'
	old := &H2MuxConn{ transport: H2UnusedDialTransport{} }
	replacement := &H2MuxConn{ transport: H2UnusedDialTransport{} }
	t.h2_conns[key] = old
	first := t.h2_select_dial(key, unsafe { nil })
	assert first.pooled == old
	// While the caller checks old outside the mutex, a completed dial
	// publishes a different connection and removes its in-flight entry.
	t.h2_conns[key] = replacement
	second := t.h2_select_dial(key, first.pooled)
	assert second.pooled == replacement
	assert second.call == unsafe { nil }
	assert key !in t.dialing
	// A genuinely unusable current connection still permits a new dial.
	third := t.h2_select_dial(key, second.pooled)
	assert third.dialer
	reserved := t.dialing[key] or { panic('dial was not reserved') }
	assert third.call == reserved
}

fn test_h2_dial_selection_observes_h1_after_unlocked_pool_check() {
	mut t := new_transport()
	key := 'h1-fallback'
	old := &H2MuxConn{ transport: H2UnusedDialTransport{} }
	t.h2_conns[key] = old
	first := t.h2_select_dial(key, unsafe { nil })
	t.h2_conns.delete(key)
	t.key_proto[key] = 1
	second := t.h2_select_dial(key, first.pooled)
	assert second.is_h1
	assert second.call == unsafe { nil }
	assert key !in t.dialing
}

fn h2_select_dial_worker(mut t Transport, key string) H2DialSelection {
	return t.h2_select_dial(key, unsafe { nil })
}

fn test_h2_dial_selection_reserves_only_one_concurrent_dial() {
	mut t := new_transport()
	key := 'concurrent-first-dial'
	mut workers := []thread H2DialSelection{}
	for _ in 0 .. 8 {
		workers << spawn h2_select_dial_worker(mut t, key)
	}
	mut dialers := 0
	mut calls := []&H2DialCall{}
	for worker in workers {
		selected := worker.wait()
		if selected.dialer {
			dialers++
		}
		calls << selected.call
	}
	assert dialers == 1
	reserved := t.dialing[key] or { panic('dial was not reserved') }
	for call in calls {
		assert call == reserved
	}
}

fn test_http3_reports_compile_gate_without_http3_define() {
	$if !http3 ? {
		mut transport := new_transport()
		req := &Request{
			enable_http3: true
		}
		transport.h3_round_trip(req, 'key', .get, 'example.com', 443, '/', '', new_header()) or {
			assert err.msg().contains('not compiled in')
			assert err.msg().contains('-d http3')
			return
		}
		assert false, 'HTTP/3 should be unavailable without -d http3'
	}
}
