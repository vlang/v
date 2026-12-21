module http

import compress.gzip
import net
import net.mbedtls
import time
import sync

@[manualfree]
fn assert_h2_text(buf []u8, expected string) {
	// Borrow the bytes only for this assertion. The caller owns the buffer.
	actual := if buf.len == 0 {
		''
	} else {
		unsafe { tos(buf.data, buf.len) }
	}
	assert actual == expected
}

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
	assert_h2_text(h2req.body, 'hello')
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
		body:    h2_test_chunk('hi')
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
	compressed := gzip.compress(h2_test_chunk('encoded upstream body'))!
	upstream := H2ClientResponse{
		status:  200
		headers: [H2HeaderField{'content-encoding', 'gzip'}]
		body:    compressed
	}
	assert h2_response_to_http(upstream)!.body == 'encoded upstream body'
	assert_h2_text(compressed, h2_response_to_http(upstream, raw_body: true)!.body)
}

fn h2_gzip_body() ![]u8 {
	body := 'decoded body'.repeat(100)
	return gzip.compress(h2_test_chunk(body))
}

fn test_h2_response_to_http_preserves_truncated_encoded_prefix() {
	compressed := h2_gzip_body()!
	partial := compressed[..compressed.len - 4]
	upstream := H2ClientResponse{
		status:         200
		headers:        [H2HeaderField{'content-encoding', 'gzip'}]
		body:           partial
		body_truncated: true
	}
	assert_h2_text(partial, h2_response_to_http(upstream)!.body)
}

fn test_h2_response_to_http_enforces_decoded_byte_limit() {
	upstream := H2ClientResponse{
		status:  200
		headers: [H2HeaderField{'content-encoding', 'gzip'}]
		body:    h2_gzip_body()!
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

const h2c_empty_settings = H2Frame(H2SettingsFrame{}).encode()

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
		10 * time.second {
			// A loaded CI runner can take more than a second to start the listener.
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
	mut out := []u8{cap: h2_client_preface.len + h2c_empty_settings.len + h2_frame_header_len + block.len}
	out << h2_client_preface.bytes()
	out << h2c_empty_settings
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
	assert_h2_text(body, 'h2c: GET /h2c')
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

	conn.write_string('GET /plain HTTP/1.1\r\nHost: ${server.addr}\r\nConnection: close\r\n\r\n')!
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
	mut out := []u8{cap: h2_client_preface.len + h2c_empty_settings.len + h2_frame_header_len + block.len}
	out << h2_client_preface.bytes()
	out << h2c_empty_settings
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

fn h2_response_capacity(header_len int, chunks [][]u8) int {
	// SETTINGS, SETTINGS ACK, HEADERS and one DATA frame per chunk.
	mut size := (3 + chunks.len) * h2_frame_header_len + header_len
	for chunk in chunks {
		size += chunk.len
	}
	return size
}

// build_server_stream encodes a server-side response on stream 1: SETTINGS, an
// ACK of our SETTINGS, a HEADERS frame, and optional DATA frames.
fn build_server_stream(resp_fields []H2HeaderField, body_chunks [][]u8) []u8 {
	mut senc := H2HpackEncoder{}
	hdr := senc.encode(resp_fields)
	mut out := []u8{cap: h2_response_capacity(hdr.len, body_chunks)}
	out << h2c_empty_settings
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
	], [h2_test_chunk(' hello')])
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
	assert_h2_text(resp.body, ' hello')
	assert resp.headers.any(it.name == 'content-type' && it.value == 'text/plain')

	// The client must open with the connection preface.
	assert t.outbound.len > h2_client_preface.len
	assert_h2_text(t.outbound[..h2_client_preface.len], h2_client_preface)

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
		h2_test_chunk('foo'),
		h2_test_chunk('bar'),
		h2_test_chunk('baz'),
	])
	mut t := &MockTransport{
		inbound: inbound
	}
	mut c := new_h2_conn(t)
	resp := c.do(H2ClientRequest{ authority: 'h.example' })!
	assert resp.status == 200
	assert_h2_text(resp.body, 'foobarbaz')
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
		body:      h2_test_chunk('payload-data')
	})!
	assert resp.status == 201

	// Walk the client's frames and confirm a DATA frame carried the body with
	// END_STREAM, after a HEADERS frame that did not end the stream.
	mut pos := h2_client_preface.len
	mut saw_headers_open := false
	mut data_payload := []u8{cap: 'payload-data'.len}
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
	assert_h2_text(data_payload, 'payload-data')
}

fn test_h2_conn_goaway_errors() {
	mut inbound := []u8{cap: 32}
	inbound << h2c_empty_settings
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
	mut inbound := []u8{cap: 64}
	inbound << h2c_empty_settings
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
	mut inbound := []u8{cap: 64}
	inbound << h2c_empty_settings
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
		data:       h2_test_chunk('ok')
		end_stream: true
	}).encode()
	mut t := &MockTransport{
		inbound: inbound
	}
	mut c := new_h2_conn(t)
	resp := c.do(H2ClientRequest{ authority: 'h.example' })!
	assert resp.status == 200
	assert_h2_text(resp.body, 'ok')
	assert resp.headers.any(it.name == 'x-test' && it.value == 'continued')
}

fn test_h2_conn_ping_ack() {
	// A server PING before the response must be answered with a PING ACK.
	mut senc := H2HpackEncoder{}
	mut inbound := []u8{cap: 64}
	inbound << h2c_empty_settings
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
	mut block := []u8{cap: t.outbound.len}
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
	body := []u8{len: 70_000, init: `a`}
	mut inbound := []u8{cap: 64}
	inbound << h2c_empty_settings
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
	], [h2_test_chunk(' world')])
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

fn h2_test_chunk(text string) []u8 {
	// Frame encoding copies the payload, so a read-only copy is safe here.
	return text.bytes()
}

// build_streamed_response builds a server stream that delivers the response
// body in fixed-size chunks, useful for streaming tests.
fn build_streamed_response(status string, content_length string, chunks [][]u8) []u8 {
	mut fields := [H2HeaderField{':status', status}]
	if content_length != '' {
		fields << H2HeaderField{'content-length', content_length}
	}
	return build_server_stream(fields, chunks)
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
		h2_test_chunk('foo'),
		h2_test_chunk('bar'),
		h2_test_chunk('baz quux'),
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
	assert_h2_text(resp.body, 'foobarbaz quux')
	// Three DATA frames -> three callback invocations.
	assert cap.chunks.len == 3
	assert_h2_text(cap.chunks[0], 'foo')
	assert_h2_text(cap.chunks[1], 'bar')
	assert_h2_text(cap.chunks[2], 'baz quux')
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
		h2_test_chunk('AAAA'),
		h2_test_chunk('BBBB'),
		h2_test_chunk('CCCC'),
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
	assert_h2_text(resp.body, 'AAAABB')
	assert resp.body_truncated
	// All three chunks still produced callbacks.
	assert cap.chunks.len == 3
	assert_h2_text(cap.chunks[0], 'AAAA')
	assert_h2_text(cap.chunks[1], 'BBBB')
	assert_h2_text(cap.chunks[2], 'CCCC')
	// body_so_far still reports the true cumulative size.
	assert cap.running == [u64(4), u64(8), u64(12)]
}

fn test_h2_stop_receiving_limit_breaks_early() {
	mut cap := &ChunkCapture{}
	inbound := build_streamed_response('200', '', [
		h2_test_chunk('XXXX'),
		h2_test_chunk('YYYY'),
		h2_test_chunk('ZZZZ'), // should never be delivered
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
	assert_h2_text(resp.body, 'XXXXYYYY')
	assert resp.body_truncated
	assert cap.chunks.len == 2
	assert_h2_text(cap.chunks[1], 'YYYY')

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
	mut out := []u8{cap: 64}
	out << h2c_empty_settings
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
	mut workers := []thread H2DialSelection{cap: 8}
	for _ in 0 .. 8 {
		workers << spawn h2_select_dial_worker(mut t, key)
	}
	mut dialers := 0
	mut calls := []&H2DialCall{cap: workers.len}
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

// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

// h2_validate_request_pseudo's own doc comment covers the full RFC 9113
// §8.1.2/§8.3/§8.5 shape it enforces; these are pure, fast unit tests for
// it directly, independent of h2_server_test.v's own connection-level
// coverage -- in particular the CONNECT-specific branch, which nothing
// else in this module exercises. Mirrors h3_server_pseudo_test.v's shape
// exactly (RFC 9114 §4.1.1/§4.4 mirror RFC 9113 §8.1.2.2/§8.5 almost
// verbatim -- the same precedent h3_validate_request_pseudo's own doc
// comment already states for the outgoing side).
fn test_h2_validate_request_pseudo_accepts_an_ordinary_get() {
	h2_validate_request_pseudo([
		H2HeaderField{':method', 'GET'},
		H2HeaderField{':path', '/'},
		H2HeaderField{':scheme', 'https'},
		H2HeaderField{':authority', 'example.com'},
	])!
}

fn test_h2_validate_request_pseudo_rejects_ordinary_request_missing_scheme() {
	h2_validate_request_pseudo([
		H2HeaderField{':method', 'GET'},
		H2HeaderField{':path', '/'},
	]) or { return }
	assert false, 'expected an error for a GET request missing :scheme'
}

// A conforming CONNECT request (RFC 9113 §8.5): :method=CONNECT,
// :authority present, :scheme and :path both OMITTED. Regression test for
// a real bug: h2_validate_request_pseudo required :path/:scheme
// unconditionally, so this exact conforming shape was rejected as
// malformed (400) and never reached the Handler -- the same bug already
// found and fixed in h3_server.v's h3_validate_request_pseudo (Codex
// review, PR #28164 pullrequestreview-5044139767); h2_server.v had the
// identical gap, left as an explicitly out-of-scope follow-up in that
// same round.
fn test_h2_validate_request_pseudo_accepts_a_conforming_connect() {
	h2_validate_request_pseudo([
		H2HeaderField{':method', 'CONNECT'},
		H2HeaderField{':authority', 'example.com:443'},
	])!
}

fn test_h2_validate_request_pseudo_rejects_connect_with_scheme() {
	h2_validate_request_pseudo([
		H2HeaderField{':method', 'CONNECT'},
		H2HeaderField{':scheme', 'https'},
		H2HeaderField{':authority', 'example.com:443'},
	]) or { return }
	assert false, 'expected an error for a CONNECT request carrying :scheme'
}

fn test_h2_validate_request_pseudo_rejects_connect_with_path() {
	h2_validate_request_pseudo([
		H2HeaderField{':method', 'CONNECT'},
		H2HeaderField{':path', '/'},
		H2HeaderField{':authority', 'example.com:443'},
	]) or { return }
	assert false, 'expected an error for a CONNECT request carrying :path'
}

fn test_h2_validate_request_pseudo_rejects_connect_missing_authority() {
	h2_validate_request_pseudo([
		H2HeaderField{':method', 'CONNECT'},
	]) or { return }
	assert false, 'expected an error for a CONNECT request missing :authority'
}

// :authority's own match arm (above) only checks for duplication, never
// emptiness -- unlike :method/:path/:scheme, which all reject an empty
// value inline. That is fine for an ORDINARY request (RFC 9113 doesn't
// mandate a non-empty :authority when present at all), but RFC 9113 §8.5
// says a CONNECT request's :authority "MUST be provided" and "contains
// the host and port to connect to" -- an empty string satisfies neither.
// Found while reviewing this same diff's own CONNECT branch (Angle D,
// full-file read): a CONNECT request with a present-but-empty :authority
// would have set has_authority=true and slipped past the new
// !has_authority check.
fn test_h2_validate_request_pseudo_rejects_connect_with_empty_authority() {
	h2_validate_request_pseudo([
		H2HeaderField{':method', 'CONNECT'},
		H2HeaderField{':authority', ''},
	]) or { return }
	assert false, 'expected an error for a CONNECT request with an empty :authority'
}

// H2NoopPseudoTestTransport is a minimal, do-nothing H2Transport stand-in
// -- build_request (below) never touches c.transport at all (only
// s.headers/s.body), so no real pipe/socket is needed, just something
// satisfying the interface. A local, file-scoped fake rather than reusing
// h2_server_test.v's own new_pipe()/PipeEnd: each _test.v file compiles as
// its own independent unit (confirmed while writing this test -- a first
// attempt to reuse new_pipe() here failed with "unknown function", the
// same isolation h3_server_pseudo_test.v's own module doc comment already
// notes for its file), so a cross-file helper isn't visible here.
struct H2NoopPseudoTestTransport {}

fn (mut t H2NoopPseudoTestTransport) read(mut buf []u8) !int {
	return error_with_code('unused in this test', net.err_timed_out_code)
}

fn (mut t H2NoopPseudoTestTransport) write(buf []u8) !int {
	return buf.len
}

// build_request end-to-end for CONNECT: method decodes correctly and url
// stays empty (there is no :path to populate it from) -- the Handler, not
// this layer, is responsible for CONNECT-specific behavior. Mirrors
// test_h3_build_request_connect_yields_connect_method_and_empty_url
// (h3_server_pseudo_test.v).
fn test_h2_build_request_connect_yields_connect_method_and_empty_url() {
	mut c := &H2ServerConn{
		transport: H2Transport(&H2NoopPseudoTestTransport{})
	}
	s := &H2ServerStream{
		headers: [
			H2HeaderField{':method', 'CONNECT'},
			H2HeaderField{':authority', 'example.com:443'},
		]
	}
	req := c.build_request(s)!
	assert req.method == .connect
	assert req.url == ''
}

// Tests for the HTTP/2 framing layer (RFC 7540 Sections 4 and 6).

fn roundtrip(f H2Frame) !H2Frame {
	encoded := f.encode()
	decoded, consumed := h2_read_frame(encoded)!
	assert consumed == encoded.len, 'consumed ${consumed} != encoded ${encoded.len}'
	return decoded
}

// --- Frame header ---

fn test_frame_header_layout() {
	// DATA frame, length 5, flags END_STREAM, stream 1, payload "hello".
	payload := h2_test_chunk('hello')
	f := H2Frame(H2DataFrame{
		stream_id:  1
		data:       payload
		end_stream: true
	})
	enc := f.encode()
	// 9-byte header: length(3) type(1) flags(1) stream_id(4)
	assert enc[0] == 0 && enc[1] == 0 && enc[2] == 5 // length = 5
	assert enc[3] == h2_frame_data
	assert enc[4] == h2_flag_end_stream
	assert enc[5] == 0 && enc[6] == 0 && enc[7] == 0 && enc[8] == 1 // stream 1
	assert enc[9..] == payload

	h := h2_parse_frame_header(enc)!
	assert h.length == 5
	assert h.typ == h2_frame_data
	assert h.flags == h2_flag_end_stream
	assert h.stream_id == 1
}

fn test_frame_header_clears_reserved_bit() {
	// The reserved high bit of the stream id must be ignored on read.
	raw := [u8(0), 0, 0, h2_frame_window_update, 0, 0xff, 0xff, 0xff, 0xff, 0, 0, 0, 1]
	h := h2_parse_frame_header(raw)!
	assert h.stream_id == 0x7fff_ffff
}

// --- Round-trips for each frame type ---

fn test_roundtrip_data() {
	data := h2_test_chunk('abc')
	got := roundtrip(H2DataFrame{
		stream_id:  3
		data:       data
		end_stream: true
	})!
	d := got as H2DataFrame
	assert d.stream_id == 3
	assert d.data == data
	assert d.end_stream
}

fn test_roundtrip_headers_plain() {
	fragment := [u8(0x82), 0x86, 0x84]
	got := roundtrip(H2HeadersFrame{
		stream_id:   1
		fragment:    fragment
		end_stream:  true
		end_headers: true
	})!
	h := got as H2HeadersFrame
	assert h.stream_id == 1
	assert h.fragment == fragment
	assert h.end_stream
	assert h.end_headers
	assert !h.has_priority
}

fn test_roundtrip_headers_with_priority() {
	fragment := [u8(0x88)]
	got := roundtrip(H2HeadersFrame{
		stream_id:    5
		fragment:     fragment
		end_headers:  true
		has_priority: true
		exclusive:    true
		stream_dep:   3
		weight:       201
	})!
	h := got as H2HeadersFrame
	assert h.has_priority
	assert h.exclusive
	assert h.stream_dep == 3
	assert h.weight == 201
	assert h.fragment == fragment
}

fn test_roundtrip_priority() {
	got := roundtrip(H2PriorityFrame{
		stream_id:  7
		exclusive:  false
		stream_dep: 1
		weight:     16
	})!
	p := got as H2PriorityFrame
	assert p.stream_id == 7
	assert p.stream_dep == 1
	assert p.weight == 16
	assert !p.exclusive
}

fn test_roundtrip_rst_stream() {
	got := roundtrip(H2RstStreamFrame{
		stream_id:  9
		error_code: u32(H2ErrorCode.cancel)
	})!
	r := got as H2RstStreamFrame
	assert r.stream_id == 9
	assert r.error_code == u32(H2ErrorCode.cancel)
}

fn test_roundtrip_settings() {
	got := roundtrip(H2SettingsFrame{
		settings: [
			H2Setting{h2_settings_header_table_size, 4096},
			H2Setting{h2_settings_enable_push, 0},
			H2Setting{h2_settings_initial_window_size, 65535},
		]
	})!
	s := got as H2SettingsFrame
	assert !s.ack
	assert s.settings.len == 3
	assert s.settings[0].id == h2_settings_header_table_size
	assert s.settings[0].value == 4096
	assert s.settings[1].id == h2_settings_enable_push
	assert s.settings[1].value == 0
	assert s.settings[2].value == 65535
}

fn test_roundtrip_settings_ack() {
	got := roundtrip(H2SettingsFrame{
		ack: true
	})!
	s := got as H2SettingsFrame
	assert s.ack
	assert s.settings.len == 0
}

fn test_roundtrip_push_promise() {
	fragment := [u8(0x82), 0x84]
	got := roundtrip(H2PushPromiseFrame{
		stream_id:          1
		promised_stream_id: 2
		fragment:           fragment
		end_headers:        true
	})!
	p := got as H2PushPromiseFrame
	assert p.stream_id == 1
	assert p.promised_stream_id == 2
	assert p.fragment == fragment
	assert p.end_headers
}

fn test_roundtrip_ping() {
	data := [u8(1), 2, 3, 4, 5, 6, 7, 8]
	got := roundtrip(H2PingFrame{
		ack:  true
		data: data
	})!
	p := got as H2PingFrame
	assert p.ack
	assert p.data == data
}

fn test_roundtrip_goaway() {
	debug_data := h2_test_chunk('oops')
	got := roundtrip(H2GoawayFrame{
		last_stream_id: 7
		error_code:     u32(H2ErrorCode.protocol_error)
		debug_data:     debug_data
	})!
	g := got as H2GoawayFrame
	assert g.last_stream_id == 7
	assert g.error_code == u32(H2ErrorCode.protocol_error)
	assert g.debug_data == debug_data
}

fn test_roundtrip_window_update() {
	got := roundtrip(H2WindowUpdateFrame{
		stream_id:             0
		window_size_increment: 65535
	})!
	w := got as H2WindowUpdateFrame
	assert w.stream_id == 0
	assert w.window_size_increment == 65535
}

fn test_roundtrip_continuation() {
	fragment := [u8(0x40), 0x88]
	got := roundtrip(H2ContinuationFrame{
		stream_id:   3
		fragment:    fragment
		end_headers: true
	})!
	c := got as H2ContinuationFrame
	assert c.stream_id == 3
	assert c.fragment == fragment
	assert c.end_headers
}

// --- Padding ---

fn test_data_padding_decode() {
	data := h2_test_chunk('hi')
	// Hand-built padded DATA frame: pad length 3, data "hi", 3 pad bytes.
	mut payload := [u8(3)] // pad length
	payload << data
	payload << [u8(0), 0, 0] // padding
	raw := h2_frame_bytes(h2_frame_data, h2_flag_padded, 1, payload)
	frame, _ := h2_read_frame(raw)!
	d := frame as H2DataFrame
	assert d.data == data
}

fn test_padding_length_exceeds_frame_rejected() {
	// pad length 5 but only 2 bytes of payload after it -> error.
	payload := [u8(5), 0x61, 0x62]
	raw := h2_frame_bytes(h2_frame_data, h2_flag_padded, 1, payload)
	h2_read_frame(raw) or { return }
	assert false, 'expected pad-length error'
}

// --- Unknown frames ---

fn test_unknown_frame_preserved() {
	payload := [u8(0xde), 0xad, 0xbe, 0xef]
	// Type 0x16 is not defined; it must be preserved, not rejected.
	raw := h2_frame_bytes(0x16, 0x0, 0, payload)
	frame, consumed := h2_read_frame(raw)!
	assert consumed == raw.len
	u := frame as H2UnknownFrame
	assert u.header.typ == 0x16
	assert u.payload == payload
	// And it round-trips back to the same bytes.
	assert frame.encode() == raw
}

// --- Structural validation ---

fn test_read_frame_truncated_payload() {
	// Header claims 10 bytes of payload but none follow.
	raw := [u8(0), 0, 10, h2_frame_data, 0, 0, 0, 0, 1]
	h2_read_frame(raw) or { return }
	assert false, 'expected truncated payload error'
}

fn test_settings_bad_length_rejected() {
	// SETTINGS payload not a multiple of 6.
	raw := h2_frame_bytes(h2_frame_settings, 0, 0, [u8(0), 1, 0, 0, 0])
	h2_read_frame(raw) or { return }
	assert false, 'expected SETTINGS length error'
}

fn test_settings_ack_with_payload_rejected() {
	raw := h2_frame_bytes(h2_frame_settings, h2_flag_ack, 0, [u8(0), 1, 0, 0, 0x10, 0])
	h2_read_frame(raw) or { return }
	assert false, 'expected SETTINGS ACK payload error'
}

fn test_window_update_bad_length_rejected() {
	raw := h2_frame_bytes(h2_frame_window_update, 0, 0, [u8(0), 0, 1])
	h2_read_frame(raw) or { return }
	assert false, 'expected WINDOW_UPDATE length error'
}

fn test_ping_bad_length_rejected() {
	raw := h2_frame_bytes(h2_frame_ping, 0, 0, [u8(1), 2, 3, 4])
	h2_read_frame(raw) or { return }
	assert false, 'expected PING length error'
}

fn test_data_on_stream_zero_rejected() {
	raw := h2_frame_bytes(h2_frame_data, 0, 0, h2_test_chunk('x'))
	h2_read_frame(raw) or { return }
	assert false, 'expected DATA-on-stream-0 error'
}

fn test_settings_on_nonzero_stream_rejected() {
	raw := h2_frame_bytes(h2_frame_settings, 0, 1, [])
	h2_read_frame(raw) or { return }
	assert false, 'expected SETTINGS-on-stream-1 error'
}

// --- Multiple frames back to back ---

fn test_read_consecutive_frames() {
	data := h2_test_chunk('one')
	mut buf := []u8{cap: 3 * h2_frame_header_len + data.len + 8}
	buf << H2Frame(H2SettingsFrame{}).encode()
	buf << H2Frame(H2DataFrame{
		stream_id: 1
		data:      data
	}).encode()
	buf << H2Frame(H2PingFrame{
		data: [u8(0), 0, 0, 0, 0, 0, 0, 9]
	}).encode()

	mut pos := 0
	f1, c1 := h2_read_frame(buf[pos..])!
	pos += c1
	f2, c2 := h2_read_frame(buf[pos..])!
	pos += c2
	f3, c3 := h2_read_frame(buf[pos..])!
	pos += c3
	assert pos == buf.len
	assert f1 is H2SettingsFrame
	d := f2 as H2DataFrame
	assert d.data == data
	p := f3 as H2PingFrame
	assert p.data[7] == 9
}

// Tests for the HPACK implementation (RFC 7541). The byte sequences below are
// the worked examples from RFC 7541 Appendix C; decoding them is the canonical
// correctness check for an HPACK decoder.

// hexb parses a hex string (spaces allowed) into bytes.
fn hexb(s string) []u8 {
	mut out := []u8{cap: s.len / 2}
	mut hi := u8(0)
	mut have_hi := false
	for c in s {
		if c == ` ` || c == `\n` {
			continue
		}
		if have_hi {
			out << (hi << 4) | hex_nibble(c)
		} else {
			hi = hex_nibble(c)
		}
		have_hi = !have_hi
	}
	return out
}

fn hex_nibble(c u8) u8 {
	return match c {
		`0`...`9` { c - `0` }
		`a`...`f` { c - `a` + 10 }
		`A`...`F` { c - `A` + 10 }
		else { 0 }
	}
}

fn assert_fields(got []H2HeaderField, want [][]string) {
	assert got.len == want.len, 'field count: got ${got.len}, want ${want.len}'
	for i, w in want {
		assert got[i].name == w[0], 'field ${i} name: got "${got[i].name}", want "${w[0]}"'
		assert got[i].value == w[1], 'field ${i} value: got "${got[i].value}", want "${w[1]}"'
	}
}

// --- Integer representation (RFC 7541 Section 5.1) ---

fn test_hpack_integer_examples() {
	// C.1.1: encode 10 with a 5-bit prefix -> single byte 0x0a.
	mut b := []u8{cap: 3}
	h2_hpack_write_int(mut b, 10, 5, 0)
	assert b == [u8(0x0a)]
	mut r := H2HpackReader{
		buf: b
	}
	assert r.read_int(5)! == 10

	// C.1.2: encode 1337 with a 5-bit prefix -> 0x1f 0x9a 0x0a.
	b.clear()
	h2_hpack_write_int(mut b, 1337, 5, 0)
	assert b == [u8(0x1f), 0x9a, 0x0a]
	r = H2HpackReader{
		buf: b
	}
	assert r.read_int(5)! == 1337

	// C.1.3: encode 42 with an 8-bit prefix -> single byte 0x2a.
	b.clear()
	h2_hpack_write_int(mut b, 42, 8, 0)
	assert b == [u8(0x2a)]
	r = H2HpackReader{
		buf: b
	}
	assert r.read_int(8)! == 42
}

fn test_hpack_integer_overflow_rejected() {
	// A run of continuation bytes with the high bit always set must not loop
	// forever or overflow; it should error.
	bad := [u8(0x1f), 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80]
	mut r := H2HpackReader{
		buf: bad
	}
	r.read_int(5) or { return }
	assert false, 'expected integer overflow error'
}

// --- Huffman coding (RFC 7541 Section 5.2) ---

fn test_huffman_roundtrip() {
	samples := ['', 'www.example.com', 'no-cache', 'custom-value', '/sample/path',
		'Mon, 21 Oct 2013 20:13:21 GMT', 'https://www.example.com', 'private']
	for s in samples {
		enc := h2_huffman_encode(s.bytes())
		dec := h2_huffman_decode(enc)!
		assert dec.bytestr() == s, 'huffman roundtrip failed for "${s}"'
	}
}

fn test_huffman_known_vector() {
	// "www.example.com" Huffman-encoded, from RFC 7541 C.4.1.
	enc := hexb('f1e3c2e5f23a6ba0ab90f4ff')
	dec := h2_huffman_decode(enc)!
	assert_h2_text(dec, 'www.example.com')
}

fn test_huffman_codes_rebuilt_from_lengths() {
	// The HPACK table now ships only the bit lengths; the canonical codes are
	// rebuilt at startup via compress.huffman. Pin a few known codes from RFC 7541
	// Appendix B so a bad rebuild (or a future builder change) is caught.
	assert h2_huffman_table.codes.len == 257
	assert h2_huffman_table.lengths.len == 257
	// symbol 0 (NUL): 0x1ff8 / 13 bits
	assert h2_huffman_table.codes[0] == 0x1ff8
	assert h2_huffman_table.lengths[0] == 13
	// '0' (0x30): 0x0 / 5 bits, '1': 0x1 / 5 bits, 'a' (0x61): 0x3 / 5 bits
	assert h2_huffman_table.codes[0x30] == 0x0
	assert h2_huffman_table.lengths[0x30] == 5
	assert h2_huffman_table.codes[0x31] == 0x1
	assert h2_huffman_table.codes[0x61] == 0x3
	// EOS (256): 0x3fffffff / 30 bits
	assert h2_huffman_table.codes[256] == 0x3fffffff
	assert h2_huffman_table.lengths[256] == 30
}

fn test_huffman_rejects_padding_not_all_ones() {
	// Valid encoding of "0" is 5 bits (00000); pad the rest of the byte with
	// zeros instead of ones -> invalid per RFC 7541 Section 5.2.
	bad := [u8(0x00)] // '0' code is 00000, then 000 padding (not all ones)
	h2_huffman_decode(bad) or { return }
	assert false, 'expected invalid huffman padding error'
}

// --- C.2: Header field representations ---

fn test_hpack_c_2_1_literal_incremental() {
	mut d := H2HpackDecoder{}
	fields := d.decode(hexb('400a 6375 7374 6f6d 2d6b 6579 0d63 7573 746f 6d2d 6865 6164 6572'))!
	assert_fields(fields, [['custom-key', 'custom-header']])
	// Added to the dynamic table: size = 10 + 13 + 32 = 55.
	assert d.dyn_table.entries.len == 1
	assert d.dyn_table.cur_size == 55
	assert d.dyn_table.entries[0].name == 'custom-key'
}

fn test_hpack_c_2_2_literal_without_indexing() {
	mut d := H2HpackDecoder{}
	fields := d.decode(hexb('040c 2f73 616d 706c 652f 7061 7468'))!
	assert_fields(fields, [[':path', '/sample/path']])
	assert d.dyn_table.entries.len == 0
}

fn test_hpack_c_2_3_never_indexed() {
	mut d := H2HpackDecoder{}
	fields := d.decode(hexb('1008 7061 7373 776f 7264 0673 6563 7265 74'))!
	assert_fields(fields, [['password', 'secret']])
	assert d.dyn_table.entries.len == 0
}

fn test_hpack_c_2_4_indexed() {
	mut d := H2HpackDecoder{}
	fields := d.decode(hexb('82'))!
	assert_fields(fields, [[':method', 'GET']])
}

// --- C.3: Request sequence without Huffman, shared decoder ---

fn test_hpack_c_3_request_sequence() {
	mut d := H2HpackDecoder{}

	f1 := d.decode(hexb('8286 8441 0f77 7777 2e65 7861 6d70 6c65 2e63 6f6d'))!
	assert_fields(f1, [[':method', 'GET'], [':scheme', 'http'], [':path', '/'],
		[':authority', 'www.example.com']])
	assert d.dyn_table.cur_size == 57

	f2 := d.decode(hexb('8286 84be 5808 6e6f 2d63 6163 6865'))!
	assert_fields(f2, [[':method', 'GET'], [':scheme', 'http'], [':path', '/'],
		[':authority', 'www.example.com'], ['cache-control', 'no-cache']])

	f3 :=
		d.decode(hexb('8287 85bf 400a 6375 7374 6f6d 2d6b 6579 0c63 7573 746f 6d2d 7661 6c75 65'))!
	assert_fields(f3, [[':method', 'GET'], [':scheme', 'https'], [':path', '/index.html'],
		[':authority', 'www.example.com'], ['custom-key', 'custom-value']])
}

// --- C.4: Request sequence with Huffman, shared decoder ---

fn test_hpack_c_4_request_sequence_huffman() {
	mut d := H2HpackDecoder{}

	f1 := d.decode(hexb('8286 8441 8cf1 e3c2 e5f2 3a6b a0ab 90f4 ff'))!
	assert_fields(f1, [[':method', 'GET'], [':scheme', 'http'], [':path', '/'],
		[':authority', 'www.example.com']])

	f2 := d.decode(hexb('8286 84be 5886 a8eb 1064 9cbf'))!
	assert_fields(f2, [[':method', 'GET'], [':scheme', 'http'], [':path', '/'],
		[':authority', 'www.example.com'], ['cache-control', 'no-cache']])

	f3 := d.decode(hexb('8287 85bf 4088 25a8 49e9 5ba9 7d7f 8925 a849 e95b b8e8 b4bf'))!
	assert_fields(f3, [[':method', 'GET'], [':scheme', 'https'], [':path', '/index.html'],
		[':authority', 'www.example.com'], ['custom-key', 'custom-value']])
}

// --- Dynamic table eviction (RFC 7541 Sections 4.3, 4.4) ---

fn test_dyn_table_eviction_on_add() {
	// Mirrors python-hpack's eviction test: a 66-byte table holds only one of
	// these two entries at a time.
	mut t := H2DynTable{
		max_size: 66
	}
	t.add('a', 'b') // size = 1 + 1 + 32 = 34
	assert t.entries.len == 1
	assert t.cur_size == 34
	t.add('long-custom-header', 'longish value') // size = 18 + 13 + 32 = 63
	assert t.entries.len == 1
	assert t.entries[0].name == 'long-custom-header'
	assert t.cur_size == 63
}

fn test_dyn_table_oversized_entry_empties_table() {
	mut t := H2DynTable{
		max_size: 64
	}
	t.add('a', 'b')
	assert t.entries.len == 1
	// An entry larger than the whole table empties it and is not added.
	t.add('x'.repeat(100), '')
	assert t.entries.len == 0
	assert t.cur_size == 0
}

fn test_dyn_table_resize_evicts() {
	mut t := H2DynTable{}
	t.add('a', 'b')
	t.add('c', 'd')
	assert t.entries.len == 2
	t.set_max_size(34) // room for exactly one 34-byte entry (the newest)
	assert t.entries.len == 1
	assert t.entries[0].name == 'c'
	t.set_max_size(0)
	assert t.entries.len == 0
	assert t.cur_size == 0
}

// A "size update then re-add" sequence exercised through the decoder: an
// indexed reference to an evicted entry must fail.
fn test_decoder_dynamic_indexing_and_eviction() {
	mut d := H2HpackDecoder{}
	// Literal incremental indexing of custom-key: custom-header (size 55).
	_ := d.decode(hexb('400a 6375 7374 6f6d 2d6b 6579 0d63 7573 746f 6d2d 6865 6164 6572'))!
	assert d.dyn_table.entries.len == 1
	// Index 62 now refers to that entry.
	f := d.decode([u8(0xbe)])!
	assert_fields(f, [['custom-key', 'custom-header']])
	// Shrinking the table to 0 evicts it; index 62 is then out of range.
	d.decode([u8(0x20)])! // dynamic table size update to 0
	assert d.dyn_table.entries.len == 0
	d.decode([u8(0xbe)]) or { return }
	assert false, 'expected out-of-range error after eviction'
}

// --- Encoder + round-trip ---

fn test_hpack_encode_indexed_static() {
	mut e := H2HpackEncoder{}
	// :method GET is static index 2 -> single byte 0x82.
	out := e.encode([H2HeaderField{':method', 'GET'}])
	assert out == [u8(0x82)]
}

fn test_hpack_roundtrip() {
	fields := [
		H2HeaderField{':method', 'GET'},
		H2HeaderField{':scheme', 'https'},
		H2HeaderField{':authority', 'example.com'},
		H2HeaderField{':path', '/index.html'},
		H2HeaderField{'user-agent', 'v.http/0.1'},
		H2HeaderField{'accept', '*/*'},
		H2HeaderField{'cookie', 'session=abc123'},
	]
	mut e := H2HpackEncoder{}
	mut d := H2HpackDecoder{}
	encoded := e.encode(fields)
	decoded := d.decode(encoded)!
	assert_fields(decoded, [[':method', 'GET'], [':scheme', 'https'], [':authority', 'example.com'],
		[':path', '/index.html'], ['user-agent', 'v.http/0.1'], ['accept', '*/*'],
		['cookie', 'session=abc123']])
}

// --- Decoder error handling ---

fn test_hpack_rejects_zero_index() {
	mut d := H2HpackDecoder{}
	d.decode([u8(0x80)]) or { return } // indexed header field, index 0
	assert false, 'expected error for index 0'
}

fn test_hpack_rejects_out_of_range_index() {
	mut d := H2HpackDecoder{}
	d.decode([u8(0xff), 0x00]) or { return } // index 62, dynamic table empty
	assert false, 'expected error for out-of-range index'
}

fn test_hpack_rejects_size_update_after_field() {
	mut d := H2HpackDecoder{}
	// Indexed field (0x82) followed by a dynamic table size update (0x20).
	d.decode([u8(0x82), 0x20]) or { return }
	assert false, 'expected error for size update after field'
}

fn test_hpack_rejects_size_update_over_limit() {
	mut d := H2HpackDecoder{}
	d.set_max_dynamic_size(4096)
	// 0x3f e0 0f = dynamic table size update to 4096+... well over 4096.
	// Dynamic table size update to 8192 (> 4096 limit).
	d.decode([u8(0x3f), 0xe1, 0x3f]) or { return }
	assert false, 'expected error for size update over limit'
}

fn test_hpack_rejects_size_update_with_negative_limit() {
	mut d := H2HpackDecoder{}
	d.set_max_dynamic_size(-1)
	// Even a zero size update exceeds a negative limit.
	d.decode([u8(0x20)]) or {
		assert err.msg() == 'hpack: dynamic table size update 0 exceeds limit -1'
		assert d.dyn_table.max_size == -1
		return
	}
	assert false, 'expected error for size update with a negative limit'
}

fn test_hpack_rejects_truncating_size_update() {
	mut d := H2HpackDecoder{}
	// A size update of 2^63 narrows to 0 as a 32-bit int and to a negative
	// 64-bit int, so it must be checked against the limit before narrowing.
	mut block := []u8{cap: 10}
	h2_hpack_write_int(mut block, u64(1) << 63, 5, 0x20)
	d.decode(block) or {
		assert d.dyn_table.max_size == h2_hpack_default_table_size
		return
	}
	assert false, 'expected error for size update 2^63, got table size ${d.dyn_table.max_size}'
}

fn test_hpack_rejects_truncating_index() {
	mut d := H2HpackDecoder{}
	// Insert one dynamic entry, so dynamic index 1 (HPACK index 62) is valid.
	_ := d.decode(hexb('400a 6375 7374 6f6d 2d6b 6579 0d63 7573 746f 6d2d 6865 6164 6572'))!
	// Indexed representation with idx = 2^32 + 62: it truncates to 62 (a valid
	// dynamic index) when narrowed to a 32-bit int, but must be rejected.
	mut block := []u8{cap: 6}
	h2_hpack_write_int(mut block, u64(0x1_0000_0000) + 62, 7, 0x80)
	d.decode(block) or { return }
	assert false, 'expected out-of-range error for truncating index'
}

fn test_hpack_rejects_truncating_string_length() {
	mut d := H2HpackDecoder{}
	mut block := []u8{cap: 8}
	block << 0x00 // literal without indexing, name index 0
	block << 0x00 // empty name (H=0, length 0)
	// Value string length = 2^32 + 5, which truncates to 5 in a 32-bit int.
	h2_hpack_write_int(mut block, u64(0x1_0000_0000) + 5, 7, 0x00)
	// No value bytes follow; the oversized length must be rejected cleanly.
	d.decode(block) or { return }
	assert false, 'expected length-exceeds-buffer error for truncating string length'
}

// A decoded HTTP/2 field is copied into an `http.Header` before the message
// reaches the application: by `h2_response_to_http` on the client, and by
// `H2ServerConn.build_request` on the server. `Header.add_custom` refuses a
// name that is not a token and a field past `max_headers`, and both callers
// used to ignore that, so the message was delivered without the field.
//
// These tests check that such a message is refused instead (RFC 9113
// sections 8.1.1 and 8.2.1), together with a value that contains CR, LF or
// NUL, and that unusual but legal fields still arrive unchanged. The client
// is driven through the glue that `fetch` uses for both of its HTTP/2 paths:
// `Request.h2_exchange` over an `H2Conn`, and `do_h2` over an `H2MuxConn`.
// The server is `serve_h2_conn`. No socket is involved.

// pipe_read_timeout fails a read that waits this long, so that a missing
// answer fails the test instead of blocking it.
const pipe_read_timeout = 20 * time.second

// FieldPipeBuf is a one-way in-memory byte queue with blocking reads.
struct FieldPipeBuf {
mut:
	mu       &sync.Mutex = sync.new_mutex()
	data     []u8
	readable chan bool = chan bool{cap: 1}
	closed   bool
}

fn (mut p FieldPipeBuf) write(buf []u8) !int {
	p.mu.lock()
	defer {
		p.mu.unlock()
	}
	if p.closed {
		return error('pipe: write to a closed pipe')
	}
	p.data << buf
	// A single notification covers all pending writes to this single-reader pipe.
	p.readable.try_push(true)
	return buf.len
}

fn (mut p FieldPipeBuf) read(mut buf []u8) !int {
	start := time.now()
	for {
		p.mu.lock()
		if p.data.len > 0 {
			n := copy(mut buf, p.data)
			p.data.delete_many(0, n)
			p.mu.unlock()
			return n
		}
		closed := p.closed
		p.mu.unlock()
		if closed {
			return error('pipe: closed')
		}
		remaining := pipe_read_timeout - time.since(start)
		if remaining <= 0 {
			return error('pipe: nothing to read after ${pipe_read_timeout}')
		}
		select {
			_ := <-p.readable {
			}
			remaining {
				return error('pipe: nothing to read after ${pipe_read_timeout}')
			}
		}
	}
	return 0
}

fn (mut p FieldPipeBuf) close() {
	p.mu.lock()
	p.closed = true
	p.readable.try_push(true)
	p.mu.unlock()
}

// FieldPipeEnd is one end of a two-way pipe. It satisfies H2Transport.
@[heap]
struct FieldPipeEnd {
mut:
	incoming &FieldPipeBuf
	outgoing &FieldPipeBuf
}

fn (mut p FieldPipeEnd) read(mut buf []u8) !int {
	return p.incoming.read(mut buf)!
}

fn (mut p FieldPipeEnd) write(buf []u8) !int {
	return p.outgoing.write(buf)!
}

fn (mut p FieldPipeEnd) close() {
	p.incoming.close()
	p.outgoing.close()
}

fn new_field_pipe() (&FieldPipeEnd, &FieldPipeEnd) {
	mut a := &FieldPipeBuf{}
	mut b := &FieldPipeBuf{}
	return &FieldPipeEnd{
		incoming: b
		outgoing: a
	}, &FieldPipeEnd{
		incoming: a
		outgoing: b
	}
}

// FrameSource reads HTTP/2 frames from a pipe end.
struct FrameSource {
mut:
	end &FieldPipeEnd
	buf []u8
}

fn (mut s FrameSource) fill(n int) ! {
	for s.buf.len < n {
		mut tmp := []u8{len: 4096}
		got := s.end.read(mut tmp)!
		s.buf << tmp[..got]
	}
}

fn (mut s FrameSource) skip(n int) ! {
	s.fill(n)!
	s.buf = s.buf[n..].clone()
}

fn (mut s FrameSource) next() !H2Frame {
	s.fill(h2_frame_header_len)!
	header := h2_parse_frame_header(s.buf)!
	total := h2_frame_header_len + int(header.length)
	s.fill(total)!
	frame := h2_parse_frame(header, s.buf[h2_frame_header_len..total])!
	s.buf = s.buf[total..].clone()
	return frame
}

// message_frames returns the frames of one message on stream `id`: a HEADERS
// block with `fields`, a DATA frame when `body` is not empty, and a trailing
// HEADERS block when `trailers` is not empty.
fn message_frames(mut enc H2HpackEncoder, id u32, fields []H2HeaderField, body string, trailers []H2HeaderField) []u8 {
	mut out := H2Frame(H2HeadersFrame{
		stream_id:   id
		fragment:    enc.encode(fields)
		end_headers: true
		end_stream:  body == '' && trailers.len == 0
	}).encode()
	if body != '' {
		out << H2Frame(H2DataFrame{
			stream_id:  id
			data:       h2_test_chunk(body)
			end_stream: trailers.len == 0
		}).encode()
	}
	if trailers.len > 0 {
		out << H2Frame(H2HeadersFrame{
			stream_id:   id
			fragment:    enc.encode(trailers)
			end_headers: true
			end_stream:  true
		}).encode()
	}
	return out
}

// with_byte returns `prefix`, the byte `b`, and `suffix`.
fn with_byte(prefix string, b u8, suffix string) string {
	mut bytes := prefix.bytes()
	bytes << b
	bytes << suffix.bytes()
	return bytes.bytestr()
}

// undeliverable_names returns field names that pass the lowercase and
// non-empty checks, and that are not tokens (RFC 9110 section 5.1), so
// that a `Header` can not store them.
fn undeliverable_names() []string {
	return ['x bad', 'x:bad', 'x@bad', 'x(bad)', with_byte('x', 0, 'bad'), 'x\rbad', 'x\nbad',
		with_byte('x', 0x7f, 'bad'), with_byte('x-caf', 0xe9, '')]
}

// forbidden_values returns field values that contain CR, LF or NUL, at the
// start, in the middle and at the end.
fn forbidden_values() []string {
	mut values := []string{cap: 9}
	for b in [u8(`\r`), `\n`, 0] {
		values << with_byte('a', b, 'x-injected: 1')
		values << with_byte('', b, 'a')
		values << with_byte('a', b, '')
	}
	return values
}

// legal_fields returns fields that are unusual and well-formed: a TAB inside
// a value, bytes above 0x7f, an empty value, and a name made of the token
// characters that are not letters.
fn legal_fields() []H2HeaderField {
	return [
		H2HeaderField{'x-tab', 'a\tb'},
		H2HeaderField{'x-utf8', 'caf\xc3\xa9'},
		H2HeaderField{'x-obs-text', [u8(0x80), 0xe9, 0xff].bytestr()},
		H2HeaderField{'x-empty', ''},
		H2HeaderField{"x!#$%&'*+-.^_`|~0", 'token'},
	]
}

// numbered_fields returns `n` fields `<prefix>0` .. `<prefix><n-1>`, each
// with its number as the value.
fn numbered_fields(prefix string, n int) []H2HeaderField {
	return []H2HeaderField{len: n, init: H2HeaderField{'${prefix}${index}', index.str()}}
}

// assert_in_header checks that `h` holds each of `fields`, with the value unchanged.
fn assert_in_header(h Header, fields []H2HeaderField, label string) {
	for f in fields {
		assert h.custom_values(f.name) == [f.value], '${label}: field `${f.name}`'
	}
}

// --- client -------------------------------------------------------------------

// ScriptedTransport plays a fixed script of server bytes to the synchronous client.
struct ScriptedTransport {
mut:
	inbound []u8
	rpos    int
}

fn (mut t ScriptedTransport) read(mut buf []u8) !int {
	if t.rpos >= t.inbound.len {
		return error('eof')
	}
	n := if t.inbound.len - t.rpos > buf.len { buf.len } else { t.inbound.len - t.rpos }
	for i in 0 .. n {
		buf[i] = t.inbound[t.rpos + i]
	}
	t.rpos += n
	return n
}

fn (mut t ScriptedTransport) write(buf []u8) !int {
	return buf.len
}

// fetch_sync runs a GET over an `H2Conn`, the client of the one-shot https
// path, against a server that answers with the given response.
fn fetch_sync(fields []H2HeaderField, body string, trailers []H2HeaderField) !Response {
	mut enc := H2HpackEncoder{}
	mut inbound := H2Frame(H2SettingsFrame{}).encode()
	inbound << H2Frame(H2SettingsFrame{
		ack: true
	}).encode()
	inbound << message_frames(mut enc, 1, fields, body, trailers)
	mut conn := new_h2_conn(&ScriptedTransport{
		inbound: inbound
	})
	req := Request{}
	return req.h2_exchange(mut conn, .get, 'example.com', 443, '/', '', new_header())
}

// answer_request plays the server of one multiplexed connection: it answers
// the request HEADERS with the given response, and reads what the client
// sends until the pipe is closed.
fn answer_request(mut end FieldPipeEnd, fields []H2HeaderField, body string, trailers []H2HeaderField) {
	mut frames := FrameSource{
		end: end
	}
	frames.skip(h2_client_preface.len) or { return }
	end.write(H2Frame(H2SettingsFrame{}).encode()) or { return }
	mut enc := H2HpackEncoder{}
	for {
		frame := frames.next() or { return }
		match frame {
			H2SettingsFrame {
				if !frame.ack {
					end.write(H2Frame(H2SettingsFrame{
						ack: true
					}).encode()) or { return }
				}
			}
			H2HeadersFrame {
				end.write(message_frames(mut enc, frame.stream_id, fields, body, trailers)) or {
					return
				}
			}
			else {}
		}
	}
}

// fetch_mux runs a GET over an `H2MuxConn`, the client of the pooled https
// path, against a server that answers with the given response.
fn fetch_mux(fields []H2HeaderField, body string, trailers []H2HeaderField) !Response {
	mut client_end, mut server_end := new_field_pipe()
	mut conn := new_h2_mux_conn(client_end, fn [mut client_end] () {
		client_end.close()
	})
	server := spawn answer_request(mut server_end, fields, body, trailers)
	defer {
		// Closes the pipe, which ends the reader of `conn` and the server.
		conn.release()
		server.wait()
	}
	req := &Request{}
	return do_h2(req, mut conn, .get, 'example.com', 443, '/', '', new_header())
}

// ClientResult is what a GET returned: a response, or an error.
struct ClientResult {
	client   string // which client ran the request
	ok       bool
	resp     Response
	err_msg  string
	too_many bool // the error is a HeaderLimitError
}

// summary describes the result for an assert message.
fn (r ClientResult) summary() string {
	if r.ok {
		return '${r.client}: got a ${r.resp.status_code} response with the fields ${r.resp.header.keys()}'
	}
	return '${r.client}: ${r.err_msg}'
}

// client_error returns the result of `client` for a request that failed with `err`.
fn client_error(client string, err IError) ClientResult {
	return ClientResult{
		client:   client
		err_msg:  err.msg()
		too_many: err is HeaderLimitError
	}
}

// fetch_both runs the same exchange over both clients.
fn fetch_both(fields []H2HeaderField, body string, trailers []H2HeaderField) []ClientResult {
	mut results := []ClientResult{cap: 2}
	if resp := fetch_sync(fields, body, trailers) {
		results << ClientResult{
			client: 'H2Conn'
			ok:     true
			resp:   resp
		}
	} else {
		results << client_error('H2Conn', err)
	}
	if resp := fetch_mux(fields, body, trailers) {
		results << ClientResult{
			client: 'H2MuxConn'
			ok:     true
			resp:   resp
		}
	} else {
		results << client_error('H2MuxConn', err)
	}
	return results
}

// response_with returns the header block of a 200 response with `fields`.
fn response_with(fields ...H2HeaderField) []H2HeaderField {
	mut block := [H2HeaderField{':status', '200'}, H2HeaderField{'content-type', 'text/plain'}]
	block << fields
	return block
}

fn test_client_fails_for_a_response_field_with_an_invalid_name() {
	for name in undeliverable_names() {
		for r in fetch_both(response_with(H2HeaderField{name, 'v'}), 'body', []) {
			assert !r.ok, '${name.bytes()}: ${r.summary()}'
			assert r.err_msg.contains('malformed response: invalid header field name'), '${name.bytes()}: ${r.summary()}'
		}
	}
}

fn test_client_fails_for_a_response_field_value_with_cr_lf_or_nul() {
	for value in forbidden_values() {
		for r in fetch_both(response_with(H2HeaderField{'x-note', value}), 'body', []) {
			assert !r.ok, '${value.bytes()}: ${r.summary()}'
			assert r.err_msg.contains('malformed response: forbidden NUL/CR/LF octet in value of "x-note"'), '${value.bytes()}: ${r.summary()}'
		}
	}
}

fn test_client_fails_for_a_response_with_conflicting_content_length_values() {
	// RFC 9110 section 8.6. The 4-byte body matches one of the two values.
	for lengths in [['0', '4'], ['4', '0']] {
		fields := response_with(H2HeaderField{'content-length', lengths[0]}, H2HeaderField{'content-length', lengths[1]})
		for r in fetch_both(fields, 'body', []) {
			assert !r.ok, '${lengths}: ${r.summary()}'
			assert r.err_msg.contains('malformed response: conflicting content-length values ${lengths[0]} and ${lengths[1]}'), '${lengths}: ${r.summary()}'
		}
	}
}

fn test_client_fails_for_conflicting_content_length_values_past_the_u64_range() {
	// A 304 response has no body length check that would reject them later.
	lengths := ['18446744073709551616', '18446744073709551617']
	for status in ['200', '304'] {
		fields := [H2HeaderField{':status', status}, H2HeaderField{'content-length', lengths[0]},
			H2HeaderField{'content-length', lengths[1]}]
		for r in fetch_both(fields, '', []) {
			assert !r.ok, '${status}: ${r.summary()}'
			assert r.err_msg.contains('malformed response: conflicting content-length values ${lengths[0]} and ${lengths[1]}'), '${status}: ${r.summary()}'
		}
	}
}

fn test_client_delivers_a_response_with_repeated_equal_content_length_values() {
	// Values that differ only in leading zeros are equal.
	cases := [['4', '4', 'body'], ['04', '4', 'body'], ['4', '0004', 'body'], ['00', '0', '']]
	for c in cases {
		fields := response_with(H2HeaderField{'content-length', c[0]}, H2HeaderField{'content-length', c[1]})
		for r in fetch_both(fields, c[2], []) {
			assert r.ok, '${c}: ${r.summary()}'
			assert r.resp.body == c[2]
		}
	}
}

fn test_client_fails_for_an_invalid_field_in_a_trailer_section() {
	for name in undeliverable_names() {
		for r in fetch_both(response_with(), 'body', [H2HeaderField{name, 'v'}]) {
			assert !r.ok, '${name.bytes()}: ${r.summary()}'
			assert r.err_msg.contains('malformed trailers: invalid header field name'), '${name.bytes()}: ${r.summary()}'
		}
	}
	for value in forbidden_values() {
		for r in fetch_both(response_with(), 'body', [H2HeaderField{'x-note', value}]) {
			assert !r.ok, '${value.bytes()}: ${r.summary()}'
			assert r.err_msg.contains('malformed trailers: forbidden NUL/CR/LF octet in value of "x-note"'), '${value.bytes()}: ${r.summary()}'
		}
	}
}

fn test_client_fails_for_a_response_with_more_fields_than_a_header_holds() {
	status := [H2HeaderField{':status', '200'}]
	// one field too many in the header section
	mut fields := status.clone()
	fields << numbered_fields('x-f', max_headers + 1)
	for r in fetch_both(fields, 'body', []) {
		assert !r.ok, r.summary()
		assert r.too_many, r.summary()
	}
	// the trailer section is delivered in the same Header
	fields = status.clone()
	fields << numbered_fields('x-f', max_headers)
	for r in fetch_both(fields, 'body', [H2HeaderField{'x-checksum', 'abc'}]) {
		assert !r.ok, r.summary()
		assert r.too_many, r.summary()
	}
}

fn test_client_delivers_unusual_legal_fields_unchanged() {
	legal := legal_fields()
	for r in fetch_both(response_with(...legal), 'body', []) {
		assert r.ok, r.summary()
		assert r.resp.status_code == 200
		assert r.resp.body == 'body'
		assert_in_header(r.resp.header, legal, r.client)
	}
	for r in fetch_both(response_with(), 'body', legal) {
		assert r.ok, r.summary()
		assert r.resp.body == 'body'
		assert_in_header(r.resp.header, legal, '${r.client} trailers')
	}
}

fn test_client_delivers_a_response_that_fills_the_header() {
	mut fields := [H2HeaderField{':status', '200'}]
	fields << numbered_fields('x-f', max_headers - 1)
	trailers := [H2HeaderField{'x-checksum', 'abc'}]
	for r in fetch_both(fields, 'body', trailers) {
		assert r.ok, r.summary()
		assert r.resp.header.keys().len == max_headers, r.summary()
		assert_in_header(r.resp.header, fields[1..], r.client)
		assert_in_header(r.resp.header, trailers, r.client)
	}
	// without a body and trailers
	fields << H2HeaderField{'x-last', 'z'}
	for r in fetch_both(fields, '', []) {
		assert r.ok, r.summary()
		assert r.resp.header.keys().len == max_headers, r.summary()
		assert_in_header(r.resp.header, fields[1..], r.client)
	}
}

// --- server -------------------------------------------------------------------

// HandledRequests is a Handler that records the requests it is given.
@[heap]
struct HandledRequests {
mut:
	mu   &sync.Mutex = sync.new_mutex()
	reqs []Request
}

fn (mut h HandledRequests) handle(req Request) Response {
	h.mu.lock()
	h.reqs << req
	h.mu.unlock()
	return Response{
		status_code: 200
		body:        'handled ${req.url}'
	}
}

fn (mut h HandledRequests) all() []Request {
	h.mu.lock()
	defer {
		h.mu.unlock()
	}
	return h.reqs.clone()
}

// Answer is what the server did with one request stream.
struct Answer {
	rst_code i64 = -1 // the error code of its RST_STREAM, -1 if there was a response
	status   int // the :status of its response
	body     string
}

// str describes the answer for an assert message.
fn (a Answer) str() string {
	if a.rst_code >= 0 {
		return 'RST_STREAM(${h2_error_code_name(u32(a.rst_code))})'
	}
	return 'a ${a.status} response'
}

// ServerSession is a client that writes raw frames to a `serve_h2_conn`.
struct ServerSession {
mut:
	end     &FieldPipeEnd
	handled &HandledRequests
	frames  FrameSource
	enc     H2HpackEncoder
	dec     H2HpackDecoder
}

// new_server_session starts the server on one end of a pipe, and sends the
// connection preface from the other end.
fn new_server_session() !&ServerSession {
	mut client_end, mut server_end := new_field_pipe()
	mut handled := &HandledRequests{}
	mut handler := Handler(handled)
	spawn fn [mut server_end, mut handler] () {
		mut transport := H2Transport(server_end)
		serve_h2_conn(mut transport, mut handler, '127.0.0.1:1234') or {}
	}()
	mut preface := h2_client_preface.bytes()
	preface << H2Frame(H2SettingsFrame{}).encode()
	client_end.write(preface)!
	return &ServerSession{
		end:     client_end
		handled: handled
		frames:  FrameSource{
			end: client_end
		}
	}
}

// request sends one request on stream `id`, and returns what the server
// answered on that stream.
fn (mut s ServerSession) request(id u32, fields []H2HeaderField, body string, trailers []H2HeaderField) !Answer {
	s.end.write(message_frames(mut s.enc, id, fields, body, trailers))!
	mut status := 0
	mut data := []u8{}
	for {
		frame := s.frames.next()!
		match frame {
			H2RstStreamFrame {
				if frame.stream_id == id {
					return Answer{
						rst_code: i64(frame.error_code)
					}
				}
			}
			H2HeadersFrame {
				// The response blocks of this server fit in one frame.
				for f in s.dec.decode(frame.fragment)! {
					if f.name == ':status' && frame.stream_id == id {
						status = f.value.int()
					}
				}
				if frame.stream_id == id && frame.end_stream {
					break
				}
			}
			H2DataFrame {
				if frame.stream_id == id {
					data << frame.data
					if frame.end_stream {
						break
					}
				}
			}
			H2GoawayFrame {
				return error('the server closed the connection: GOAWAY(${h2_error_code_name(frame.error_code)})')
			}
			else {}
		}
	}
	return Answer{
		status: status
		body:   data.bytestr()
	}
}

// expect_only_the_next_request checks that the connection still serves a
// request, on stream `id`, and that it is the only one the handler was given.
fn (mut s ServerSession) expect_only_the_next_request(id u32, label string) ! {
	answer := s.request(id, request_with('/next'), '', [])!
	assert answer.status == 200, '${label}: the next request got ${answer}'
	assert answer.body == 'handled /next', label
	handled := s.handled.all()
	assert handled.map(it.url) == ['/next'], '${label}: the handler was given ${handled.map(it.url)}'
}

fn (mut s ServerSession) close() {
	s.end.close()
}

// request_with returns the header block of a request for `path` with `fields`.
fn request_with(path string, fields ...H2HeaderField) []H2HeaderField {
	mut block := [
		H2HeaderField{':method', 'POST'},
		H2HeaderField{':scheme', 'https'},
		H2HeaderField{':authority', 'h.example'},
		H2HeaderField{':path', path},
	]
	block << fields
	return block
}

// assert_refused checks that the server reset the stream of a malformed
// request, the way it does for the other malformed requests.
fn assert_refused(answer Answer, label string) {
	assert answer.rst_code == i64(u32(H2ErrorCode.protocol_error)), '${label}: expected RST_STREAM(PROTOCOL_ERROR), got ${answer}'
}

fn test_server_refuses_a_request_field_with_an_invalid_name() {
	for name in undeliverable_names() {
		label := 'field name ${name.bytes()}'
		mut s := new_server_session()!
		answer := s.request(1, request_with('/bad', H2HeaderField{name, 'v'}), 'body', [])!
		assert_refused(answer, label)
		s.expect_only_the_next_request(3, label)!
		s.close()
	}
}

fn test_server_refuses_a_request_field_value_with_cr_lf_or_nul() {
	for value in forbidden_values() {
		label := 'field value ${value.bytes()}'
		mut s := new_server_session()!
		answer := s.request(1, request_with('/bad', H2HeaderField{'x-note', value}), 'body', [])!
		assert_refused(answer, label)
		s.expect_only_the_next_request(3, label)!
		s.close()
	}
}

fn test_server_refuses_an_invalid_field_in_a_trailer_section() {
	names := undeliverable_names()
	values := forbidden_values()
	mut bad := []H2HeaderField{cap: names.len + values.len}
	for name in names {
		bad << H2HeaderField{name, 'v'}
	}
	for value in values {
		bad << H2HeaderField{'x-note', value}
	}
	for f in bad {
		label := 'trailer field ${f.name.bytes()}: ${f.value.bytes()}'
		mut s := new_server_session()!
		answer := s.request(1, request_with('/bad'), 'body', [f])!
		assert_refused(answer, label)
		s.expect_only_the_next_request(3, label)!
		s.close()
	}
}

fn test_server_answers_431_to_a_request_with_more_fields_than_a_header_holds() {
	for with_body in [false, true] {
		label := 'with_body: ${with_body}'
		body := if with_body { 'body' } else { '' }
		mut s := new_server_session()!
		answer := s.request(1, request_with('/many', ...numbered_fields('x-f', max_headers + 1)),
			body, [])!
		assert answer.status == 431, '${label}: got ${answer}'
		s.expect_only_the_next_request(3, label)!
		s.close()
	}
	// `:authority` is delivered as the Host field, which needs a place in the Header too.
	mut s := new_server_session()!
	mut answer := s.request(1, request_with('/many', ...numbered_fields('x-f', max_headers)),
		'', [])!
	assert answer.status == 431, 'no place for Host: got ${answer}'
	// A request that sends its own `host` field as one of the `max_headers` fields fits.
	mut fields := numbered_fields('x-f', max_headers - 1)
	fields << H2HeaderField{'host', 'h.example'}
	answer = s.request(3, request_with('/fits', ...fields), '', [])!
	assert answer.status == 200, 'got ${answer}'
	assert s.handled.all().map(it.url) == ['/fits']
	s.close()
}

fn test_server_delivers_unusual_legal_fields_unchanged() {
	legal := legal_fields()
	mut s := new_server_session()!
	answer := s.request(1, request_with('/legal', ...legal), 'body', legal)!
	assert answer.status == 200, 'got ${answer}'
	assert answer.body == 'handled /legal'
	handled := s.handled.all()
	assert handled.len == 1
	assert handled[0].data == 'body'
	assert_in_header(handled[0].header, legal, 'request')
	s.close()
}

fn test_server_delivers_a_request_that_fills_the_header() {
	fields := numbered_fields('x-f', max_headers - 1)
	mut s := new_server_session()!
	answer := s.request(1, request_with('/full', ...fields), 'body', [])!
	assert answer.status == 200, 'got ${answer}'
	handled := s.handled.all()
	assert handled.len == 1
	assert handled[0].header.keys().len == max_headers
	assert handled[0].header.custom_values('host') == ['h.example']
	assert_in_header(handled[0].header, fields, 'request')
	assert handled[0].remote_addr == '127.0.0.1:1234'
	s.close()
}
