module dns

import net.http
import time

// DohTestHandler serves a local DoH endpoint: it checks the POST content type
// and Accept header, then answers with the query itself, with the QR bit set,
// so the response has the same transaction id and question. `/fail` answers
// 500 and `/empty` answers 200 with no body.
struct DohTestHandler {}

fn (mut h DohTestHandler) handle(req http.Request) http.Response {
	mut res := http.Response{}
	res.set_version(req.version)
	if req.method != .post {
		res.set_status(.method_not_allowed)
		return res
	}
	if req.header.get(.content_type) or { '' } != 'application/dns-message' {
		res.set_status(.unsupported_media_type)
		return res
	}
	if req.header.get(.accept) or { '' } != 'application/dns-message' {
		res.set_status(.not_acceptable)
		return res
	}
	if req.url.starts_with('/fail') {
		res.set_status(.internal_server_error)
		return res
	}
	if req.url.starts_with('/empty') {
		res.set_status(.ok)
		return res
	}
	mut body := req.data.bytes()
	if body.len < header_size {
		res.set_status(.bad_request)
		return res
	}
	body[2] |= 0x80 // QR: this is a response
	res.header = http.new_header(key: .content_type, value: 'application/dns-message')
	if req.url.starts_with('/wrong-type') {
		res.header = http.new_header(key: .content_type, value: 'text/html')
	} else if req.url.starts_with('/mixed-case') {
		res.header = http.new_header(key: .content_type, value: 'Application/DNS-Message')
	}
	if req.url.starts_with('/large') {
		body = []u8{len: max_doh_message_size + 1}
	} else if req.url.starts_with('/duplicate') {
		res.header.add(.content_type, 'text/plain')
	}
	res.body = body.bytestr()
	res.set_status(.ok)
	return res
}

fn start_doh_server() !(&http.Server, thread) {
	mut server := &http.Server{
		addr:                 '127.0.0.1:0'
		handler:              DohTestHandler{}
		show_startup_message: false
		accept_timeout:       100 * time.millisecond
	}
	t := spawn server.listen_and_serve()
	server.wait_till_running() or {
		server.stop()
		t.wait()
		return err
	}
	return server, t
}

fn doh_test_query() ![]u8 {
	return encode(Message{
		header:    Header{
			id:      0x1234
			rd:      true
			qdcount: 1
		}
		questions: [Question{
			name:  'example.com'
			typ:   .a
			class: .in_
		}]
	})!
}

fn test_https_transport_posts_the_query_and_returns_the_body() {
	mut server, t := start_doh_server()!
	defer {
		server.close()
		t.wait()
	}
	query := doh_test_query()!
	mut want := query.clone()
	want[2] |= 0x80
	mut transport := HttpsTransport{}
	got := transport.exchange_udp('http://${server.addr}/dns-query', query, 5 * time.second)!
	assert got == want
	// DoH has no TCP framing: exchange_tcp sends the same POST.
	got_tcp := transport.exchange_tcp('http://${server.addr}/dns-query', query, 5 * time.second)!
	assert got_tcp == want
	// A server that is not a URL falls back to the configured endpoint.
	mut fallback := HttpsTransport{
		url: 'http://${server.addr}/dns-query'
	}
	got_fallback := fallback.exchange_udp('127.0.0.1:53', query, 5 * time.second)!
	assert got_fallback == want
}

fn test_https_transport_rejects_non_200_and_empty_responses() {
	mut server, t := start_doh_server()!
	defer {
		server.close()
		t.wait()
	}
	query := doh_test_query()!
	mut transport := HttpsTransport{}
	if _ := transport.exchange_udp('http://${server.addr}/fail', query, 5 * time.second) {
		assert false, 'a non-200 DoH response must be an error'
	}
	if _ := transport.exchange_tcp('http://${server.addr}/empty', query, 5 * time.second) {
		assert false, 'an empty DoH response body must be an error'
	}
}

fn test_https_transport_checks_response_media_type() {
	mut server, t := start_doh_server()!
	defer {
		server.close()
		t.wait()
	}
	query := doh_test_query()!
	mut transport := HttpsTransport{}
	if _ := transport.exchange_udp('http://${server.addr}/wrong-type', query, 5 * time.second) {
		assert false, 'accepted text/html as a DNS message'
	}
	mut resolver := Resolver{
		transport: &HttpsTransport{}
		servers:   ['http://${server.addr}/mixed-case']
	}
	reply := resolver.query('example.com', .a)!
	assert reply.header.qr
}

fn test_doh_message_limits_and_duplicate_content_type() ! {
	mut server, t := start_doh_server()!
	defer {
		server.close()
		t.wait()
	}
	mut transport := HttpsTransport{}
	query := doh_test_query()!
	for path in ['large', 'duplicate'] {
		if _ := transport.exchange_udp('http://${server.addr}/${path}', query, 5 * time.second) {
			assert false, 'accepted ${path} response'
		}
	}
	if _ := transport.exchange_udp('http://${server.addr}/dns-query', []u8{len: 65536}, 5 * time.second) {
		assert false, 'accepted oversized query'
	} else {
		assert err.msg().contains('query too large')
	}
}
