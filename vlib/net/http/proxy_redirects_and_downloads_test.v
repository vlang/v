module http

import compress.gzip
import net
import net.urllib
import time
import os

fn test_join_url_path() {
	assert join_url_path('', '') == '/'
	assert join_url_path('', 'test') == '/test'
	assert join_url_path('', '/test') == '/test'
	assert join_url_path('/', '') == '/'
	assert join_url_path('/', 'test') == '/test'
	assert join_url_path('/', '/test') == '/test'
	assert join_url_path('/api', '') == '/api'
	assert join_url_path('/api', '/') == '/api/'
	assert join_url_path('/api/', '/') == '/api/'
	assert join_url_path('/api', 'users') == '/api/users'
	assert join_url_path('/api', '/users') == '/api/users'
	assert join_url_path('/api/', 'users') == '/api/users'
	assert join_url_path('/api/', '/users') == '/api/users'
}

fn test_clean_hop_by_hop_headers() {
	mut h := new_header()
	h.add(.connection, 'close, X-Custom-Hop')
	h.add(.keep_alive, 'timeout=5')
	h.add(.proxy_authenticate, 'Basic')
	h.add(.transfer_encoding, 'chunked')
	h.add(.upgrade, 'websocket')
	h.add(.content_type, 'application/json')
	h.add_custom('X-Custom-Hop', 'custom_value') or {}
	h.add_custom('Proxy-Connection', 'keep-alive') or {}
	h.add_custom('X-Keep-This', 'keep_value') or {}

	clean_hop_by_hop_headers(mut h)

	assert !h.contains(.connection)
	assert !h.contains(.keep_alive)
	assert !h.contains(.proxy_authenticate)
	assert !h.contains(.transfer_encoding)
	assert !h.contains(.upgrade)
	assert h.get_custom('X-Custom-Hop') == none
	assert h.get_custom('Proxy-Connection') == none
	assert (h.get(.content_type) or { '' }) == 'application/json'
	assert (h.get_custom('X-Keep-This') or { '' }) == 'keep_value'
}

fn test_reverse_proxy_forwarded_headers() ! {
	mut rp := new_single_host_reverse_proxy('http://127.0.0.1:1/backend%2Froot?base=1')!
	mut req := Request{
		url:         'https://frontend.example.com/test%2Fitem?query=1'
		remote_addr: '203.0.113.195:54321'
		host:        'frontend.example.com'
		version:     .v2_0
	}
	req.header.add(.connection, 'keep-alive')
	req.header.add(.connection, 'X-Custom-Hop')
	req.header.add_custom('X-Custom-Hop', 'remove me')!
	req.header.add(.x_forwarded_for, '198.51.100.1')
	req.header.add(.x_forwarded_for, '198.51.100.2')
	if _ := rp.proxy(mut req) {
		assert false, 'the reserved closed upstream should refuse the request'
	}
	assert req.url == 'http://127.0.0.1:1/backend%2Froot/test%2Fitem?base=1&query=1'
	assert req.host == '127.0.0.1:1'
	assert (req.header.get(.host) or { '' }) == '127.0.0.1:1'
	assert (req.header.get(.x_forwarded_host) or { '' }) == 'frontend.example.com'
	assert (req.header.get(.x_forwarded_proto) or { '' }) == 'https'
	assert (req.header.get(.x_forwarded_for) or { '' }) == '198.51.100.1, 198.51.100.2, 203.0.113.195'
	assert req.version == .v1_1
	assert req.validate
	assert !req.header.contains(.connection)
	assert req.header.get_custom('X-Custom-Hop') == none
}

fn test_reverse_proxy_preserves_host_and_uses_incoming_protocol() ! {
	mut rp := new_single_host_reverse_proxy('https://127.0.0.1:1/base')!
	rp.config.preserve_host = true
	mut req := Request{
		url:  '/test'
		host: 'frontend.example.com'
	}
	req.header.add(.host, req.host)
	req.header.add(.connection, 'Host')
	if _ := rp.proxy(mut req) {
		assert false
	}
	assert req.host == 'frontend.example.com'
	assert (req.header.get(.host) or { '' }) == 'frontend.example.com'
	assert (req.header.get(.x_forwarded_host) or { '' }) == 'frontend.example.com'
	assert (req.header.get(.x_forwarded_proto) or { '' }) == 'http'
}

fn test_reverse_proxy_error_handler_on_unreachable_upstream() {
	mut rp := new_single_host_reverse_proxy('http://127.0.0.1:1')! // Unreachable port
	req := Request{
		url: '/unreachable'
	}
	resp := rp.handle(req)
	assert resp.status_code == 502
	assert resp.status_msg == 'Bad Gateway'
	assert resp.body.contains('Bad Gateway')
}

struct UpstreamBackendHandler {}

fn (mut h UpstreamBackendHandler) handle(req Request) Response {
	if req.url.contains('/compressed') {
		body := gzip.compress('compressed response'.bytes()) or { panic(err) }
		return Response{
			status_code: 200
			header:      new_header(key: .content_encoding, value: 'gzip')
			body:        body.bytestr()
		}
	}
	if req.url.contains('/redirect') {
		return Response{
			status_code: 302
			header:      new_header(key: .location, value: '/unexpected')
		}
	}
	xff := req.header.get(.x_forwarded_for) or { 'none' }
	custom := req.header.get_custom('X-Injected-By-Director') or { 'none' }
	return Response{
		status_code: 200
		header:      new_header(
			key:   .content_type
			value: 'application/json'
		)
		body:        '{"path":"${req.url}","xff":"${xff}","custom":"${custom}","data":"${req.data}"}'
	}
}

fn test_reverse_proxy_end_to_end() {
	// Start an upstream backend server on an ephemeral port
	mut upstream := &Server{
		listener:             net.listen_tcp(.ip, '127.0.0.1:0')!
		handler:              UpstreamBackendHandler{}
		show_startup_message: false
		worker_num:           1
		accept_timeout:       50 * time.millisecond
	}
	upstream_addr := upstream.listener.addr()!.str()
	spawn upstream.listen_and_serve()
	defer { upstream.close() }
	assert upstream_addr != ''

	// Configure ReverseProxy pointing to the upstream server
	mut rp := new_single_host_reverse_proxy('http://${upstream_addr}/backend')!
	rp.config.director = fn (mut r Request) {
		r.add_custom_header('X-Injected-By-Director', 'director_val') or {}
		r.data = 'changed body'
	}
	rp.config.modify_response = fn (mut resp Response) ! {
		resp.header.add_custom('X-Added-By-Proxy', 'modified')!
		resp.body += ' changed'
	}

	mut client_req := Request{
		url:         '/hello?param=world'
		remote_addr: '192.0.2.1:12345'
		method:      .post
		data:        'original'
	}
	client_req.header.add(.content_length, '8')

	resp := rp.handle(client_req)
	assert resp.status_code == 200
	assert (resp.header.get_custom('X-Added-By-Proxy') or { '' }) == 'modified'
	assert resp.body.contains('"xff":"192.0.2.1"')
	assert resp.body.contains('"custom":"director_val"')
	assert resp.body.contains('"data":"changed body"')
	assert resp.body.contains('/backend/hello?param=world')
	assert resp.body.ends_with(' changed')
	assert !resp.header.contains(.content_length)
	redirect := rp.handle(Request{ url: '/redirect', version: .v1_0 })
	assert redirect.status_code == 302
	assert redirect.http_version == '1.0'
	assert (redirect.header.get(.location) or { '' }) == '/unexpected'
	rp.config.modify_response = unsafe { nil }
	compressed := rp.handle(Request{ url: '/compressed' })
	assert compressed.status_code == 200
	assert (compressed.header.get(.content_encoding) or { '' }) == 'gzip'
	assert (compressed.header.get(.content_length) or { '' }).int() == compressed.body.len
	assert gzip.decompress(compressed.body.bytes())!.bytestr() == 'compressed response'
	assert parse_response(compressed.bytestr())!.body == 'compressed response'
}

// run_chunked_upstream serves one fixed chunked-encoded response per accepted
// connection (with a mismatching Content-Length), then closes it.
fn run_chunked_upstream(mut listener net.TcpListener) {
	for {
		mut conn := listener.accept_only() or { break }
		conn.set_sock() or { break }
		conn.set_read_timeout(2 * time.second)
		mut buf := [8192]u8{}
		_ = conn.read(mut buf) or { 0 }
		conn.write('HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nContent-Length: 999\r\nConnection: close\r\n\r\nA\r\n0123456789\r\n0\r\n\r\n'.bytes()) or { 0 }
		conn.close() or {}
	}
}

// test_reverse_proxy_drops_content_length_of_chunked_upstream runs a hostile
// upstream that answers chunked-encoded while attaching a Content-Length that
// describes the encoded body; the proxy must not re-frame the decoded body
// with it downstream.
fn test_reverse_proxy_drops_content_length_of_chunked_upstream() {
	mut upstream := net.listen_tcp(.ip, '127.0.0.1:0')!
	upstream_addr := upstream.addr()!.str()
	spawn run_chunked_upstream(mut upstream)
	defer { upstream.close() or {} }

	rp := new_single_host_reverse_proxy('http://${upstream_addr}/')!
	resp := rp.handle(Request{ url: '/chunked' })
	assert resp.status_code == 200
	assert resp.body == '0123456789'
	// The stale Content-Length of the encoded body must not survive: the proxy
	// decodes chunked upstream bodies, so downstream framing has to be derived
	// from the decoded body instead (handle_conn re-adds the right one).
	assert !resp.header.contains(.content_length)
}

fn test_reverse_proxy_invalid_config() {
	if _ := new_single_host_reverse_proxy('ftp://example.com') {
		assert false
	} else {
		assert err.msg().contains('scheme must be http or https')
	}

	if _ := new_single_host_reverse_proxy('http://') {
		assert false
	} else {
		assert err.msg().contains('target host cannot be empty')
	}
}

fn test_reverse_proxy_custom_error_handler() {
	mut rp := new_single_host_reverse_proxy('http://127.0.0.1:1')!
	rp.config.error_handler = fn (mut req Request, err IError) Response {
		return Response{
			status_code: 504
			status_msg:  'Gateway Timeout'
			body:        'custom error'
		}
	}
	resp := rp.handle(Request{ url: '/test' })
	assert resp.status_code == 504
	assert resp.status_msg == 'Gateway Timeout'
	assert resp.body == 'custom error'
}

struct RedirectTestReply {
	status   int = 200
	location string
	body     string = 'ok'
}

fn test_redirect_origin_uses_scheme_host_and_effective_port() ! {
	assert same_origin(urllib.parse('HTTP://Example.COM/start')!, urllib.parse('http://example.com:80/next')!)
	assert same_origin(urllib.parse('http://example.com/start')!, urllib.parse('http://example.com:080/next')!)
	assert same_origin(urllib.parse('https://Example.COM/start')!, urllib.parse('https://example.com:443/next')!)
	assert !same_origin(urllib.parse('http://example.com/start')!, urllib.parse('https://example.com/next')!)
	assert !same_origin(urllib.parse('http://example.com/start')!, urllib.parse('http://example.com:81/next')!)
	assert !same_origin(urllib.parse('http://localhost/start')!, urllib.parse('http://127.0.0.1/next')!)
	assert same_origin(urllib.parse('http://[fe80::1%25en0]/start')!, urllib.parse('http://[fe80::1%25en0]/next')!)
	assert same_origin(urllib.parse('http://[fe80::A%25en0]/start')!, urllib.parse('http://[fe80::a%25en0]/next')!)
	assert !same_origin(urllib.parse('http://[fe80::1%25en0]/start')!, urllib.parse('http://[fe80::1%25EN0]/next')!)
}

fn test_cross_origin_redirect_removes_all_authorization_fields() ! {
	for status in [Status.moved_permanently, .found, .see_other, .temporary_redirect,
		.permanent_redirect] {
		check_cross_origin_redirect_removes_authorization(status)!
	}
}

fn check_cross_origin_redirect_removes_authorization(status Status) ! {
	mut first_listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	mut target_listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	first_port := first_listener.addr()!.port()!
	target_port := target_listener.addr()!.port()!
	first_requests := chan string{cap: 1}
	target_requests := chan string{cap: 1}
	first_thread := spawn serve_redirect_test_responses(mut first_listener, [RedirectTestReply{
		status:   int(status)
		location: 'http://127.0.0.1:${target_port}/capture'
		body:     ''
	}], first_requests)
	target_thread := spawn serve_redirect_test_responses(mut target_listener, [RedirectTestReply{}],
		target_requests)
	mut header := new_header(key: .authorization, value: 'Bearer canonical')
	header.add_custom('authorization', 'Bearer lowercase')!
	header.add_custom('AUTHORIZATION', 'Bearer uppercase')!
	response := Request{
		method: .post
		url:    'http://127.0.0.1:${first_port}/start'
		data:   'payload'
		header: header
	}.do()!
	first_request := <-first_requests
	target_request := <-target_requests
	first_thread.wait()
	target_thread.wait()
	assert response.status() == .ok
	assert authorization_values(first_request) == ['Bearer canonical, Bearer lowercase, Bearer uppercase']
	assert authorization_values(target_request).len == 0
	expected_method := if status in [Status.moved_permanently, .found, .see_other] {
		'GET'
	} else {
		'POST'
	}
	assert target_request.starts_with('${expected_method} /capture HTTP/1.1\r\n')
	first_listener.close() or {}
	target_listener.close() or {}
}

fn test_same_origin_redirect_preserves_authorization() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := listener.addr()!.port()!
	requests := chan string{cap: 2}
	server_thread := spawn serve_redirect_test_responses(mut listener, [
		RedirectTestReply{
			status:   int(Status.found)
			location: '/next'
			body:     ''
		},
		RedirectTestReply{},
	], requests)
	mut header := new_header(key: .authorization, value: 'Bearer same-origin')
	response := Request{
		url:    'http://127.0.0.1:${port}/start'
		header: header
	}.do()!
	first_request := <-requests
	second_request := <-requests
	server_thread.wait()
	assert response.status() == .ok
	assert authorization_values(first_request) == ['Bearer same-origin']
	assert authorization_values(second_request) == ['Bearer same-origin']
	listener.close() or {}
}

fn test_cross_origin_redirect_chain_does_not_restore_authorization() ! {
	mut first_listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	mut second_listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	first_port := first_listener.addr()!.port()!
	second_port := second_listener.addr()!.port()!
	first_requests := chan string{cap: 2}
	second_requests := chan string{cap: 1}
	first_thread := spawn serve_redirect_test_responses(mut first_listener, [
		RedirectTestReply{
			status:   int(Status.found)
			location: 'http://127.0.0.1:${second_port}/middle'
			body:     ''
		},
		RedirectTestReply{},
	], first_requests)
	second_thread := spawn serve_redirect_test_responses(mut second_listener, [
		RedirectTestReply{
			status:   int(Status.found)
			location: 'http://127.0.0.1:${first_port}/final'
			body:     ''
		},
	], second_requests)
	response := Request{
		url:    'http://127.0.0.1:${first_port}/start'
		header: new_header(key: .authorization, value: 'Bearer chain')
	}.do()!
	first_request := <-first_requests
	second_request := <-second_requests
	final_request := <-first_requests
	first_thread.wait()
	second_thread.wait()
	assert response.status() == .ok
	assert authorization_values(first_request) == ['Bearer chain']
	assert authorization_values(second_request).len == 0
	assert authorization_values(final_request).len == 0
	first_listener.close() or {}
	second_listener.close() or {}
}

fn serve_redirect_test_responses(mut listener net.TcpListener, replies []RedirectTestReply, requests chan string) {
	listener.set_accept_timeout(5 * time.second)
	for reply in replies {
		mut conn := listener.accept() or { return }
		conn.set_read_timeout(5 * time.second)
		request := read_redirect_test_request(mut conn)
		location_header := if reply.location == '' { '' } else { 'Location: ${reply.location}\r\n' }
		response := 'HTTP/1.1 ${reply.status} Test\r\nContent-Length: ${reply.body.len}\r\nConnection: close\r\n${location_header}\r\n${reply.body}'
		conn.write(response.bytes()) or { return }
		requests <- request
		conn.close() or {}
	}
	listener.close() or {}
}

fn read_redirect_test_request(mut conn net.TcpConn) string {
	mut request := ''
	mut buffer := []u8{len: 2048}
	for !request.contains('\r\n\r\n') {
		n := conn.read(mut buffer) or { return request }
		if n <= 0 {
			return request
		}
		request += buffer[..n].bytestr()
	}
	return request
}

fn authorization_values(request string) []string {
	mut values := []string{}
	for line in request.split('\r\n') {
		if line.to_lower().starts_with('authorization:') {
			values << line.all_after(':').trim_space()
		}
	}
	return values
}

// download_file_with_progress writes each body byte once. On Windows it used to
// pass response.body to the downloader again after the streamed chunks: a small
// file came out twice, and a large one with its first 64 KiB (the default
// stop_copying_limit) appended.

fn serve_download_once(mut listener net.TcpListener, response string) {
	mut conn := listener.accept() or { return }
	defer {
		conn.close() or {}
	}
	mut buf := []u8{len: 4096}
	for {
		n := conn.read(mut buf) or { return }
		if n <= 0 {
			return
		}
		if buf[..n].bytestr().contains('\r\n\r\n') {
			break
		}
	}
	conn.write(response.bytes()) or {}
}

fn check_download(name string, body string, response string) ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := listener.addr()!.port()!
	spawn fn [mut listener, response] () {
		serve_download_once(mut listener, response)
	}()
	path := os.join_path(os.vtmp_dir(), 'download_file_with_progress_${os.getpid()}_${name}')
	defer {
		os.rm(path) or {}
	}
	download_file_with_progress('http://127.0.0.1:${port}/${name}', path,
		downloader: &SilentStreamingDownloader{}
	)!
	saved := os.read_file(path)!
	assert saved.len == body.len, name
	assert saved == body, name
}

fn test_download_file_with_progress_writes_each_byte_once() {
	small := 'a small file\n'
	check_download('small', small, 'HTTP/1.1 200 OK\r\nContent-Length: ${small.len}\r\nConnection: close\r\n\r\n${small}')!
	// Longer than the default stop_copying_limit (65536), so response.body is cut short.
	large := 'abcdefghijklmnopqrstuvwxyz'.repeat(4000)
	check_download('large', large, 'HTTP/1.1 200 OK\r\nContent-Length: ${large.len}\r\nConnection: close\r\n\r\n${large}')!
	chunked := 'Wikipedia!'
	check_download('chunked', chunked, 'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n4\r\nWiki\r\n6\r\npedia!\r\n0\r\n\r\n')!
}
