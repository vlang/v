module http

import net
import time

fn test_connect_request_keeps_the_brackets_of_an_ipv6_host() {
	proxy := new_http_proxy('http://127.0.0.1:3128')!
	for host in ['2001:db8::1:443', '[2001:db8::1]:443'] {
		assert proxy.build_proxy_headers(host).starts_with('CONNECT [2001:db8::1]:443 HTTP/1.1\r\nHost: [2001:db8::1]\r\n')
	}
}

fn test_connect_request_adds_brackets_only_when_needed() {
	proxy := new_http_proxy('http://127.0.0.1:3128')!
	for target, address in {
		'example.com':     'example.com'
		'example.com:443': 'example.com'
		'1.2.3.4':         '1.2.3.4'
		'[::1]':           '[::1]'
	} {
		headers := proxy.build_proxy_headers(target)
		assert headers.starts_with('CONNECT ${target} HTTP/1.1\r\nHost: ${address}\r\n'), headers
	}
}

fn listen_for_connect() !(&net.TcpListener, &HttpProxy) {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	listener.set_accept_timeout(3 * time.second)
	port := listener.addr()!.port()!
	return listener, new_http_proxy('http://127.0.0.1:${port}')!
}

// answer_connect_once answers one CONNECT with `status` and reports whether the client then closes
// the connection without sending anything more.
fn answer_connect_once(mut listener net.TcpListener, status string) bool {
	mut client := listener.accept() or { return false }
	defer {
		client.close() or {}
	}
	client.set_read_timeout(3 * time.second)
	read_proxy_connect_response(mut client) or { return false }
	client.write_string('HTTP/1.1 ${status}\r\n\r\n') or { return false }
	mut buf := []u8{len: 1}
	n := client.read(mut buf) or { return err.code() != net.err_timed_out_code }
	return n == 0
}

fn test_the_connection_is_closed_when_the_proxy_refuses_connect() {
	mut listener, proxy := listen_for_connect()!
	defer {
		listener.close() or {}
	}
	server := spawn answer_connect_once(mut listener, '407 Proxy Authentication Required')
	mut refused := false
	proxy.dial('example.com:80') or {
		refused = true
		assert err.msg().contains('407')
	}
	assert refused
	closed := server.wait()
	assert closed, 'the client left the connection open'
}

fn test_the_connection_is_closed_when_the_tls_setup_fails() {
	$if windows {
		// HTTPS through a proxy is not supported there, see HttpProxy.http_do.
		eprintln('skipping ${@FN} on windows')
	} $else {
		mut listener, proxy := listen_for_connect()!
		defer {
			listener.close() or {}
		}
		server := spawn answer_connect_once(mut listener, '200 Connection Established')
		mut failed := false
		fetch(
			url:         'https://example.com/'
			proxy:       proxy
			validate:    true
			verify:      'missing.pem'
			max_retries: 1
		) or { failed = true }
		assert failed
		closed := server.wait()
		assert closed, 'the client left the connection open'
	}
}
