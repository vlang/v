module http

import net
import time

fn test_connect_request_keeps_the_brackets_of_an_ipv6_host() {
	proxy := new_http_proxy('http://127.0.0.1:3128')!
	for host in ['2001:db8::1:443', '[2001:db8::1]:443'] {
		assert proxy.build_proxy_headers(host).starts_with('CONNECT [2001:db8::1]:443 HTTP/1.1\r\nHost: [2001:db8::1]\r\n')
	}
}

// refuse_connect_once answers one CONNECT with 407 and reports whether the client then closes.
fn refuse_connect_once(mut listener net.TcpListener) bool {
	mut client := listener.accept() or { return false }
	defer {
		client.close() or {}
	}
	client.set_read_timeout(3 * time.second)
	read_proxy_connect_response(mut client) or { return false }
	client.write_string('HTTP/1.1 407 Proxy Authentication Required\r\n\r\n') or { return false }
	mut buf := []u8{len: 1}
	n := client.read(mut buf) or { return err.code() != net.err_timed_out_code }
	return n == 0
}

fn test_the_connection_is_closed_when_the_proxy_refuses_connect() {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	listener.set_accept_timeout(3 * time.second)
	port := listener.addr()!.port()!
	server := spawn refuse_connect_once(mut listener)
	proxy := new_http_proxy('http://127.0.0.1:${port}')!
	mut refused := false
	proxy.dial('example.com:80') or {
		refused = true
		assert err.msg().contains('407')
	}
	assert refused
	closed := server.wait()
	assert closed, 'the client left the connection open'
}
