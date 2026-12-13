// vtest vflags: -gc none -d track_heap -nocache
// On Windows the SChannel paths convert the host name to a UTF-16 buffer for
// `vschannel_h2_connect` or `vschannel_alpn_probe`. Without a collector a buffer that is not freed
// stays allocated, so each test counts the live blocks of the size that buffer has,
// `(len + 1) * 2` bytes, around many calls, against a loopback mbedTLS server.
module http

import net
import net.mbedtls
import time

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int

const vsa_calls = 100
// Connecting to a port nothing listens on took about two seconds on Windows 11, so the error
// exit is counted over fewer calls.
const vsa_failed_calls = 3
const vsa_host = '127.0.0.1'
const vsa_cert_path = @VEXEROOT +
	'/vlib/net/websocket/tests/autobahn/fuzzing_server_wss/config/server.crt'
const vsa_key_path = @VEXEROOT +
	'/vlib/net/websocket/tests/autobahn/fuzzing_server_wss/config/server.key'

// vsa_serve_conn answers one request, if the client sends one, then closes the connection.
fn vsa_serve_conn(mut conn mbedtls.SSLConn) {
	defer {
		conn.shutdown() or {}
	}
	conn.set_read_timeout(10 * time.second)
	mut buf := []u8{len: 4096}
	mut sofar := []u8{}
	for !sofar.bytestr().contains('\r\n\r\n') {
		n := conn.read(mut buf) or { return }
		if n <= 0 {
			return
		}
		sofar << buf[..n]
	}
	conn.write_string('HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok') or {}
}

fn vsa_serve(mut listener mbedtls.SSLListener) {
	for {
		mut conn := listener.accept() or { return }
		spawn vsa_serve_conn(mut conn)
	}
}

// vsa_free_port gives a loopback port that nothing listens on.
fn vsa_free_port() !int {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := l.addr()!.port()!
	l.close()!
	return port
}

// vsa_with_server runs `body` with the port of a loopback TLS server and the port of nothing.
fn vsa_with_server(body fn (port int, closed_port int) !) ! {
	port := vsa_free_port()!
	mut listener := mbedtls.new_ssl_listener('${vsa_host}:${port}', mbedtls.SSLConnectConfig{
		cert:     vsa_cert_path
		cert_key: vsa_key_path
		validate: false
	})!
	defer {
		listener.shutdown() or {}
	}
	spawn vsa_serve(mut listener)
	body(port, vsa_free_port()!)!
}

// vsa_size is the size of the UTF-16 buffer that `to_wide` allocates for the host name.
fn vsa_size() u64 {
	return u64((vsa_host.len + 1) * 2)
}

fn vsa_check_probe() {
	// The count sees a buffer: one `to_wide` of a name that long is one live block until freed.
	C.rename_heap_watch(vsa_size())
	probe := vsa_host.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
}

fn vsa_request() &Request {
	return &Request{
		validate:     false
		enable_http2: false
	}
}

fn test_vschannel_h1_do_frees_the_buffer_of_the_host_name() ! {
	vsa_check_probe()
	vsa_with_server(fn (port int, closed_port int) ! {
		req := vsa_request()
		C.rename_heap_watch(vsa_size())
		for _ in 0 .. vsa_calls {
			resp := vschannel_h1_do(req, port, .get, vsa_host, '/', '', new_header())!
			assert resp.body == 'ok'
		}
		answered := C.rename_heap_live_count()
		C.rename_heap_watch(vsa_size())
		for _ in 0 .. vsa_failed_calls {
			vschannel_h1_do(req, closed_port, .get, vsa_host, '/', '', new_header()) or { continue }
			assert false, 'a request to a closed port succeeded'
		}
		refused := C.rename_heap_live_count()
		assert [answered, refused] == [0, 0], 'live buffers after: a request, a refused connection'
	})!
}

fn test_vschannel_h2_do_frees_the_buffer_of_the_host_name() ! {
	vsa_check_probe()
	vsa_with_server(fn (port int, closed_port int) ! {
		req := vsa_request()
		// The server selects no ALPN protocol, so the request goes on over HTTP/1.1.
		C.rename_heap_watch(vsa_size())
		for _ in 0 .. vsa_calls {
			resp := vschannel_h2_do(req, port, .get, vsa_host, '/', '', new_header())!
			assert resp.body == 'ok'
		}
		answered := C.rename_heap_live_count()
		C.rename_heap_watch(vsa_size())
		for _ in 0 .. vsa_failed_calls {
			vschannel_h2_do(req, closed_port, .get, vsa_host, '/', '', new_header()) or { continue }
			assert false, 'a request to a closed port succeeded'
		}
		refused := C.rename_heap_live_count()
		assert [answered, refused] == [0, 0], 'live buffers after: a request, a refused connection'
	})!
}

fn test_new_vschannel_pooled_transport_frees_the_buffer_of_the_host_name() ! {
	vsa_check_probe()
	vsa_with_server(fn (port int, closed_port int) ! {
		C.rename_heap_watch(vsa_size())
		for _ in 0 .. vsa_calls {
			mut t := new_vschannel_pooled_transport(vsa_host, port, false, []string{},
				5 * time.second, 5 * time.second)!
			t.close()
		}
		connected := C.rename_heap_live_count()
		C.rename_heap_watch(vsa_size())
		for _ in 0 .. vsa_failed_calls {
			new_vschannel_pooled_transport(vsa_host, closed_port, false, []string{}, 5 * time.second,
				5 * time.second) or { continue }
			assert false, 'a connection to a closed port succeeded'
		}
		refused := C.rename_heap_live_count()
		assert [connected, refused] == [0, 0], 'live buffers after: a connection, a refused connection'
	})!
}

fn test_schannel_alpn_probe_frees_the_buffer_of_the_host_name() ! {
	vsa_check_probe()
	vsa_with_server(fn (port int, closed_port int) ! {
		// The server selects no protocol, and a failed probe also returns '': both exits come after
		// the conversion.
		C.rename_heap_watch(vsa_size())
		for _ in 0 .. vsa_calls {
			assert schannel_alpn_probe(vsa_host, port, ['h2', 'http/1.1'], false) == ''
		}
		probed := C.rename_heap_live_count()
		C.rename_heap_watch(vsa_size())
		for _ in 0 .. vsa_failed_calls {
			assert schannel_alpn_probe(vsa_host, closed_port, ['h2'], false) == ''
		}
		refused := C.rename_heap_live_count()
		assert [probed, refused] == [0, 0], 'live buffers after: a probe, a refused connection'
	})!
}
