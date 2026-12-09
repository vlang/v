// vtest build: !sanitize-memory-clang
module http

import net
import net.mbedtls
import net.ssl
import time

const write_timeout_cert = $embed_file('../testdata/localhost_test_cert.pem').to_string()
const write_timeout_key = $embed_file('../testdata/localhost_test_key.pem').to_string()
const write_timeout_server_limit = 6 * time.second

fn test_https_reuse_can_clear_a_previous_write_timeout() ! {
	mut client := ssl.new_ssl_conn(write_timeout: time.second)!
	defer { client.shutdown() or {} }
	client.set_read_timeout(3 * time.second)
	mut pooled := H1PooledConn{ ssl: client }
	pooled.refresh_timeouts(&Request{ read_timeout: 0, write_timeout: 0 })
	assert client.write_timeout() == 0
	assert client.read_timeout() == 3 * time.second
}

fn accept_without_reading_upload(mut listener mbedtls.SSLListener, reuse bool, release chan bool) string {
	mut conn := listener.accept_with_timeouts(3 * time.second, 3 * time.second) or {
		return err.msg()
	}
	defer { conn.shutdown() or {} }
	if reuse {
		mut head := ''
		mut buf := []u8{len: 1024}
		for !head.contains('\r\n\r\n') {
			n := conn.read(mut buf) or { return err.msg() }
			head += buf[..n].bytestr()
		}
		conn.write_string('HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok') or {
			return err.msg()
		}
	}
	// Bound the baseline failure as well as the fixed path. The peer stays
	// connected but does not drain the upload until the test releases it.
	select {
		<-release {
		}
		write_timeout_server_limit {
		}
	}
	return ''
}

fn check_https_write_timeout(reuse bool, unpooled bool, probe_http2 bool) ! {
	mut port_listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := port_listener.addr()!.port()!
	port_listener.close()!
	mut listener := mbedtls.new_ssl_listener('127.0.0.1:${port}', mbedtls.SSLConnectConfig{
		cert:                   write_timeout_cert
		cert_key:               write_timeout_key
		validate:               false
		in_memory_verification: true
	})!
	release := chan bool{}
	server := spawn accept_without_reading_upload(mut listener, reuse, release)
	defer {
		release.close()
		server_error := server.wait()
		close_idle_connections()
		listener.shutdown() or {}
		assert server_error == '', server_error
	}
	url := 'https://127.0.0.1:${port}/upload'
	if reuse {
		first := fetch(
			url:           url
			validate:      false
			max_retries:   1
			read_timeout:  3 * time.second
			write_timeout: 5 * time.second
		)!
		assert first.body == 'ok'
	}
	mut req := new_request(.post, url, 'a'.repeat(16 * 1024 * 1024))
	req.validate = false
	req.max_retries = 1
	req.read_timeout = 3 * time.second
	req.write_timeout = 250 * time.millisecond
	req.disable_connection_reuse = unpooled
	req.enable_http2 = probe_http2
	watch := time.new_stopwatch()
	mut failure := ''
	req.do() or { failure = err.msg() }
	elapsed := watch.elapsed()
	assert failure != '', 'the stalled upload unexpectedly succeeded'
	assert elapsed < 2 * time.second, 'write_timeout was ignored: ${elapsed}, ${failure}'
	assert failure.contains('timed out') || failure.contains('timeout'), failure
}

fn test_https_fresh_request_honors_write_timeout() {
	check_https_write_timeout(false, false, false)!
}

fn test_https_unpooled_request_honors_write_timeout() {
	check_https_write_timeout(false, true, false)!
}

fn test_https_reused_connection_refreshes_write_timeout() {
	check_https_write_timeout(true, false, false)!
}

fn test_https_http2_probe_fallback_honors_write_timeout() {
	check_https_write_timeout(false, false, true)!
}
