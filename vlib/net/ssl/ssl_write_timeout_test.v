// vtest build: !sanitize-memory-clang
module main

import net
import net.ssl
import net.mbedtls
import time

const write_test_cert = $embed_file('../testdata/localhost_test_cert.pem').to_string()
const write_test_key = $embed_file('../testdata/localhost_test_key.pem').to_string()
const write_test_timeout = 250 * time.millisecond

fn test_ssl_read_and_write_timeouts_are_independent() ! {
	assert ssl.SSLConnectConfig{}.write_timeout == 30 * time.second
	mut conn := ssl.new_ssl_conn(write_timeout: write_test_timeout)!
	defer { conn.shutdown() or {} }
	assert conn.write_timeout() == write_test_timeout
	conn.set_read_timeout(3 * time.second)
	assert conn.write_timeout() == write_test_timeout
	for timeout in [time.Duration(0), net.infinite_timeout, time.second] {
		conn.set_write_timeout(timeout)
		assert conn.write_timeout() == timeout
		assert conn.read_timeout() == 3 * time.second
	}
}

fn write_test_listener() !(&mbedtls.SSLListener, int) {
	mut reserve := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := reserve.addr()!.port()!
	reserve.close()!
	listener := mbedtls.new_ssl_listener('127.0.0.1:${port}', mbedtls.SSLConnectConfig{
		cert:                   write_test_cert
		cert_key:               write_test_key
		validate:               false
		in_memory_verification: true
		write_timeout:          write_test_timeout
	})!
	return listener, port
}

fn write_test_serve(mut listener mbedtls.SSLListener, reply bool, release chan bool) string {
	mut conn := listener.accept_with_timeouts(3 * time.second, 3 * time.second) or {
		return err.msg()
	}
	defer { conn.shutdown() or {} }
	if conn.write_timeout() != write_test_timeout {
		return 'accepted connection lost its configured write timeout'
	}
	if reply {
		mut buf := []u8{len: 2}
		n := conn.read(mut buf) or { return err.msg() }
		if buf[..n].bytestr() != 'hi' {
			return 'unexpected client message'
		}
		conn.write_string('ok') or { return err.msg() }
		return ''
	}
	// Keep the socket open without draining the upload; always bound a failure.
	select {
		<-release {
		}
		6 * time.second {
		}
	}
	return ''
}

fn test_ssl_connect_inherits_tcp_timeouts() ! {
	mut listener, port := write_test_listener()!
	release := chan bool{}
	server := spawn write_test_serve(mut listener, true, release)
	defer {
		release.close()
		server_error := server.wait()
		listener.shutdown() or {}
		assert server_error == '', server_error
	}
	mut tcp := net.dial_tcp('127.0.0.1:${port}')!
	defer { tcp.close() or {} }
	tcp.set_read_timeout(3 * time.second)
	tcp.set_write_timeout(write_test_timeout)
	mut client := ssl.new_ssl_conn(validate: false)!
	client.connect(mut tcp, 'localhost')!
	defer { client.shutdown() or {} }
	assert client.read_timeout() == 3 * time.second
	assert client.write_timeout() == write_test_timeout
	assert !tcp.is_blocking
	client.write_string('hi')!
	mut buf := []u8{len: 2}
	n := client.read(mut buf)!
	assert buf[..n].bytestr() == 'ok'
}

fn test_ssl_dial_enforces_configured_write_timeout() ! {
	mut listener, port := write_test_listener()!
	release := chan bool{}
	server := spawn write_test_serve(mut listener, false, release)
	defer {
		release.close()
		server_error := server.wait()
		listener.shutdown() or {}
		assert server_error == '', server_error
	}
	mut client := ssl.new_ssl_conn(
		validate:      false
		write_timeout: write_test_timeout
	)!
	client.dial('127.0.0.1', port)!
	defer { client.shutdown() or {} }
	client.set_read_timeout(3 * time.second)
	assert client.write_timeout() == write_test_timeout
	data := []u8{len: 16 * 1024 * 1024, init: `a`}
	watch := time.new_stopwatch()
	mut code := 0
	client.write(data) or { code = err.code() }
	assert code == net.err_timed_out_code
	assert client.last_write_sent != 0
	assert client.read_timeout() == 3 * time.second
	client.shutdown()!
	assert watch.elapsed() < 2 * time.second, 'write and cleanup exceeded the write timeout'
}
