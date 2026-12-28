// vtest build: !sanitized_job? && !use_openssl?
import io
import net.http
import net.mbedtls
import os
import time
import veb

const https_port = 13093
const https_timeout_seconds = 1
const slow_head_close_limit = https_timeout_seconds * time.second + 800 * time.millisecond

pub struct Context {
	veb.Context
}

pub struct App {
	veb.Middleware[Context]
	started   chan bool
	activity  chan string = chan string{cap: 64}
	file_path string
}

// before_handle_request records entry into TLS dispatch.
pub fn (mut app App) before_handle_request(req http.Request) {
	app.activity <- 'before:' + req.url
}

// after_handle_request records completion of TLS dispatch.
pub fn (mut app App) after_handle_request(req http.Request) {
	app.activity <- 'after:' + req.url
}

fn passthrough_middleware(mut _ctx Context) bool {
	return true
}

pub fn (mut app App) before_accept_loop() {
	app.started <- true
}

pub fn (app &App) index(mut ctx Context) veb.Result {
	return ctx.text('secure')
}

pub fn (app &App) file(mut ctx Context) veb.Result {
	return ctx.file(app.file_path)
}

pub fn (app &App) silent(mut ctx Context) veb.Result {
	return veb.no_result()
}

pub fn (app &App) manual_takeover(mut ctx Context) veb.Result {
	ctx.takeover_conn()
	return ctx.text('manual')
}

fn test_veb_serves_https_requests() ! {
	cert_path := os.join_path(@VMODROOT, 'vlib', 'net', 'testdata', 'localhost_test_cert.pem')
	key_path := os.join_path(@VMODROOT, 'vlib', 'net', 'testdata', 'localhost_test_key.pem')
	mut app := &App{
		file_path: cert_path
	}
	app.use(handler: passthrough_middleware)
	spawn veb.run_at[App, Context](mut app,
		host:               '127.0.0.1'
		port:               https_port
		family:             .ip
		timeout_in_seconds: https_timeout_seconds
		ssl_config:         mbedtls.SSLConnectConfig{
			cert:     cert_path
			cert_key: key_path
		}
	)
	select {
		_ := <-app.started {
		}
		5 * time.second {
			return error('mbedTLS HTTPS server did not start in time')
		}
	}
	res := http.fetch(
		url:      'https://127.0.0.1:${https_port}/'
		validate: false
	)!
	assert res.status_code == 200
	assert res.body == 'secure'
	for expected in ['before:/', 'after:/'] {
		select {
			event := <-app.activity {
				assert event == expected
			}
			5 * time.second {
				return error('missing TLS activity hook: ${expected}')
			}
		}
	}
}

fn test_veb_serves_https_file_response() ! {
	file_path := os.join_path(@VMODROOT, 'vlib', 'net', 'testdata', 'localhost_test_cert.pem')
	res := http.fetch(
		url:      'https://127.0.0.1:${https_port}/file'
		validate: false
	)!
	assert res.status_code == 200
	assert res.body == os.read_file(file_path)!
}

fn test_veb_answers_400_to_unparsable_https_form_body() ! {
	res := http.fetch(
		url:                      'https://127.0.0.1:${https_port}/'
		method:                   .post
		header:                   http.new_header_from_map({
			http.CommonHeader.content_type: 'application/json'
		})
		data:                     '{'
		validate:                 false
		disable_connection_reuse: true
	)!
	assert res.status_code == 400
}

fn https_request_until_eof(path string) !(string, string) {
	mut conn := mbedtls.new_ssl_conn(mbedtls.SSLConnectConfig{})!
	defer { conn.shutdown() or {} }
	conn.dial('127.0.0.1', https_port)!
	// A keep-alive connection must close before the server's idle timeout.
	conn.set_read_timeout(https_timeout_seconds * time.second / 2)
	mut capture := os.stdio_capture()!
	defer {
		capture.stop()
		capture.close()
	}
	conn.write_string('GET /${path} HTTP/1.1\r\nHost: localhost\r\nConnection: keep-alive\r\n\r\n')!
	mut response := []u8{}
	mut buf := []u8{len: 1024}
	for {
		n := conn.read(mut buf) or {
			if err is io.Eof {
				break
			}
			return err
		}
		response << buf[..n]
	}
	capture.stop()
	return response.bytestr(), capture.stderr.slurp().join('\n')
}

fn test_veb_warns_on_manual_https_takeover_without_tls_handle() ! {
	raw, stderr := https_request_until_eof('manual_takeover')!
	res := http.parse_response(raw)!
	assert res.status_code == 200
	assert res.body == 'manual'
	assert stderr.contains('use Context.takeover_tls_conn() to take over an HTTPS connection')
}

fn test_veb_closes_https_connection_when_handler_returns_no_result() ! {
	raw, stderr := https_request_until_eof('silent')!
	assert raw == ''
	assert stderr.contains('context did not send a response')
}

fn test_veb_answers_431_to_an_https_request_with_too_many_header_fields() ! {
	// net.http sends its own Host, User-Agent and Content-Length fields too
	mut header := http.new_header()
	for i in 0 .. http.max_headers {
		header.add_custom('X-Field-${i}', 'v')!
	}
	rejected := http.fetch(
		url:                      'https://127.0.0.1:${https_port}/'
		validate:                 false
		header:                   header
		disable_connection_reuse: true
	)!
	assert rejected.status_code == 431
	// the next client is still answered
	res := http.fetch(
		url:                      'https://127.0.0.1:${https_port}/'
		validate:                 false
		disable_connection_reuse: true
	)!
	assert res.status_code == 200
	assert res.body == 'secure'
}

fn test_veb_answers_431_to_an_oversized_https_request_head() ! {
	path := '/' + 'a'.repeat(http.default_max_http1_request_head_size)
	res := http.fetch(
		url:                      'https://127.0.0.1:${https_port}${path}'
		validate:                 false
		disable_connection_reuse: true
	)!
	assert res.status_code == 431
}

fn test_veb_closes_a_slow_https_request_head() ! {
	mut slow := mbedtls.new_ssl_conn(mbedtls.SSLConnectConfig{})!
	defer { slow.shutdown() or {} }
	slow.dial('127.0.0.1', https_port)!
	slow.set_read_timeout(4 * time.second)
	slow.write_string('GET / HTTP/1.1\r\nX-Slow: ')!
	started := time.new_stopwatch()
	// Keep delivering bytes until the absolute request-head deadline closes the connection.
	for {
		if started.elapsed() >= slow_head_close_limit {
			return error('slow request stayed open after ${started.elapsed()}')
		}
		time.sleep(100 * time.millisecond)
		slow.write_string('a') or { break }
	}
	mut response := []u8{}
	mut buffer := []u8{len: 1024}
	for {
		n := slow.read(mut buffer) or { break }
		if n <= 0 {
			break
		}
		response << buffer[..n]
		if response.bytestr().contains('\r\n\r\n') {
			break
		}
	}
	response_text := response.bytestr()
	assert response_text == '' || response_text.starts_with('HTTP/1.1 400 Bad Request\r\n'), response_text
	assert started.elapsed() < slow_head_close_limit, 'slow request closed after ${started.elapsed()}'
}
